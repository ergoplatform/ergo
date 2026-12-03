package org.ergoplatform.http.api

import java.io.{BufferedInputStream, ByteArrayOutputStream, InputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.nio.file.{Files, LinkOption, Path}
import java.security.MessageDigest
import java.util.zip.{CRC32, DataFormatException, Inflater}

import io.circe.{Decoder, HCursor, Json}
import io.circe.parser.decode
import scorex.util.ScorexLogging

import scala.collection.mutable.ArrayBuffer
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.Try
import scala.util.control.NonFatal

/**
  * Validated static EIP-0054 NiPoPoW V2 artifact stored on local disk.
  */
final case class ValidatedNipopowV2Artifact(
  path: Path,
  bytes: Long,
  sha256: String,
  mtime: FileTime,
  fileKey: Option[AnyRef]
)

/**
  * Validated EIP-0054 snapshot bundle loaded from `bundleDir/info.json`.
  */
final case class ValidatedNipopowV2Bundle(
  specVersion: String,
  profile: String,
  snapshotTipHeight: Int,
  snapshotTipId: String,
  bootstrapHeight: Int,
  queryMatureHeight: Int,
  statementSha256: String,
  ziskRootVk: Vector[String],
  availableBackends: Vector[String],
  dualCertGz: Option[ValidatedNipopowV2Artifact],
  dualCertRaw: Option[ValidatedNipopowV2Artifact],
  ziskStirCertGz: Option[ValidatedNipopowV2Artifact],
  ziskStirCertRaw: Option[ValidatedNipopowV2Artifact],
  tailGz: Option[ValidatedNipopowV2Artifact],
  tailRaw: Option[ValidatedNipopowV2Artifact],
  ziskL1Archive: Option[ValidatedNipopowV2Artifact]
) {

  def artifactForCertificate(backend: String, encoding: String): Option[ValidatedNipopowV2Artifact] =
    (backend, encoding) match {
      case ("zisk-stir", "gzip") => ziskStirCertGz
      case ("zisk-stir", "raw")  => ziskStirCertRaw
      case ("dual", "gzip")      => dualCertGz
      case ("dual", "raw")       => dualCertRaw
      case _                     => None
    }

  def artifactForTail(encoding: String): Option[ValidatedNipopowV2Artifact] =
    encoding match {
      case "gzip" => tailGz
      case "raw"  => tailRaw
      case _      => None
    }

  /**
    * Encode EIP-0054 §4.1 `/nipopow/v2/info` JSON response (stripping any internal filenames and
    * preserving `ziskRootVk` strictly as an array of 4 decimal strings).
    */
  def toInfoJson(nodeFullHeight: Int): Json = {
    def encodeArt(opt: Option[ValidatedNipopowV2Artifact], name: String): Option[(String, Json)] =
      opt.map { a =>
        name -> Json.obj(
          "bytes"  -> Json.fromLong(a.bytes),
          "sha256" -> Json.fromString(a.sha256)
        )
      }

    val artifactFields: Seq[(String, Json)] = Seq(
      encodeArt(dualCertGz, "dualCertGz"),
      encodeArt(dualCertRaw, "dualCertRaw"),
      encodeArt(ziskStirCertGz, "ziskStirCertGz"),
      encodeArt(ziskStirCertRaw, "ziskStirCertRaw"),
      encodeArt(tailGz, "tailGz"),
      encodeArt(tailRaw, "tailRaw"),
      encodeArt(ziskL1Archive, "ziskL1Archive")
    ).flatten

    Json.obj(
      "specVersion"       -> Json.fromString(specVersion),
      "profile"           -> Json.fromString(profile),
      "snapshotTipHeight" -> Json.fromInt(snapshotTipHeight),
      "snapshotTipId"     -> Json.fromString(snapshotTipId),
      "bootstrapHeight"   -> Json.fromInt(bootstrapHeight),
      "queryMatureHeight" -> Json.fromInt(queryMatureHeight),
      "statementSha256"   -> Json.fromString(statementSha256),
      "ziskRootVk"        -> Json.fromValues(ziskRootVk.map(Json.fromString)),
      "availableBackends" -> Json.fromValues(availableBackends.map(Json.fromString)),
      "artifacts"         -> Json.obj(artifactFields: _*),
      "nodeFullHeight"    -> Json.fromInt(nodeFullHeight)
    )
  }
}

/**
  * Fail-closed loader and single-flight non-blocking cache for EIP-0054 static NiPoPoW V2 bundles.
  *
  * Enforces all EIP-0054 server-side safety invariants before exposing any bundle over HTTP:
  * - Strict `profile == "V2Production128"` and `ziskRootVk` encoded as 4 unsigned 64-bit decimal strings;
  * - Canonical real-path containment inside `bundleDir` with `LinkOption.NOFOLLOW_LINKS` + `fileKey`
  *   checks and seamless support for atomic `bundleDir` symlink rotation;
  * - Bounded manifest (`<= 64 KiB`) and EIP-0054 artifact byte caps (`12/16 MiB` cert, `8/16 MiB` tail,
  *   `16 MiB` compressed / `64 MiB` raw L1 archive);
  * - Streaming RFC 1952 single-member gzip verification (stops immediately at `maxDecompressed + 1`,
  *   verifies CRC32/ISIZE/FHCRC, rejects multi-member streams and any trailing bytes);
  * - Streaming SHA-256 parity against `info.json` and post-read attribute stability verification;
  * - Certificate wire header verification (`NPV2MMR1`, matching `StructuralBackend` ordinal,
  *   `ProfileId::V2Production128 == 2`) and `.u32le` tail frame bounds (`1..=514 B`, exact count
  *   `snapshotTipHeight - bootstrapHeight`);
  * - Off-dispatcher execution on `blockingEc` with single-flight `Future` coalescing, positive freshness
  *   throttling, short negative caching, internal warning logs, and sanitized path-free HTTP error strings.
  */
final class NipopowV2BundleStore(
  val bundleDir: Path,
  blockingEc: ExecutionContext,
  freshnessCheckIntervalMs: Long = NipopowV2BundleStore.DefaultFreshnessCheckIntervalMs,
  negativeCacheTtlMs: Long = NipopowV2BundleStore.DefaultNegativeCacheTtlMs
) extends ScorexLogging {
  import NipopowV2BundleStore._

  private val freshnessCheckIntervalNanos: Long = math.max(0L, freshnessCheckIntervalMs) * 1000000L
  private val negativeCacheTtlNanos: Long = math.max(0L, negativeCacheTtlMs) * 1000000L

  private val stateLock = new Object
  @volatile private var state: CacheState = CacheState.Empty
  private var inFlight: Option[Future[Either[String, ValidatedNipopowV2Bundle]]] = None

  /**
    * Non-blocking single-flight bundle loader for HTTP routes. Never performs disk I/O on the caller's
    * Akka HTTP dispatcher thread and never exposes host filesystem paths in returned error strings.
    */
  def loadValidatedAsync(): Future[Either[String, ValidatedNipopowV2Bundle]] = {
    val now = System.nanoTime()
    fastPathLookup(state, now) match {
      case Some(immediate) => Future.successful(immediate)
      case None            => coalesceRefresh(now)
    }
  }

  /**
    * Synchronous direct validation returning detailed internal diagnostics (for unit tests and CLI checks).
    */
  private[http] def loadValidatedDetailed(): Either[String, ValidatedNipopowV2Bundle] =
    reloadFromDisk().map(_.bundle)

  private def fastPathLookup(
    current: CacheState,
    nowNanos: Long
  ): Option[Either[String, ValidatedNipopowV2Bundle]] =
    current match {
      case CacheState.Loaded(entry, checkedAtNanos)
          if freshnessCheckIntervalNanos > 0L && (nowNanos - checkedAtNanos) < freshnessCheckIntervalNanos =>
        Some(Right(entry.bundle))
      case CacheState.Failed(publicMsg, checkedAtNanos)
          if negativeCacheTtlNanos > 0L && (nowNanos - checkedAtNanos) < negativeCacheTtlNanos =>
        Some(Left(publicMsg))
      case _ =>
        None
    }

  private def coalesceRefresh(nowNanos: Long): Future[Either[String, ValidatedNipopowV2Bundle]] = {
    var createdPromise: Promise[Either[String, ValidatedNipopowV2Bundle]] = null
    val resultFuture: Future[Either[String, ValidatedNipopowV2Bundle]] = stateLock.synchronized {
      fastPathLookup(state, nowNanos) match {
        case Some(immediate) =>
          Future.successful(immediate)
        case None =>
          inFlight match {
            case Some(existing) => existing
            case None =>
              createdPromise = Promise[Either[String, ValidatedNipopowV2Bundle]]()
              val fut = createdPromise.future
              inFlight = Some(fut)
              fut
          }
      }
    }

    if (createdPromise != null) {
      val priorEntryOpt: Option[CachedEntry] = state match {
        case CacheState.Loaded(entry, _) => Some(entry)
        case _                           => None
      }
      val task = new Runnable {
        override def run(): Unit = {
          val outcome: Either[String, CachedEntry] =
            try {
              priorEntryOpt match {
                case Some(existing) if isCacheStillFresh(existing) =>
                  Right(existing)
                case _ =>
                  reloadFromDisk()
              }
            } catch {
              case NonFatal(e) =>
                Left(s"unexpected validation error: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
            }

          val completedAt = System.nanoTime()
          val publicResult: Either[String, ValidatedNipopowV2Bundle] = outcome match {
            case Right(entry) =>
              stateLock.synchronized {
                state = CacheState.Loaded(entry, completedAt)
                inFlight = None
              }
              Right(entry.bundle)
            case Left(internalReason) =>
              log.warn(s"NiPoPoW V2 bundle unavailable: $internalReason")
              stateLock.synchronized {
                state = CacheState.Failed(SanitizedUnavailableMessage, completedAt)
                inFlight = None
              }
              Left(SanitizedUnavailableMessage)
          }
          createdPromise.trySuccess(publicResult)
        }
      }

      try {
        blockingEc.execute(task)
      } catch {
        case NonFatal(e) =>
          log.warn(s"Failed to schedule NiPoPoW V2 bundle validation on blocking dispatcher: ${e.getMessage}")
          val failedAt = System.nanoTime()
          stateLock.synchronized {
            state = CacheState.Failed(SanitizedUnavailableMessage, failedAt)
            inFlight = None
          }
          createdPromise.trySuccess(Left(SanitizedUnavailableMessage))
      }
    }

    resultFuture
  }

  private def isCacheStillFresh(entry: CachedEntry): Boolean =
    Try {
      val currentRealRoot = bundleDir.toRealPath()
      currentRealRoot == entry.realRoot &&
      matchesStamp(entry.infoStamp) &&
      entry.artifactStamps.forall(matchesStamp)
    }.getOrElse(false)

  private def matchesStamp(stamp: FileStamp): Boolean =
    readNoFollowRegularAttrs(stamp.path) match {
      case Right(attrs) =>
        attrs.size() == stamp.size &&
        attrs.lastModifiedTime() == stamp.mtime &&
        Option(attrs.fileKey()) == stamp.fileKey
      case Left(_) =>
        false
    }

  private def reloadFromDisk(): Either[String, CachedEntry] = {
    if (!Files.exists(bundleDir) || !Files.isDirectory(bundleDir)) {
      return Left(s"NiPoPoW V2 bundle directory not found: $bundleDir")
    }
    val realDir = Try(bundleDir.toRealPath()).toEither.left.map(e =>
      s"Failed to resolve NiPoPoW V2 bundle directory: ${e.getMessage}"
    )
    realDir.flatMap { root =>
      val infoCandidate = root.resolve(ManifestFileName)
      for {
        infoReal <- resolveContainedRegularFile(root, ManifestFileName, infoCandidate)
        preAttrs <- readNoFollowRegularAttrs(infoReal).left.map(e => s"$ManifestFileName: $e")
        infoSize = preAttrs.size()
        _ <- requireCond(
               infoSize > 0L && infoSize <= MaxManifestBytes,
               s"$ManifestFileName size $infoSize B is outside allowed range 1..=$MaxManifestBytes B"
             )
        infoBytes <- readBoundedFile(ManifestFileName, infoReal, MaxManifestBytes)
        _ <- requireCond(
               infoBytes.length.toLong == infoSize,
               s"$ManifestFileName changed size while reading (${infoBytes.length} B != $infoSize B)"
             )
        postAttrs <- readNoFollowRegularAttrs(infoReal).left.map(e => s"$ManifestFileName: $e")
        _ <- requireCond(
               sameAttrs(preAttrs, postAttrs),
               s"$ManifestFileName was modified concurrently during validation"
             )
        manifest <- decode[RawManifest](new String(infoBytes, StandardCharsets.UTF_8)).left.map(e =>
                      s"Invalid $ManifestFileName: ${e.getMessage}"
                    )
        bundle <- validateManifestAndArtifacts(root, manifest)
      } yield {
        val allArts = Seq(
          bundle.dualCertGz,
          bundle.dualCertRaw,
          bundle.ziskStirCertGz,
          bundle.ziskStirCertRaw,
          bundle.tailGz,
          bundle.tailRaw,
          bundle.ziskL1Archive
        ).flatten
        val infoStamp = FileStamp(infoReal, infoSize, postAttrs.lastModifiedTime(), Option(postAttrs.fileKey()))
        val stamps = allArts.map(a => FileStamp(a.path, a.bytes, a.mtime, a.fileKey)).toVector
        CachedEntry(root, infoStamp, stamps, bundle)
      }
    }
  }

  private def validateManifestAndArtifacts(
    root: Path,
    m: RawManifest
  ): Either[String, ValidatedNipopowV2Bundle] = {
    val expectedTailHeaders = m.snapshotTipHeight.toLong - m.bootstrapHeight.toLong
    for {
      _ <- requireCond(m.specVersion.trim.nonEmpty, "specVersion must be non-empty")
      _ <- requireCond(
             m.profile == RequiredProfile,
             s"unsupported profile '${m.profile}': EIP-0054 requires $RequiredProfile"
           )
      _ <- requireCond(m.snapshotTipHeight > 0, s"snapshotTipHeight must be > 0 (got ${m.snapshotTipHeight})")
      _ <- requireCond(
             m.bootstrapHeight >= 0 && m.bootstrapHeight < m.snapshotTipHeight,
             s"bootstrapHeight (${m.bootstrapHeight}) must satisfy 0 <= bootstrapHeight < snapshotTipHeight (${m.snapshotTipHeight})"
           )
      _ <- requireCond(
             m.queryMatureHeight > 0 && m.queryMatureHeight <= m.snapshotTipHeight,
             s"queryMatureHeight (${m.queryMatureHeight}) must satisfy 1 <= queryMatureHeight <= snapshotTipHeight (${m.snapshotTipHeight})"
           )
      _ <- requireHex64("snapshotTipId", m.snapshotTipId)
      _ <- requireHex64("statementSha256", m.statementSha256)
      _ <- validateZiskRootVk(m.ziskRootVk)
      _ <- validateBackendsList(m.availableBackends)
      dualCertGz <- validateOptionalArtifact(
                      root,
                      "dualCertGz",
                      m.artifacts.dualCertGz,
                      DefaultDualCertGz,
                      ArtifactKind.CertGzip(expectedBackendOrd = BackendOrdDual)
                    )
      dualCertRaw <- validateOptionalArtifact(
                       root,
                       "dualCertRaw",
                       m.artifacts.dualCertRaw,
                       DefaultDualCertRaw,
                       ArtifactKind.CertRaw(expectedBackendOrd = BackendOrdDual)
                     )
      ziskStirCertGz <- validateOptionalArtifact(
                          root,
                          "ziskStirCertGz",
                          m.artifacts.ziskStirCertGz,
                          DefaultZiskStirCertGz,
                          ArtifactKind.CertGzip(expectedBackendOrd = BackendOrdZiskStir)
                        )
      ziskStirCertRaw <- validateOptionalArtifact(
                           root,
                           "ziskStirCertRaw",
                           m.artifacts.ziskStirCertRaw,
                           DefaultZiskStirCertRaw,
                           ArtifactKind.CertRaw(expectedBackendOrd = BackendOrdZiskStir)
                         )
      tailGz <- validateOptionalArtifact(
                  root,
                  "tailGz",
                  m.artifacts.tailGz,
                  DefaultTailGz,
                  ArtifactKind.TailGzip(expectedHeaderCount = expectedTailHeaders)
                )
      tailRaw <- validateOptionalArtifact(
                   root,
                   "tailRaw",
                   m.artifacts.tailRaw,
                   DefaultTailRaw,
                   ArtifactKind.TailRaw(expectedHeaderCount = expectedTailHeaders)
                 )
      ziskL1Archive <- validateOptionalArtifact(
                         root,
                         "ziskL1Archive",
                         m.artifacts.ziskL1Archive,
                         DefaultZiskL1Archive,
                         ArtifactKind.L1ArchiveGzip
                       )
      hasDual = dualCertGz.isDefined || dualCertRaw.isDefined
      hasZisk = ziskStirCertGz.isDefined || ziskStirCertRaw.isDefined
      hasTail = tailGz.isDefined || tailRaw.isDefined
      _ <- requireCond(hasDual || hasZisk, "bundle must provide at least one certificate artifact")
      _ <- requireCond(hasTail, "bundle must provide at least one tail artifact (tailGz or tailRaw)")
      _ <- requireCond(
             m.availableBackends.contains(BackendNameDual) == hasDual,
             s"availableBackends DualZiskV14OpenVmV21 presence (${m.availableBackends.contains(BackendNameDual)}) must match dualCert artifacts ($hasDual)"
           )
      _ <- requireCond(
             m.availableBackends.contains(BackendNameZiskStir) == hasZisk,
             s"availableBackends ZiskStirV14 presence (${m.availableBackends.contains(BackendNameZiskStir)}) must match ziskStirCert artifacts ($hasZisk)"
           )
    } yield ValidatedNipopowV2Bundle(
      specVersion = m.specVersion.trim,
      profile = m.profile,
      snapshotTipHeight = m.snapshotTipHeight,
      snapshotTipId = m.snapshotTipId,
      bootstrapHeight = m.bootstrapHeight,
      queryMatureHeight = m.queryMatureHeight,
      statementSha256 = m.statementSha256,
      ziskRootVk = m.ziskRootVk,
      availableBackends = m.availableBackends,
      dualCertGz = dualCertGz,
      dualCertRaw = dualCertRaw,
      ziskStirCertGz = ziskStirCertGz,
      ziskStirCertRaw = ziskStirCertRaw,
      tailGz = tailGz,
      tailRaw = tailRaw,
      ziskL1Archive = ziskL1Archive
    )
  }

  private def validateOptionalArtifact(
    root: Path,
    label: String,
    specOpt: Option[RawArtifactSpec],
    defaultFileName: String,
    kind: ArtifactKind
  ): Either[String, Option[ValidatedNipopowV2Artifact]] =
    specOpt match {
      case None => Right(None)
      case Some(spec) =>
        val relName = spec.file.map(_.trim).filter(_.nonEmpty).getOrElse(defaultFileName)
        for {
          _ <- requireCond(isSafeRelativeFileName(relName), s"$label: invalid artifact filename '$relName'")
          _ <- requireCond(spec.bytes > 0L, s"$label: declared bytes must be > 0")
          _ <- requireHex64(s"$label.sha256", spec.sha256)
          realFile <- resolveContainedRegularFile(root, relName, root.resolve(relName))
          preAttrs <- readNoFollowRegularAttrs(realFile).left.map(e => s"$label: $e")
          actualSize = preAttrs.size()
          _ <- requireCond(
                 actualSize == spec.bytes,
                 s"$label: file size on disk ($actualSize B) does not match manifest bytes (${spec.bytes} B)"
               )
          _ <- verifyArtifactStream(label, realFile, actualSize, spec.sha256, kind)
          postAttrs <- readNoFollowRegularAttrs(realFile).left.map(e => s"$label: $e")
          _ <- requireCond(
                 sameAttrs(preAttrs, postAttrs),
                 s"$label: artifact was modified concurrently during validation"
               )
        } yield Some(
          ValidatedNipopowV2Artifact(
            path = realFile,
            bytes = actualSize,
            sha256 = spec.sha256,
            mtime = postAttrs.lastModifiedTime(),
            fileKey = Option(postAttrs.fileKey())
          )
        )
    }
}

object NipopowV2BundleStore {

  val ManifestFileName: String = "info.json"
  val RequiredProfile: String = "V2Production128"
  val BackendNameDual: String = "DualZiskV14OpenVmV21"
  val BackendNameZiskStir: String = "ZiskStirV14"

  val DefaultDualCertGz: String = "dual.npv2.bin.gz"
  val DefaultDualCertRaw: String = "dual.npv2.bin"
  val DefaultZiskStirCertGz: String = "zisk-stir.npv2.bin.gz"
  val DefaultZiskStirCertRaw: String = "zisk-stir.npv2.bin"
  val DefaultTailGz: String = "tail.u32le.gz"
  val DefaultTailRaw: String = "tail.u32le"
  val DefaultZiskL1Archive: String = "zisk-l1-archive.tar.gz"

  val DefaultFreshnessCheckIntervalMs: Long = 1000L
  val DefaultNegativeCacheTtlMs: Long = 2000L
  val SanitizedUnavailableMessage: String =
    "NiPoPoW V2 static bundle is not currently available; check node logs"

  // EIP-0054 hard wire caps
  val MaxManifestBytes: Long = 64L * 1024L
  val MaxCertCompressedBytes: Long = 12L * 1024L * 1024L
  val MaxCertRawBytes: Long = 16L * 1024L * 1024L
  val MaxTailCompressedBytes: Long = 8L * 1024L * 1024L
  val MaxTailRawBytes: Long = 16L * 1024L * 1024L
  val MaxL1ArchiveCompressedBytes: Long = 16L * 1024L * 1024L
  val MaxL1ArchiveRawBytes: Long = 64L * 1024L * 1024L
  val MaxHeaderBytes: Int = 514

  // V2Certificate bincode wire ordinals (EIP-0054 §3.1)
  val CertMagicBytes: Array[Byte] = "NPV2MMR1".getBytes(StandardCharsets.US_ASCII)
  val BackendOrdZiskStir: Int = 1
  val BackendOrdDual: Int = 2
  val ProfileOrdV2Production128: Int = 2

  private val MaxU64: BigInt = (BigInt(1) << 64) - 1
  private val Hex64Regex = "^[0-9a-f]{64}$".r
  private val DecimalUintRegex = "^(0|[1-9][0-9]*)$".r
  private val HexChars: Array[Char] = "0123456789abcdef".toCharArray

  private final case class FileStamp(
    path: Path,
    size: Long,
    mtime: FileTime,
    fileKey: Option[AnyRef]
  )

  private final case class CachedEntry(
    realRoot: Path,
    infoStamp: FileStamp,
    artifactStamps: Vector[FileStamp],
    bundle: ValidatedNipopowV2Bundle
  )

  private sealed trait CacheState
  private object CacheState {
    case object Empty extends CacheState
    final case class Loaded(entry: CachedEntry, checkedAtNanos: Long) extends CacheState
    final case class Failed(publicMessage: String, checkedAtNanos: Long) extends CacheState
  }

  private final case class RawArtifactSpec(
    bytes: Long,
    sha256: String,
    file: Option[String]
  )

  private final case class RawArtifacts(
    dualCertGz: Option[RawArtifactSpec],
    dualCertRaw: Option[RawArtifactSpec],
    ziskStirCertGz: Option[RawArtifactSpec],
    ziskStirCertRaw: Option[RawArtifactSpec],
    tailGz: Option[RawArtifactSpec],
    tailRaw: Option[RawArtifactSpec],
    ziskL1Archive: Option[RawArtifactSpec]
  )

  private final case class RawManifest(
    specVersion: String,
    profile: String,
    snapshotTipHeight: Int,
    snapshotTipId: String,
    bootstrapHeight: Int,
    queryMatureHeight: Int,
    statementSha256: String,
    ziskRootVk: Vector[String],
    availableBackends: Vector[String],
    artifacts: RawArtifacts
  )

  private implicit val rawArtifactSpecDecoder: Decoder[RawArtifactSpec] = (c: HCursor) =>
    for {
      bytes  <- c.downField("bytes").as[Long]
      sha256 <- c.downField("sha256").as[String]
      file   <- c.downField("file").as[Option[String]]
    } yield RawArtifactSpec(bytes, sha256, file)

  private implicit val rawArtifactsDecoder: Decoder[RawArtifacts] = (c: HCursor) =>
    for {
      dualCertGz      <- c.downField("dualCertGz").as[Option[RawArtifactSpec]]
      dualCertRaw     <- c.downField("dualCertRaw").as[Option[RawArtifactSpec]]
      ziskStirCertGz  <- c.downField("ziskStirCertGz").as[Option[RawArtifactSpec]]
      ziskStirCertRaw <- c.downField("ziskStirCertRaw").as[Option[RawArtifactSpec]]
      tailGz          <- c.downField("tailGz").as[Option[RawArtifactSpec]]
      tailRaw         <- c.downField("tailRaw").as[Option[RawArtifactSpec]]
      ziskL1Archive   <- c.downField("ziskL1Archive").as[Option[RawArtifactSpec]]
    } yield RawArtifacts(
      dualCertGz,
      dualCertRaw,
      ziskStirCertGz,
      ziskStirCertRaw,
      tailGz,
      tailRaw,
      ziskL1Archive
    )

  private implicit val rawManifestDecoder: Decoder[RawManifest] = (c: HCursor) =>
    for {
      specVersion       <- c.downField("specVersion").as[String]
      profile           <- c.downField("profile").as[String]
      snapshotTipHeight <- c.downField("snapshotTipHeight").as[Int]
      snapshotTipId     <- c.downField("snapshotTipId").as[String]
      bootstrapHeight   <- c.downField("bootstrapHeight").as[Int]
      queryMatureHeight <- c.downField("queryMatureHeight").as[Int]
      statementSha256   <- c.downField("statementSha256").as[String]
      ziskRootVk        <- c.downField("ziskRootVk").as[Vector[String]]
      availableBackends <- c.downField("availableBackends").as[Vector[String]]
      artifacts         <- c.downField("artifacts").as[RawArtifacts]
    } yield RawManifest(
      specVersion,
      profile,
      snapshotTipHeight,
      snapshotTipId,
      bootstrapHeight,
      queryMatureHeight,
      statementSha256,
      ziskRootVk,
      availableBackends,
      artifacts
    )

  private sealed trait ArtifactKind
  private object ArtifactKind {
    final case class CertGzip(expectedBackendOrd: Int) extends ArtifactKind
    final case class CertRaw(expectedBackendOrd: Int) extends ArtifactKind
    final case class TailGzip(expectedHeaderCount: Long) extends ArtifactKind
    final case class TailRaw(expectedHeaderCount: Long) extends ArtifactKind
    case object L1ArchiveGzip extends ArtifactKind
  }

  private def requireCond(cond: Boolean, msg: => String): Either[String, Unit] =
    if (cond) Right(()) else Left(msg)

  private def requireHex64(field: String, value: String): Either[String, Unit] =
    if (Hex64Regex.pattern.matcher(value).matches()) Right(())
    else Left(s"$field must be a 64-char lowercase hex string")

  private def validateZiskRootVk(limbs: Vector[String]): Either[String, Unit] = {
    if (limbs.size != 4) {
      return Left(s"ziskRootVk must contain exactly 4 decimal u64 strings (got ${limbs.size})")
    }
    var idx = 0
    while (idx < 4) {
      val s = limbs(idx)
      if (!DecimalUintRegex.pattern.matcher(s).matches()) {
        return Left(s"ziskRootVk[$idx] must be a canonical unsigned decimal string")
      }
      val parsed = Try(BigInt(s)).toOption
      if (!parsed.exists(v => v >= 0 && v <= MaxU64)) {
        return Left(s"ziskRootVk[$idx] exceeds u64 range")
      }
      idx += 1
    }
    Right(())
  }

  private def validateBackendsList(backends: Vector[String]): Either[String, Unit] = {
    if (backends.isEmpty) {
      return Left("availableBackends must be non-empty")
    }
    if (backends.distinct.size != backends.size) {
      return Left("availableBackends must not contain duplicates")
    }
    val unsupported = backends.filterNot(b => b == BackendNameDual || b == BackendNameZiskStir)
    if (unsupported.nonEmpty) {
      return Left(s"unsupported backend(s) in availableBackends: ${unsupported.mkString(", ")}")
    }
    Right(())
  }

  private[http] def isSafeRelativeFileName(name: String): Boolean =
    name.nonEmpty &&
    name != "." &&
    name != ".." &&
    !name.contains("/") &&
    !name.contains("\\") &&
    !name.contains(":") &&
    !name.contains("\u0000")

  private def readNoFollowRegularAttrs(path: Path): Either[String, BasicFileAttributes] =
    Try(Files.readAttributes(path, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)).toEither
      .left.map(e => s"cannot stat file: ${e.getMessage}")
      .flatMap { attrs =>
        if (attrs.isSymbolicLink || !attrs.isRegularFile) {
          Left("path is not a regular non-symlink file")
        } else {
          Right(attrs)
        }
      }

  private def sameAttrs(a: BasicFileAttributes, b: BasicFileAttributes): Boolean =
    a.size() == b.size() &&
    a.lastModifiedTime() == b.lastModifiedTime() &&
    Option(a.fileKey()) == Option(b.fileKey())

  private def readBoundedFile(label: String, path: Path, maxBytes: Long): Either[String, Array[Byte]] = {
    var stream: InputStream = null
    try {
      stream = new BufferedInputStream(Files.newInputStream(path), 4096)
      val baos = new ByteArrayOutputStream()
      val buf = new Array[Byte](4096)
      var total = 0L
      var done = false
      while (!done) {
        val n = stream.read(buf, 0, buf.length)
        if (n < 0) {
          done = true
        } else if (n > 0) {
          total += n.toLong
          if (total > maxBytes) {
            return Left(s"$label exceeds cap $maxBytes B while reading")
          }
          baos.write(buf, 0, n)
        }
      }
      Right(baos.toByteArray)
    } catch {
      case NonFatal(e) =>
        Left(s"$label: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
    } finally {
      if (stream != null) Try(stream.close())
    }
  }

  private def resolveContainedRegularFile(
    realRoot: Path,
    label: String,
    candidate: Path
  ): Either[String, Path] = {
    if (!Files.exists(candidate, LinkOption.NOFOLLOW_LINKS)) {
      return Left(s"Missing required NiPoPoW V2 file: $label")
    }
    readNoFollowRegularAttrs(candidate) match {
      case Left(err) => Left(s"Artifact $label rejected: $err")
      case Right(_) =>
        Try(candidate.toRealPath()).toEither.left
          .map(e => s"Cannot resolve $label: ${e.getMessage}")
          .flatMap { real =>
            if (!real.startsWith(realRoot) || real == realRoot) {
              Left(s"Artifact path escapes bundle directory: $label")
            } else {
              Right(real)
            }
          }
    }
  }

  private def verifyArtifactStream(
    label: String,
    file: Path,
    expectedSize: Long,
    expectedSha256: String,
    kind: ArtifactKind
  ): Either[String, Unit] = {
    kind match {
      case ArtifactKind.CertGzip(expectedBackendOrd) =>
        if (expectedSize > MaxCertCompressedBytes) {
          return Left(s"$label: compressed size $expectedSize B exceeds cap $MaxCertCompressedBytes B")
        }
        verifySingleMemberGzipFile(
          label = label,
          file = file,
          expectedCompressedSize = expectedSize,
          expectedSha256 = expectedSha256,
          maxCompressedBytes = MaxCertCompressedBytes,
          maxDecompressedBytes = MaxCertRawBytes,
          expectedTailHeaders = None,
          requireNonEmpty = true
        ).flatMap(prefix => verifyCertPrefix(label, prefix, expectedBackendOrd))

      case ArtifactKind.CertRaw(expectedBackendOrd) =>
        if (expectedSize > MaxCertRawBytes) {
          return Left(s"$label: raw size $expectedSize B exceeds cap $MaxCertRawBytes B")
        }
        verifyRawFile(
          label = label,
          file = file,
          expectedSize = expectedSize,
          expectedSha256 = expectedSha256,
          maxBytes = MaxCertRawBytes,
          expectedTailHeaders = None
        ).flatMap(prefix => verifyCertPrefix(label, prefix, expectedBackendOrd))

      case ArtifactKind.TailGzip(expectedHeaderCount) =>
        if (expectedSize > MaxTailCompressedBytes) {
          return Left(s"$label: compressed size $expectedSize B exceeds cap $MaxTailCompressedBytes B")
        }
        verifySingleMemberGzipFile(
          label = label,
          file = file,
          expectedCompressedSize = expectedSize,
          expectedSha256 = expectedSha256,
          maxCompressedBytes = MaxTailCompressedBytes,
          maxDecompressedBytes = MaxTailRawBytes,
          expectedTailHeaders = Some(expectedHeaderCount),
          requireNonEmpty = true
        ).map(_ => ())

      case ArtifactKind.TailRaw(expectedHeaderCount) =>
        if (expectedSize > MaxTailRawBytes) {
          return Left(s"$label: raw size $expectedSize B exceeds cap $MaxTailRawBytes B")
        }
        verifyRawFile(
          label = label,
          file = file,
          expectedSize = expectedSize,
          expectedSha256 = expectedSha256,
          maxBytes = MaxTailRawBytes,
          expectedTailHeaders = Some(expectedHeaderCount)
        ).map(_ => ())

      case ArtifactKind.L1ArchiveGzip =>
        if (expectedSize > MaxL1ArchiveCompressedBytes) {
          return Left(s"$label: compressed size $expectedSize B exceeds cap $MaxL1ArchiveCompressedBytes B")
        }
        verifySingleMemberGzipFile(
          label = label,
          file = file,
          expectedCompressedSize = expectedSize,
          expectedSha256 = expectedSha256,
          maxCompressedBytes = MaxL1ArchiveCompressedBytes,
          maxDecompressedBytes = MaxL1ArchiveRawBytes,
          expectedTailHeaders = None,
          requireNonEmpty = true
        ).map(_ => ())
    }
  }

  private def verifyCertPrefix(
    label: String,
    prefix: Array[Byte],
    expectedBackendOrd: Int
  ): Either[String, Unit] = {
    if (prefix.length < 16) {
      return Left(s"$label: certificate payload too short (${prefix.length} B)")
    }
    var i = 0
    while (i < 8) {
      if (prefix(i) != CertMagicBytes(i)) {
        return Left(s"$label: invalid V2Certificate magic (expected NPV2MMR1)")
      }
      i += 1
    }
    val backendOrd = readU32LE(prefix, 8)
    val profileOrd = readU32LE(prefix, 12)
    if (backendOrd != expectedBackendOrd.toLong) {
      return Left(s"$label: certificate backend ordinal $backendOrd does not match expected $expectedBackendOrd")
    }
    if (profileOrd != ProfileOrdV2Production128.toLong) {
      return Left(s"$label: certificate profile ordinal $profileOrd is not V2Production128 ($ProfileOrdV2Production128)")
    }
    Right(())
  }

  private final class BoundedDigestInputStream(
    underlying: InputStream,
    maxBytes: Long,
    md: MessageDigest
  ) {
    private var totalRead: Long = 0L

    def bytesRead: Long = totalRead

    def readByte(): Int = {
      val b = underlying.read()
      if (b >= 0) {
        totalRead += 1L
        if (totalRead > maxBytes) {
          throw new IllegalStateException(s"compressed/raw payload exceeds cap $maxBytes B")
        }
        md.update(b.toByte)
      }
      b
    }

    def read(buf: Array[Byte], off: Int, len: Int): Int = {
      val n = underlying.read(buf, off, len)
      if (n > 0) {
        totalRead += n.toLong
        if (totalRead > maxBytes) {
          throw new IllegalStateException(s"compressed/raw payload exceeds cap $maxBytes B")
        }
        md.update(buf, off, n)
      }
      n
    }

    def readExact(len: Int, label: String): Array[Byte] = {
      val out = new Array[Byte](len)
      var pos = 0
      while (pos < len) {
        val n = read(out, pos, len - pos)
        if (n < 0) throw new IllegalStateException(s"$label: unexpected EOF")
        pos += n
      }
      out
    }
  }

  /**
    * Streaming `.u32le` frame validator enforcing EIP-0054 §4.3 (`1..=514 B` per Ergo header,
    * zero truncated frames, at least one header, and exact expected header count when specified).
    */
  private final class U32leTailFrameValidator(expectedHeaderCount: Option[Long]) {
    private var headerCount: Long = 0L
    private var lenBytesSeen: Int = 0
    private var currentLen: Long = 0L
    private var payloadRemaining: Long = 0L

    def update(buf: Array[Byte], off: Int, len: Int): Either[String, Unit] = {
      var p = off
      val end = off + len
      while (p < end) {
        if (payloadRemaining > 0L) {
          val skip = math.min(payloadRemaining, (end - p).toLong).toInt
          payloadRemaining -= skip.toLong
          p += skip
        } else {
          val b = buf(p) & 0xff
          currentLen |= (b.toLong << (lenBytesSeen * 8))
          lenBytesSeen += 1
          p += 1
          if (lenBytesSeen == 4) {
            if (currentLen == 0L || currentLen > MaxHeaderBytes.toLong) {
              return Left(s"invalid Ergo header length $currentLen (expected 1..=$MaxHeaderBytes)")
            }
            payloadRemaining = currentLen
            headerCount += 1L
            lenBytesSeen = 0
            currentLen = 0L
          }
        }
      }
      Right(())
    }

    def finish(): Either[String, Unit] =
      if (lenBytesSeen != 0) Left("truncated u32le header length")
      else if (payloadRemaining != 0L) Left("truncated u32le header payload")
      else if (headerCount == 0L) Left("empty u32le tail stream")
      else expectedHeaderCount match {
        case Some(expected) if headerCount != expected =>
          Left(s"tail header count $headerCount does not match snapshotTipHeight - bootstrapHeight ($expected)")
        case _ => Right(())
      }
  }

  private def verifyRawFile(
    label: String,
    file: Path,
    expectedSize: Long,
    expectedSha256: String,
    maxBytes: Long,
    expectedTailHeaders: Option[Long]
  ): Either[String, Array[Byte]] = {
    val md = MessageDigest.getInstance("SHA-256")
    val prefix = new ArrayBuffer[Byte](16)
    val frameValidator = expectedTailHeaders.map(exp => new U32leTailFrameValidator(Some(exp)))
    var rawStream: InputStream = null
    try {
      rawStream = new BufferedInputStream(Files.newInputStream(file), 8192)
      val in = new BoundedDigestInputStream(rawStream, maxBytes, md)
      val buf = new Array[Byte](8192)
      var done = false
      while (!done) {
        val n = in.read(buf, 0, buf.length)
        if (n < 0) {
          done = true
        } else if (n > 0) {
          if (prefix.length < 16) {
            val take = math.min(16 - prefix.length, n)
            var i = 0
            while (i < take) {
              prefix += buf(i)
              i += 1
            }
          }
          frameValidator match {
            case Some(v) =>
              v.update(buf, 0, n) match {
                case Left(err) => return Left(s"$label: $err")
                case Right(_)  =>
              }
            case None =>
          }
        }
      }
      if (in.bytesRead != expectedSize) {
        return Left(s"$label: read ${in.bytesRead} B, expected $expectedSize B")
      }
      frameValidator match {
        case Some(v) =>
          v.finish() match {
            case Left(err) => return Left(s"$label: $err")
            case Right(_)  =>
          }
        case None =>
      }
      val actualSha = bytesToLowerHex(md.digest())
      if (actualSha != expectedSha256) {
        return Left(s"$label: sha256 mismatch (actual $actualSha != manifest $expectedSha256)")
      }
      Right(prefix.toArray)
    } catch {
      case NonFatal(e) =>
        Left(s"$label: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
    } finally {
      if (rawStream != null) Try(rawStream.close())
    }
  }

  /**
    * Streaming RFC 1952 single-member gzip verifier (Java 8 stdlib `Inflater(true)` + `CRC32`).
    *
    * Unlike `java.util.zip.GZIPInputStream`, this strictly enforces:
    * - Single gzip member with ZERO trailing bytes after the 8-byte trailer;
    * - Bounded decompression stopping at exact `maxDecompressedBytes + 1` (gzip-bomb safe);
    * - Exact RFC 1952 CRC32, ISIZE, and optional FHCRC verification plus compressed SHA-256 parity.
    */
  private[http] def verifySingleMemberGzipFile(
    label: String,
    file: Path,
    expectedCompressedSize: Long,
    expectedSha256: String,
    maxCompressedBytes: Long,
    maxDecompressedBytes: Long,
    expectedTailHeaders: Option[Long],
    requireNonEmpty: Boolean = true
  ): Either[String, Array[Byte]] = {
    val md = MessageDigest.getInstance("SHA-256")
    val headerCrc = new CRC32()
    val dataCrc = new CRC32()
    val prefix = new ArrayBuffer[Byte](16)
    val frameValidator = expectedTailHeaders.map(exp => new U32leTailFrameValidator(Some(exp)))
    var rawStream: InputStream = null
    var inflater: Inflater = null

    try {
      rawStream = new BufferedInputStream(Files.newInputStream(file), 8192)
      inflater = new Inflater(true)
      val in = new BoundedDigestInputStream(rawStream, maxCompressedBytes, md)

      // 1. Fixed 10-byte RFC 1952 gzip header
      val hdr = in.readExact(10, label)
      headerCrc.update(hdr, 0, 10)
      if ((hdr(0) & 0xff) != 0x1f || (hdr(1) & 0xff) != 0x8b) {
        return Left(s"$label: missing gzip magic 0x1f 0x8b")
      }
      if ((hdr(2) & 0xff) != 8) {
        return Left(s"$label: unsupported gzip compression method ${hdr(2) & 0xff}")
      }
      val flg = hdr(3) & 0xff
      if ((flg & 0xe0) != 0) {
        return Left(s"$label: reserved gzip header flags set (0x${flg.toHexString})")
      }

      // 2. Optional RFC 1952 fields: FEXTRA, FNAME, FCOMMENT, FHCRC
      if ((flg & 0x04) != 0) {
        val xlenBytes = in.readExact(2, label)
        headerCrc.update(xlenBytes, 0, 2)
        val xlen = (xlenBytes(0) & 0xff) | ((xlenBytes(1) & 0xff) << 8)
        var rem = xlen
        val skipBuf = new Array[Byte](math.min(rem, 4096))
        while (rem > 0) {
          val n = in.read(skipBuf, 0, math.min(rem, skipBuf.length))
          if (n < 0) return Left(s"$label: truncated gzip FEXTRA")
          headerCrc.update(skipBuf, 0, n)
          rem -= n
        }
      }
      if ((flg & 0x08) != 0) {
        var b = in.readByte()
        while (b > 0) {
          headerCrc.update(b)
          b = in.readByte()
        }
        if (b < 0) return Left(s"$label: truncated gzip FNAME")
        headerCrc.update(0)
      }
      if ((flg & 0x10) != 0) {
        var b = in.readByte()
        while (b > 0) {
          headerCrc.update(b)
          b = in.readByte()
        }
        if (b < 0) return Left(s"$label: truncated gzip FCOMMENT")
        headerCrc.update(0)
      }
      if ((flg & 0x02) != 0) {
        val fhcrcBytes = in.readExact(2, label)
        val expectedFhcrc = (fhcrcBytes(0) & 0xff) | ((fhcrcBytes(1) & 0xff) << 8)
        val actualFhcrc = (headerCrc.getValue & 0xffffL).toInt
        if (expectedFhcrc != actualFhcrc) {
          return Left(s"$label: gzip header CRC16 mismatch")
        }
      }

      // 3. Inflate single raw DEFLATE member stopping at exact maxDecompressedBytes + 1
      val inBuf = new Array[Byte](8192)
      val outBuf = new Array[Byte](8192)
      var inLen = 0
      var totalOut = 0L

      while (!inflater.finished()) {
        if (inflater.needsDictionary()) {
          return Left(s"$label: unexpected DEFLATE preset dictionary")
        }
        if (inflater.needsInput()) {
          val n = in.read(inBuf, 0, inBuf.length)
          if (n < 0) {
            return Left(s"$label: truncated gzip DEFLATE stream")
          }
          inLen = n
          inflater.setInput(inBuf, 0, inLen)
        }
        val toInflate = math.min(outBuf.length.toLong, (maxDecompressedBytes - totalOut) + 1L).toInt
        val written = inflater.inflate(outBuf, 0, toInflate)
        if (written > 0) {
          totalOut += written.toLong
          if (totalOut > maxDecompressedBytes) {
            return Left(s"$label: decompressed payload exceeds cap $maxDecompressedBytes B")
          }
          dataCrc.update(outBuf, 0, written)
          if (prefix.length < 16) {
            val take = math.min(16 - prefix.length, written)
            var i = 0
            while (i < take) {
              prefix += outBuf(i)
              i += 1
            }
          }
          frameValidator match {
            case Some(v) =>
              v.update(outBuf, 0, written) match {
                case Left(err) => return Left(s"$label: $err")
                case Right(_)  =>
              }
            case None =>
          }
        } else if (!inflater.finished() && !inflater.needsInput() && !inflater.needsDictionary()) {
          return Left(s"$label: corrupt DEFLATE stream (no progress)")
        }
      }

      if (requireNonEmpty && totalOut == 0L) {
        return Left(s"$label: empty gzip payload rejected")
      }

      // 4. Consume exact 8-byte RFC 1952 trailer (CRC32 + ISIZE) and reject ANY trailing bytes / 2nd member
      val rem = inflater.getRemaining()
      if (rem > 8) {
        return Left(s"$label: trailing bytes (${rem - 8}+ B) or multi-member gzip stream rejected")
      }
      val trailer = new Array[Byte](8)
      val remOff = inLen - rem
      if (rem > 0) {
        System.arraycopy(inBuf, remOff, trailer, 0, rem)
      }
      var tPos = rem
      while (tPos < 8) {
        val n = in.read(trailer, tPos, 8 - tPos)
        if (n < 0) return Left(s"$label: truncated gzip trailer")
        tPos += n
      }
      val extra = in.readByte()
      if (extra >= 0) {
        return Left(s"$label: trailing bytes or multi-member gzip stream rejected")
      }

      val expectedCrc32 = readU32LE(trailer, 0)
      val expectedIsize = readU32LE(trailer, 4)
      val actualCrc32 = dataCrc.getValue & 0xffffffffL
      val actualIsize = totalOut & 0xffffffffL
      if (expectedCrc32 != actualCrc32) {
        return Left(s"$label: gzip CRC32 mismatch")
      }
      if (expectedIsize != actualIsize) {
        return Left(s"$label: gzip ISIZE mismatch")
      }

      frameValidator match {
        case Some(v) =>
          v.finish() match {
            case Left(err) => return Left(s"$label: $err")
            case Right(_)  =>
          }
        case None =>
      }

      if (in.bytesRead != expectedCompressedSize) {
        return Left(s"$label: read ${in.bytesRead} B, expected $expectedCompressedSize B")
      }
      val actualSha = bytesToLowerHex(md.digest())
      if (actualSha != expectedSha256) {
        return Left(s"$label: sha256 mismatch (actual $actualSha != manifest $expectedSha256)")
      }
      Right(prefix.toArray)
    } catch {
      case e: DataFormatException =>
        Left(s"$label: invalid DEFLATE data: ${Option(e.getMessage).getOrElse("corrupt")}")
      case NonFatal(e) =>
        Left(s"$label: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
    } finally {
      if (inflater != null) Try(inflater.end())
      if (rawStream != null) Try(rawStream.close())
    }
  }

  private def readU32LE(buf: Array[Byte], off: Int): Long =
    (buf(off) & 0xffL) |
    ((buf(off + 1) & 0xffL) << 8) |
    ((buf(off + 2) & 0xffL) << 16) |
    ((buf(off + 3) & 0xffL) << 24)

  private[http] def bytesToLowerHex(bytes: Array[Byte]): String = {
    val chars = new Array[Char](bytes.length * 2)
    var i = 0
    while (i < bytes.length) {
      val v = bytes(i) & 0xff
      chars(i * 2) = HexChars(v >>> 4)
      chars(i * 2 + 1) = HexChars(v & 0x0f)
      i += 1
    }
    new String(chars)
  }
}
