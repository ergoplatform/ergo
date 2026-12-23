package org.ergoplatform.http.api

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{Files, Path}
import java.security.MessageDigest

import io.circe.parser.parse
import io.circe.{Decoder, Json}
import scorex.util.ScorexLogging
import scorex.util.encode.Base16

import scala.util.{Failure, Success, Try}

case class NipopowV2File(path: Path, bytes: Long, sha256: String)

/**
  * Files prepared by the operator for the routes of EIP-0054, all for one snapshot of the chain.
  *
  * @param info      content of `info.json`
  * @param tipHeight height of the last header of the snapshot
  * @param tipId     ID of this header
  * @param files     files by their name in the `artifacts` of `info.json`
  */
case class NipopowV2Bundle(info: Json, tipHeight: Int, tipId: String, files: Map[String, NipopowV2File])

object NipopowV2Bundle {

  val InfoFile = "info.json"

  /** Name on disk of each artifact. */
  val FileNames: Map[String, String] = Map(
    "ziskStirCertGz"  -> "zisk-stir.npv2.bin.gz",
    "ziskStirCertRaw" -> "zisk-stir.npv2.bin",
    "dualCertGz"      -> "dual.npv2.bin.gz",
    "dualCertRaw"     -> "dual.npv2.bin",
    "tailGz"          -> "tail.u32le.gz",
    "tailRaw"         -> "tail.u32le",
    "ziskL1Archive"   -> "zisk-l1-archive.tar.gz"
  )

  /** Members of `info.json` that clients expect, apart from those that `read` uses. */
  private val OtherMembers = Seq("specVersion", "profile", "bootstrapHeight", "queryMatureHeight", "statementSha256",
    "ziskRootVk", "availableBackends")

  private implicit val artifactDecoder: Decoder[(Long, String)] =
    Decoder.forProduct2("bytes", "sha256")((bytes: Long, sha256: String) => bytes -> sha256)

  /**
    * Reads `info.json` and checks the size and SHA-256 of the files listed there. The proofs are not checked:
    * the operator does it before (EIP-0054, section 4.5), and every client does it again.
    */
  def read(directory: Path): Try[NipopowV2Bundle] = Try {
    val info = parse(new String(Files.readAllBytes(directory.resolve(InfoFile)), UTF_8)).toTry.get
    def member[A: Decoder](name: String): A = info.hcursor.get[A](name).toTry.get
    OtherMembers.foreach(member[Json](_))
    val files = member[Map[String, (Long, String)]]("artifacts").map { case (name, (bytes, sha256)) =>
      val path = directory.resolve(FileNames.getOrElse(name, throw new Exception(s"unknown artifact $name")))
      if (Files.size(path) != bytes || hash(path) != sha256) throw new Exception(s"$path does not match $InfoFile")
      name -> NipopowV2File(path, bytes, sha256)
    }
    NipopowV2Bundle(info, member[Int]("snapshotTipHeight"), member[String]("snapshotTipId"), files)
  }

  private def hash(path: Path): String = {
    val digest = MessageDigest.getInstance("SHA-256")
    val stream = Files.newInputStream(path)
    try {
      val buffer = new Array[Byte](1 << 16)
      Iterator.continually(stream.read(buffer)).takeWhile(_ >= 0).foreach(digest.update(buffer, 0, _))
    } finally stream.close()
    Base16.encode(digest.digest())
  }
}

/** Keeps the bundle of a directory, or the fact that it is not valid, until one of its files changes. */
class NipopowV2BundleStore(directory: Path) extends ScorexLogging {
  import NipopowV2Bundle._

  private var state: List[Any] = Nil
  private var bundle: Option[NipopowV2Bundle] = None

  /** Blocks on disk access. When the result is None, the reason is in the log. */
  def current(): Option[NipopowV2Bundle] = synchronized {
    // The real path, so that a link switched to another directory is noticed and a download keeps its file.
    val root = Try(directory.toRealPath())
    val newState = root.toOption :: (InfoFile :: FileNames.values.toList).map { name =>
      root.flatMap(path => Try(Files.readAttributes(path.resolve(name), classOf[BasicFileAttributes]))).toOption
        .map(attributes => (attributes.size, attributes.lastModifiedTime, attributes.fileKey))
    }
    if (newState != state) {
      val result = root.flatMap(read)
      result match {
        case Success(b) => log.info(s"Serving the NiPoPoW V2 snapshot of height ${b.tipHeight} from $directory")
        case Failure(e) => log.warn(s"No valid NiPoPoW V2 bundle in $directory: ${e.toString}")
      }
      state = newState
      bundle = result.toOption
    }
    bundle
  }
}
