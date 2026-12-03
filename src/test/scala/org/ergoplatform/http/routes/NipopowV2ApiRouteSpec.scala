package org.ergoplatform.http.routes

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.security.MessageDigest
import java.util.zip.{CRC32, GZIPOutputStream}

import akka.http.scaladsl.model.headers._
import akka.http.scaladsl.model.{ContentTypes, HttpMethods, StatusCodes}
import akka.http.scaladsl.server.Route
import akka.http.scaladsl.testkit.ScalatestRouteTest
import akka.util.ByteString
import de.heikoseeberger.akkahttpcirce.FailFastCirceSupport
import io.circe.Json
import org.ergoplatform.http.api.{NipopowApiRoute, NipopowV2ApiRoute, NipopowV2BundleStore}
import org.ergoplatform.http.{ErgoHttpService, NodePanelRoute, SwaggerRoute}
import org.ergoplatform.settings.{Args, ErgoSettings, ErgoSettingsReader, NipopowV2Settings}
import org.ergoplatform.utils.Stubs
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Try

object NipopowV2ApiRouteSpec {
  final case class FixtureBundle(
    dir: Path,
    tipHeight: Int,
    tipId: String,
    ziskCertRaw: Array[Byte],
    ziskCertGz: Array[Byte],
    dualCertGz: Array[Byte],
    tailRaw: Array[Byte],
    tailGz: Array[Byte],
    l1ArchiveGz: Array[Byte]
  )
}

class NipopowV2ApiRouteSpec extends AnyFlatSpec
  with Matchers
  with ScalatestRouteTest
  with FailFastCirceSupport
  with Stubs {
  import NipopowV2ApiRouteSpec._
  import org.ergoplatform.utils.ErgoNodeTestConstants._

  private val validVkLimbs: Vector[String] = Vector(
    "11772000642296811191",
    "2917608110684279903",
    "7269122849900466967",
    "12697094355253129467"
  )

  private val validStatementSha: String =
    "e7981fbc64af4abdd38292792584f1d9850ee6fb293f12c27f2dead07a55edbc"

  private def u32le(v: Int): Array[Byte] = Array(
    (v & 0xff).toByte,
    ((v >>> 8) & 0xff).toByte,
    ((v >>> 16) & 0xff).toByte,
    ((v >>> 24) & 0xff).toByte
  )

  private def makeCertBytes(backendOrd: Int, profileOrd: Int = 2, payloadTag: Byte = 0x42): Array[Byte] = {
    val magic = "NPV2MMR1".getBytes(StandardCharsets.US_ASCII)
    val body = Array.fill[Byte](64)(payloadTag)
    magic ++ u32le(backendOrd) ++ u32le(profileOrd) ++ body
  }

  private def makeTailBytes(headerLengths: Seq[Int]): Array[Byte] = {
    val baos = new ByteArrayOutputStream()
    headerLengths.zipWithIndex.foreach { case (len, idx) =>
      baos.write(u32le(len))
      baos.write(Array.fill[Byte](len)((0x10 + idx).toByte))
    }
    baos.toByteArray
  }

  private def gzip(data: Array[Byte]): Array[Byte] = {
    val baos = new ByteArrayOutputStream()
    val gos = new GZIPOutputStream(baos)
    try {
      gos.write(data)
    } finally {
      gos.close()
    }
    baos.toByteArray
  }

  private def sha256Hex(data: Array[Byte]): String = {
    val md = MessageDigest.getInstance("SHA-256")
    NipopowV2BundleStore.bytesToLowerHex(md.digest(data))
  }

  private def assertLeftContains[A](res: Either[String, A], expectedSubstring: String): Unit =
    res match {
      case Left(err) => err should include(expectedSubstring)
      case Right(v)  => fail(s"Expected Left containing '$expectedSubstring', got Right($v)")
    }

  private def newStore(dir: Path): NipopowV2BundleStore =
    new NipopowV2BundleStore(dir, executor, freshnessCheckIntervalMs = 0L, negativeCacheTtlMs = 0L)

  private def settingsWithBundleDir(dir: Path): ErgoSettings =
    settings.copy(
      nodeSettings = settings.nodeSettings.copy(
        nipopowV2Settings = NipopowV2Settings(serve = true, bundleDir = Some(dir.toString))
      )
    )

  private def writeValidBundle(
    dirOpt: Option[Path] = None,
    tipHeight: Int = history.headersHeight,
    tipId: String = history.bestHeaderOpt.get.id,
    includeDual: Boolean = true,
    includeRaw: Boolean = true,
    includeL1Archive: Boolean = true,
    payloadTag: Byte = 0x42,
    vkLimbs: Vector[String] = validVkLimbs
  ): FixtureBundle = {
    val dir = dirOpt.getOrElse(createTempDir.toPath)
    val tailLengths = Seq(220, 224, 514)
    val bootstrapHeight = math.max(0, tipHeight - tailLengths.size)
    val effectiveTailLengths =
      if (tipHeight - bootstrapHeight == tailLengths.size) tailLengths
      else Seq.fill(tipHeight - bootstrapHeight)(220)

    val ziskRaw = makeCertBytes(NipopowV2BundleStore.BackendOrdZiskStir, payloadTag = payloadTag)
    val ziskGz = gzip(ziskRaw)
    val dualRaw = makeCertBytes(NipopowV2BundleStore.BackendOrdDual, payloadTag = payloadTag)
    val dualGz = gzip(dualRaw)
    val tailRaw = makeTailBytes(effectiveTailLengths)
    val tailGz = gzip(tailRaw)
    val l1ArchiveGz = gzip("synthetic-l1-tar-archive".getBytes(StandardCharsets.UTF_8))

    Files.write(dir.resolve(NipopowV2BundleStore.DefaultZiskStirCertGz), ziskGz)
    if (includeRaw) {
      Files.write(dir.resolve(NipopowV2BundleStore.DefaultZiskStirCertRaw), ziskRaw)
    }
    if (includeDual) {
      Files.write(dir.resolve(NipopowV2BundleStore.DefaultDualCertGz), dualGz)
    }
    Files.write(dir.resolve(NipopowV2BundleStore.DefaultTailGz), tailGz)
    if (includeRaw) {
      Files.write(dir.resolve(NipopowV2BundleStore.DefaultTailRaw), tailRaw)
    }
    if (includeL1Archive) {
      Files.write(dir.resolve(NipopowV2BundleStore.DefaultZiskL1Archive), l1ArchiveGz)
    }

    val backends =
      if (includeDual) Vector("DualZiskV14OpenVmV21", "ZiskStirV14")
      else Vector("ZiskStirV14")

    val artFields = Seq(
      if (includeDual)
        Some("dualCertGz" -> Json.obj(
          "file"   -> Json.fromString(NipopowV2BundleStore.DefaultDualCertGz),
          "bytes"  -> Json.fromLong(dualGz.length.toLong),
          "sha256" -> Json.fromString(sha256Hex(dualGz))
        ))
      else None,
      Some("ziskStirCertGz" -> Json.obj(
        "file"   -> Json.fromString(NipopowV2BundleStore.DefaultZiskStirCertGz),
        "bytes"  -> Json.fromLong(ziskGz.length.toLong),
        "sha256" -> Json.fromString(sha256Hex(ziskGz))
      )),
      if (includeRaw)
        Some("ziskStirCertRaw" -> Json.obj(
          "file"   -> Json.fromString(NipopowV2BundleStore.DefaultZiskStirCertRaw),
          "bytes"  -> Json.fromLong(ziskRaw.length.toLong),
          "sha256" -> Json.fromString(sha256Hex(ziskRaw))
        ))
      else None,
      Some("tailGz" -> Json.obj(
        "file"   -> Json.fromString(NipopowV2BundleStore.DefaultTailGz),
        "bytes"  -> Json.fromLong(tailGz.length.toLong),
        "sha256" -> Json.fromString(sha256Hex(tailGz))
      )),
      if (includeRaw)
        Some("tailRaw" -> Json.obj(
          "file"   -> Json.fromString(NipopowV2BundleStore.DefaultTailRaw),
          "bytes"  -> Json.fromLong(tailRaw.length.toLong),
          "sha256" -> Json.fromString(sha256Hex(tailRaw))
        ))
      else None,
      if (includeL1Archive)
        Some("ziskL1Archive" -> Json.obj(
          "file"   -> Json.fromString(NipopowV2BundleStore.DefaultZiskL1Archive),
          "bytes"  -> Json.fromLong(l1ArchiveGz.length.toLong),
          "sha256" -> Json.fromString(sha256Hex(l1ArchiveGz))
        ))
      else None
    ).flatten

    val manifestJson = Json.obj(
      "specVersion"       -> Json.fromString("v2.1"),
      "profile"           -> Json.fromString("V2Production128"),
      "snapshotTipHeight" -> Json.fromInt(tipHeight),
      "snapshotTipId"     -> Json.fromString(tipId),
      "bootstrapHeight"   -> Json.fromInt(bootstrapHeight),
      "queryMatureHeight" -> Json.fromInt(math.max(1, tipHeight - 1)),
      "statementSha256"   -> Json.fromString(validStatementSha),
      "ziskRootVk"        -> Json.fromValues(vkLimbs.map(Json.fromString)),
      "availableBackends" -> Json.fromValues(backends.map(Json.fromString)),
      "artifacts"         -> Json.obj(artFields: _*)
    )

    Files.write(
      dir.resolve(NipopowV2BundleStore.ManifestFileName),
      manifestJson.spaces2.getBytes(StandardCharsets.UTF_8)
    )

    FixtureBundle(dir, tipHeight, tipId, ziskRaw, ziskGz, dualGz, tailRaw, tailGz, l1ArchiveGz)
  }

  it should "disable EIP-0054 serving by default and parse opt-in HOCON nipopowV2 settings" in {
    val defaultSettings = ErgoSettingsReader.read()
    defaultSettings.nodeSettings.nipopowV2Settings shouldBe NipopowV2Settings(serve = false, bundleDir = None)

    NipopowV2Settings(serve = true, bundleDir = None).resolvedBundleDir("/var/ergo") shouldBe
      Paths.get("/var/ergo", "nipopow-v2")
    NipopowV2Settings(serve = true, bundleDir = Some("/opt/bundles")).resolvedBundleDir("/var/ergo") shouldBe
      Paths.get("/opt/bundles")

    val customConfDir = createTempDir.toPath
    val confFile = customConfDir.resolve("nipopow-v2.conf")
    val escapedDir = customConfDir.toString.replace("\\", "\\\\")
    Files.write(
      confFile,
      s"""ergo.node.nipopowV2 {
         |  serve = true
         |  bundleDir = "$escapedDir"
         |}
         |""".stripMargin.getBytes(StandardCharsets.UTF_8)
    )
    val loaded = ErgoSettingsReader.read(Args(Some(confFile.toString), None))
    loaded.nodeSettings.nipopowV2Settings shouldBe
      NipopowV2Settings(serve = true, bundleDir = Some(customConfDir.toString))
  }

  it should "serve /nipopow/v2/info, certificate, tail, and l1-archive over GET/HEAD with EIP-0054 headers, ETag/304, CORS, and V1 coexistence" in {
    val fix = writeValidBundle()
    val v2Settings = settingsWithBundleDir(fix.dir)
    val service = ErgoHttpService(
      apiRoutes = Seq(
        NipopowApiRoute(nodeViewRef, utxoReadersRef, v2Settings),
        NipopowV2ApiRoute(utxoReadersRef, v2Settings)
      ),
      swaggerRoute = SwaggerRoute(v2Settings.scorexSettings.restApi, swaggerConfig = ""),
      panelRoute = NodePanelRoute()
    )
    val route: Route = service.compositeRoute

    // V1 route continues to work unchanged alongside V2
    Get("/nipopow/popowHeaderByHeight/2") ~> route ~> check {
      status shouldBe StatusCodes.OK
    }

    // CORS preflight permits HEAD and If-None-Match
    Options("/nipopow/v2/certificate") ~> route ~> check {
      status shouldBe StatusCodes.OK
      header[`Access-Control-Allow-Methods`].exists(_.methods.contains(HttpMethods.HEAD)) shouldBe true
      header[`Access-Control-Allow-Headers`].exists(_.headers.contains("If-None-Match")) shouldBe true
    }

    // 4.1 GET & HEAD /nipopow/v2/info
    Get("/nipopow/v2/info") ~> route ~> check {
      status shouldBe StatusCodes.OK
      header[`Access-Control-Allow-Origin`] shouldBe Some(`Access-Control-Allow-Origin`.*)
      header("Access-Control-Expose-Headers").map(_.value()) shouldBe
        Some("ETag, Content-Length, Cache-Control")
      val json = responseAs[Json]
      val c = json.hcursor
      c.downField("specVersion").as[String] shouldBe Right("v2.1")
      c.downField("profile").as[String] shouldBe Right("V2Production128")
      c.downField("snapshotTipHeight").as[Int] shouldBe Right(fix.tipHeight)
      c.downField("snapshotTipId").as[String] shouldBe Right(fix.tipId)
      c.downField("nodeFullHeight").as[Int] shouldBe Right(history.fullBlockHeight)
      c.downField("ziskRootVk").as[Vector[String]] shouldBe Right(validVkLimbs)
      c.downField("artifacts").downField("ziskStirCertGz").downField("file").focus shouldBe None
      c.downField("artifacts").downField("ziskStirCertGz").downField("sha256").as[String] shouldBe
        Right(sha256Hex(fix.ziskCertGz))
    }

    Head("/nipopow/v2/info") ~> route ~> check {
      status shouldBe StatusCodes.OK
      responseEntity.contentLengthOption.exists(_ > 0L) shouldBe true
      responseAs[ByteString] shouldBe ByteString.empty
    }

    // 4.2 GET & HEAD /nipopow/v2/certificate defaults (backend=zisk-stir, encoding=gzip)
    val ziskGzSha = sha256Hex(fix.ziskCertGz)
    Get("/nipopow/v2/certificate") ~> route ~> check {
      status shouldBe StatusCodes.OK
      contentType shouldBe ContentTypes.`application/octet-stream`
      header[`ETag`] shouldBe Some(`ETag`(EntityTag(ziskGzSha)))
      header("Cache-Control").map(_.value()) shouldBe Some("public, max-age=60")
      header("Access-Control-Expose-Headers").map(_.value()) shouldBe
        Some("ETag, Content-Length, Cache-Control")
      responseAs[ByteString].toArray shouldBe fix.ziskCertGz
    }

    Head(s"/nipopow/v2/certificate?tip=${fix.tipHeight}") ~> route ~> check {
      status shouldBe StatusCodes.OK
      contentType shouldBe ContentTypes.`application/octet-stream`
      responseEntity.contentLengthOption shouldBe Some(fix.ziskCertGz.length.toLong)
      header[`ETag`] shouldBe Some(`ETag`(EntityTag(ziskGzSha)))
      header("Cache-Control").map(_.value()) shouldBe Some("public, max-age=31536000, immutable")
      responseAs[ByteString] shouldBe ByteString.empty
    }

    // Immutable Cache-Control when &tip=<snapshotTipHeight> is specified + 304 Not Modified on If-None-Match
    Get(s"/nipopow/v2/certificate?backend=dual&encoding=gzip&tip=${fix.tipHeight}") ~> route ~> check {
      status shouldBe StatusCodes.OK
      header[`ETag`] shouldBe Some(`ETag`(EntityTag(sha256Hex(fix.dualCertGz))))
      header("Cache-Control").map(_.value()) shouldBe Some("public, max-age=31536000, immutable")
      responseAs[ByteString].toArray shouldBe fix.dualCertGz
    }

    Get(s"/nipopow/v2/certificate?tip=${fix.tipHeight}") ~> addHeader(`If-None-Match`(EntityTag(ziskGzSha))) ~> route ~> check {
      status shouldBe StatusCodes.NotModified
      header[`ETag`] shouldBe Some(`ETag`(EntityTag(ziskGzSha)))
      header("Cache-Control").map(_.value()) shouldBe Some("public, max-age=31536000, immutable")
    }

    // Raw certificate encoding
    Get("/nipopow/v2/certificate?backend=zisk-stir&encoding=raw") ~> route ~> check {
      status shouldBe StatusCodes.OK
      contentType shouldBe ContentTypes.`application/octet-stream`
      responseAs[ByteString].toArray shouldBe fix.ziskCertRaw
    }

    // 4.3 GET /nipopow/v2/tail (default gzip & raw)
    Get("/nipopow/v2/tail") ~> route ~> check {
      status shouldBe StatusCodes.OK
      contentType shouldBe ContentTypes.`application/octet-stream`
      header[`ETag`] shouldBe Some(`ETag`(EntityTag(sha256Hex(fix.tailGz))))
      responseAs[ByteString].toArray shouldBe fix.tailGz
    }
    Get(s"/nipopow/v2/tail?encoding=raw&tip=${fix.tipHeight}") ~> route ~> check {
      status shouldBe StatusCodes.OK
      header("Cache-Control").map(_.value()) shouldBe Some("public, max-age=31536000, immutable")
      responseAs[ByteString].toArray shouldBe fix.tailRaw
    }

    // 4.4 GET /nipopow/v2/l1-archive
    Get(s"/nipopow/v2/l1-archive?tip=${fix.tipHeight}") ~> route ~> check {
      status shouldBe StatusCodes.OK
      contentType shouldBe ContentTypes.`application/octet-stream`
      header[`ETag`] shouldBe Some(`ETag`(EntityTag(sha256Hex(fix.l1ArchiveGz))))
      header("Cache-Control").map(_.value()) shouldBe Some("public, max-age=31536000, immutable")
      responseAs[ByteString].toArray shouldBe fix.l1ArchiveGz
    }
  }

  it should "return 400 on invalid query params (even when bundle is absent) and 404 on missing artifacts or mismatched tip" in {
    val missingDir = createTempDir.toPath.resolve("does-not-exist")
    val missingRoute = NipopowV2ApiRoute(utxoReadersRef, settingsWithBundleDir(missingDir), 0L, 0L).route
    Get("/nipopow/v2/certificate?tip=notanint") ~> missingRoute ~> check {
      status shouldBe StatusCodes.BadRequest
    }
    Get("/nipopow/v2/tail?tip=0") ~> missingRoute ~> check {
      status shouldBe StatusCodes.BadRequest
    }
    Get("/nipopow/v2/l1-archive?tip=-5") ~> missingRoute ~> check {
      status shouldBe StatusCodes.BadRequest
    }
    // Missing bundle returns sanitized 503 without leaking host filesystem paths
    Get("/nipopow/v2/info") ~> missingRoute ~> check {
      status shouldBe StatusCodes.ServiceUnavailable
      val body = responseAs[Json].noSpaces
      body should not include missingDir.toString
      body should not include "does-not-exist"
    }

    val fix = writeValidBundle(includeDual = false, includeRaw = false, includeL1Archive = false)
    val route = NipopowV2ApiRoute(utxoReadersRef, settingsWithBundleDir(fix.dir), 0L, 0L).route

    Get("/nipopow/v2/certificate?backend=openvm") ~> route ~> check {
      status shouldBe StatusCodes.BadRequest
    }
    Get("/nipopow/v2/certificate?encoding=brotli") ~> route ~> check {
      status shouldBe StatusCodes.BadRequest
    }
    Get("/nipopow/v2/tail?encoding=xz") ~> route ~> check {
      status shouldBe StatusCodes.BadRequest
    }
    Get(s"/nipopow/v2/certificate?tip=${fix.tipHeight + 1}") ~> route ~> check {
      status shouldBe StatusCodes.NotFound
    }
    Get("/nipopow/v2/certificate?backend=dual&encoding=gzip") ~> route ~> check {
      status shouldBe StatusCodes.NotFound
    }
    Get("/nipopow/v2/certificate?backend=zisk-stir&encoding=raw") ~> route ~> check {
      status shouldBe StatusCodes.NotFound
    }
    Get("/nipopow/v2/tail?encoding=raw") ~> route ~> check {
      status shouldBe StatusCodes.NotFound
    }
    Get("/nipopow/v2/l1-archive") ~> route ~> check {
      status shouldBe StatusCodes.NotFound
    }
  }

  it should "refuse serving with 503 when snapshotTipId or snapshotTipHeight does not match this node's canonical chain (EIP-0054 §4.5)" in {
    val wrongId = "0" * 64
    val mismatchFix = writeValidBundle(tipHeight = history.headersHeight, tipId = wrongId)
    val mismatchRoute = NipopowV2ApiRoute(utxoReadersRef, settingsWithBundleDir(mismatchFix.dir), 0L, 0L).route

    Get("/nipopow/v2/info") ~> mismatchRoute ~> check {
      status shouldBe StatusCodes.ServiceUnavailable
    }
    Get("/nipopow/v2/certificate") ~> mismatchRoute ~> check {
      status shouldBe StatusCodes.ServiceUnavailable
    }

    val futureHeightFix = writeValidBundle(tipHeight = history.headersHeight + 50, tipId = history.bestHeaderOpt.get.id)
    val futureRoute = NipopowV2ApiRoute(utxoReadersRef, settingsWithBundleDir(futureHeightFix.dir), 0L, 0L).route

    Get("/nipopow/v2/info") ~> futureRoute ~> check {
      status shouldBe StatusCodes.ServiceUnavailable
    }
  }

  it should "reject downgraded profile, invalid ziskRootVk, path traversal, cert magic/backend/profile mismatch, and sha256 tampering fail-closed" in {
    // 1. Downgraded manifest profile
    val f1 = writeValidBundle()
    val infoPath1 = f1.dir.resolve(NipopowV2BundleStore.ManifestFileName)
    val downgradedManifest = new String(Files.readAllBytes(infoPath1), StandardCharsets.UTF_8)
      .replace("\"V2Production128\"", "\"V2Production\"")
    Files.write(infoPath1, downgradedManifest.getBytes(StandardCharsets.UTF_8))
    assertLeftContains(newStore(f1.dir).loadValidatedDetailed(), "unsupported profile")

    // 2. Bare JSON numbers, u64 overflow, leading zeros, and wrong count in ziskRootVk
    val f2 = writeValidBundle()
    val infoPath2 = f2.dir.resolve(NipopowV2BundleStore.ManifestFileName)
    val numericVk = new String(Files.readAllBytes(infoPath2), StandardCharsets.UTF_8)
      .replace("\"11772000642296811191\"", "11772000642296811191")
    Files.write(infoPath2, numericVk.getBytes(StandardCharsets.UTF_8))
    newStore(f2.dir).loadValidatedDetailed().isLeft shouldBe true

    // Exact u64::MAX accepted; u64::MAX + 1, leading zero, and 3-element array rejected
    val fMaxU64 = writeValidBundle(vkLimbs = Vector("0", "1", "18446744073709551615", "42"))
    newStore(fMaxU64.dir).loadValidatedDetailed().isRight shouldBe true

    val fOverflowVk = writeValidBundle(vkLimbs = Vector("0", "1", "18446744073709551616", "42"))
    assertLeftContains(newStore(fOverflowVk.dir).loadValidatedDetailed(), "exceeds u64 range")

    val fLeadZeroVk = writeValidBundle(vkLimbs = Vector("01", "1", "2", "3"))
    assertLeftContains(newStore(fLeadZeroVk.dir).loadValidatedDetailed(), "canonical unsigned decimal")

    val fShortVk = writeValidBundle(vkLimbs = Vector("1", "2", "3"))
    assertLeftContains(newStore(fShortVk.dir).loadValidatedDetailed(), "exactly 4 decimal u64 strings")

    // 3. Path traversal in artifact filename
    val f3 = writeValidBundle()
    val infoPath3 = f3.dir.resolve(NipopowV2BundleStore.ManifestFileName)
    val traversal = new String(Files.readAllBytes(infoPath3), StandardCharsets.UTF_8)
      .replace("\"zisk-stir.npv2.bin.gz\"", "\"../escape.gz\"")
    Files.write(infoPath3, traversal.getBytes(StandardCharsets.UTF_8))
    assertLeftContains(newStore(f3.dir).loadValidatedDetailed(), "invalid artifact filename")

    // 4. Downgraded ProfileId ordinal, wrong magic, wrong backend ordinal, and <16 B cert payload
    def rewriteSingleCert(badBytes: Array[Byte]): Either[String, _] = {
      val fx = writeValidBundle(includeDual = false, includeRaw = false, includeL1Archive = false)
      val badGz = gzip(badBytes)
      Files.write(fx.dir.resolve(NipopowV2BundleStore.DefaultZiskStirCertGz), badGz)
      val p = fx.dir.resolve(NipopowV2BundleStore.ManifestFileName)
      val updated = new String(Files.readAllBytes(p), StandardCharsets.UTF_8)
        .replace(sha256Hex(fx.ziskCertGz), sha256Hex(badGz))
        .replace("\"bytes\" : " + fx.ziskCertGz.length, "\"bytes\" : " + badGz.length)
      Files.write(p, updated.getBytes(StandardCharsets.UTF_8))
      newStore(fx.dir).loadValidatedDetailed()
    }
    assertLeftContains(rewriteSingleCert(makeCertBytes(NipopowV2BundleStore.BackendOrdZiskStir, profileOrd = 0)), "V2Production128")
    assertLeftContains(rewriteSingleCert(makeCertBytes(NipopowV2BundleStore.BackendOrdDual, profileOrd = 2)), "backend ordinal")
    assertLeftContains(rewriteSingleCert("BADMAGIC".getBytes(StandardCharsets.US_ASCII) ++ new Array[Byte](24)), "invalid V2Certificate magic")
    assertLeftContains(rewriteSingleCert("NPV2MMR1".getBytes(StandardCharsets.US_ASCII)), "too short")

    // 5. Empty L1 archive rejected
    val fEmptyL1 = writeValidBundle(includeDual = false, includeRaw = false, includeL1Archive = true)
    val emptyGz = gzip(Array.emptyByteArray)
    Files.write(fEmptyL1.dir.resolve(NipopowV2BundleStore.DefaultZiskL1Archive), emptyGz)
    val infoL1 = fEmptyL1.dir.resolve(NipopowV2BundleStore.ManifestFileName)
    val updL1 = new String(Files.readAllBytes(infoL1), StandardCharsets.UTF_8)
      .replace(sha256Hex(fEmptyL1.l1ArchiveGz), sha256Hex(emptyGz))
      .replace("\"bytes\" : " + fEmptyL1.l1ArchiveGz.length, "\"bytes\" : " + emptyGz.length)
    Files.write(infoL1, updL1.getBytes(StandardCharsets.UTF_8))
    assertLeftContains(newStore(fEmptyL1.dir).loadValidatedDetailed(), "empty gzip payload")

    // 6. SHA-256 tamper on disk without updating manifest
    val f5 = writeValidBundle()
    val tampered = f5.ziskCertGz.clone()
    tampered(tampered.length - 1) = (tampered(tampered.length - 1) ^ 0x01).toByte
    Files.write(f5.dir.resolve(NipopowV2BundleStore.DefaultZiskStirCertGz), tampered)
    newStore(f5.dir).loadValidatedDetailed().isLeft shouldBe true
  }

  it should "reject trailing bytes, multi-member gzip, gzip bombs, RFC 1952 header faults, 8192-byte boundary straddles, and malformed u32le tails" in {
    val tmpDir = createTempDir.toPath
    val validPayload = makeCertBytes(NipopowV2BundleStore.BackendOrdZiskStir)
    val cleanGz = gzip(validPayload)

    def checkGz(
      name: String,
      bytes: Array[Byte],
      maxDec: Long = NipopowV2BundleStore.MaxCertRawBytes,
      expectedTailHeaders: Option[Long] = None
    ): Either[String, Array[Byte]] = {
      val p = tmpDir.resolve(name)
      Files.write(p, bytes)
      NipopowV2BundleStore.verifySingleMemberGzipFile(
        name,
        p,
        bytes.length.toLong,
        sha256Hex(bytes),
        NipopowV2BundleStore.MaxCertCompressedBytes,
        maxDec,
        expectedTailHeaders
      )
    }

    // Trailing single zero byte & concatenated 2-member gzip stream
    assertLeftContains(checkGz("trailing.gz", cleanGz :+ 0.toByte), "trailing bytes")
    assertLeftContains(checkGz("two-members.gz", cleanGz ++ gzip("second".getBytes(StandardCharsets.UTF_8))), "trailing bytes")

    // Gzip bomb stopping immediately at exact cap + 1
    val bombGz = gzip(new Array[Byte](2 * 1024 * 1024))
    assertLeftContains(checkGz("bomb.gz", bombGz, maxDec = 1024L * 1024L), "decompressed payload exceeds cap")

    // Corrupt CRC32, corrupt ISIZE, reserved FLG bit 0x20, non-DEFLATE CM=9
    val badCrc = cleanGz.clone(); badCrc(badCrc.length - 8) = (badCrc(badCrc.length - 8) ^ 0x01).toByte
    assertLeftContains(checkGz("bad-crc.gz", badCrc), "CRC32 mismatch")
    val badIsize = cleanGz.clone(); badIsize(badIsize.length - 1) = (badIsize(badIsize.length - 1) ^ 0x01).toByte
    assertLeftContains(checkGz("bad-isize.gz", badIsize), "ISIZE mismatch")
    val badFlg = cleanGz.clone(); badFlg(3) = (badFlg(3) | 0x20).toByte
    assertLeftContains(checkGz("bad-flg.gz", badFlg), "reserved gzip header flags")
    val badCm = cleanGz.clone(); badCm(2) = 9.toByte
    assertLeftContains(checkGz("bad-cm.gz", badCm), "unsupported gzip compression method")

    // Gzip trailer straddling 8192-byte inBuf boundary across all rem values (0, 1..8, and trailing byte at 8192/8193)
    val baseDeflateAndTrailer = java.util.Arrays.copyOfRange(cleanGz, 10, cleanGz.length)
    val baseDeflateLen = baseDeflateAndTrailer.length - 8
    // Add FCOMMENT padding so (10 + commentLen + 1 + baseDeflateLen) lands right around 8192
    for (rem <- 0 to 8) {
      // Total bytes before trailer = 8192 - rem (so inBuf chunk holds exactly `rem` bytes of trailer)
      // Since 10 + commentLen + 1 + baseDeflateLen = 8192 - rem (for rem > 0) or 8192 (for rem == 0)
      val preTrailerTarget = 8192 - rem
      val commentLen = preTrailerTarget - 11 - baseDeflateLen
      val hdr = Array[Byte](0x1f, 0x8b.toByte, 8, 0x10, 0, 0, 0, 0, 0, 3) ++
        Array.fill[Byte](commentLen)('c'.toByte) ++ Array[Byte](0)
      val exactBoundaryGz = hdr ++ baseDeflateAndTrailer
      checkGz(s"boundary-rem-$rem.gz", exactBoundaryGz).isRight shouldBe true
      assertLeftContains(checkGz(s"boundary-rem-$rem-trail.gz", exactBoundaryGz :+ 0x42.toByte), "trailing bytes")
    }

    // Malformed .u32le tail frames: >514, 0, unsigned > 2^31 (0x80000001), truncated len/payload, wrong header count
    assertLeftContains(checkGz("tail-515.gz", gzip(makeTailBytes(Seq(515))), expectedTailHeaders = Some(1L)), "invalid Ergo header length 515")
    assertLeftContains(checkGz("tail-0.gz", gzip(makeTailBytes(Seq(0))), expectedTailHeaders = Some(1L)), "invalid Ergo header length 0")
    val highBitLen = Array[Byte](1, 0, 0, 0x80.toByte, 0xaa.toByte)
    assertLeftContains(checkGz("tail-u32high.gz", gzip(highBitLen), expectedTailHeaders = Some(1L)), "invalid Ergo header length 2147483649")
    assertLeftContains(checkGz("tail-trunclen.gz", gzip(Array[Byte](10, 0, 0)), expectedTailHeaders = Some(1L)), "truncated u32le header length")
    assertLeftContains(checkGz("tail-truncpay.gz", gzip(u32le(10) ++ new Array[Byte](9)), expectedTailHeaders = Some(1L)), "truncated u32le header payload")
    assertLeftContains(checkGz("tail-wrongcnt.gz", gzip(makeTailBytes(Seq(10, 10))), expectedTailHeaders = Some(3L)), "tail header count 2 does not match")

    // .u32le 4-byte length field split across the 8192-byte outBuf boundary (32 * 256 = 8192 -> offset 8190 splits u32le)
    val splitTail = makeTailBytes(Seq.fill(40)(205)) // 40 * 209 = 8360 B, frame 39 starts at 39*209 = 8151, frame 40 at 8360; test offset 8190 explicitly:
    val splitTailExact = makeTailBytes(Seq.fill(16)(507) ++ Seq(10, 10)) // 16 * 511 = 8176, + (4+10) = 8190 -> next 4-byte len spans 8190..8193 across 8192!
    checkGz("tail-split-8192.gz", gzip(splitTailExact), expectedTailHeaders = Some(18L)).isRight shouldBe true
    checkGz("tail-multi.gz", gzip(splitTail), expectedTailHeaders = Some(40L)).isRight shouldBe true
  }

  it should "accept valid single-member gzip streams carrying RFC 1952 FEXTRA, FNAME, FCOMMENT, and FHCRC headers (and reject bad FHCRC)" in {
    val tmpDir = createTempDir.toPath
    val payload = makeCertBytes(NipopowV2BundleStore.BackendOrdZiskStir)
    val baseGz = gzip(payload)
    val deflateAndTrailer = java.util.Arrays.copyOfRange(baseGz, 10, baseGz.length)
    val hdrBaos = new ByteArrayOutputStream()
    val flg = 0x04 | 0x08 | 0x10 | 0x02 // FEXTRA | FNAME | FCOMMENT | FHCRC
    hdrBaos.write(Array[Byte](0x1f, 0x8b.toByte, 8, flg.toByte, 0, 0, 0, 0, 0, 3))
    hdrBaos.write(Array[Byte](3, 0, 'A', 'B', 'C'))
    hdrBaos.write("cert.bin\u0000".getBytes(StandardCharsets.US_ASCII))
    hdrBaos.write("eip0054\u0000".getBytes(StandardCharsets.US_ASCII))
    val hdrBytes = hdrBaos.toByteArray
    val crc = new CRC32()
    crc.update(hdrBytes)
    val fhcrc = (crc.getValue & 0xffffL).toInt
    val fullGz = hdrBytes ++ Array[Byte]((fhcrc & 0xff).toByte, ((fhcrc >>> 8) & 0xff).toByte) ++ deflateAndTrailer

    val gzFile = tmpDir.resolve("rfc1952-opts.gz")
    Files.write(gzFile, fullGz)
    val res = NipopowV2BundleStore.verifySingleMemberGzipFile(
      "cert",
      gzFile,
      fullGz.length.toLong,
      sha256Hex(fullGz),
      NipopowV2BundleStore.MaxCertCompressedBytes,
      NipopowV2BundleStore.MaxCertRawBytes,
      expectedTailHeaders = None
    )
    res match {
      case Right(prefix) => prefix.take(8) shouldBe "NPV2MMR1".getBytes(StandardCharsets.US_ASCII)
      case Left(err)     => fail(s"Expected valid RFC 1952 gzip with optional fields, got Left($err)")
    }

    // Corrupt FHCRC rejected
    val badFhcrcGz = hdrBytes ++ Array[Byte](((fhcrc ^ 1) & 0xff).toByte, ((fhcrc >>> 8) & 0xff).toByte) ++ deflateAndTrailer
    val badFhcrcFile = tmpDir.resolve("rfc1952-bad-fhcrc.gz")
    Files.write(badFhcrcFile, badFhcrcGz)
    assertLeftContains(
      NipopowV2BundleStore.verifySingleMemberGzipFile(
        "cert",
        badFhcrcFile,
        badFhcrcGz.length.toLong,
        sha256Hex(badFhcrcGz),
        NipopowV2BundleStore.MaxCertCompressedBytes,
        NipopowV2BundleStore.MaxCertRawBytes,
        expectedTailHeaders = None
      ),
      "header CRC16 mismatch"
    )
  }

  it should "automatically reload updated bundle artifacts and detect atomic bundleDir symlink rotation" in {
    val fix1 = writeValidBundle(includeDual = false, includeRaw = false, includeL1Archive = false, payloadTag = 0x11)
    val route = NipopowV2ApiRoute(utxoReadersRef, settingsWithBundleDir(fix1.dir), freshnessCheckIntervalMs = 0L, negativeCacheTtlMs = 0L).route

    Get("/nipopow/v2/certificate") ~> route ~> check {
      status shouldBe StatusCodes.OK
      header[`ETag`] shouldBe Some(`ETag`(EntityTag(sha256Hex(fix1.ziskCertGz))))
    }

    // Update certificate and info.json with new payload bytes
    val newCertRaw = makeCertBytes(NipopowV2BundleStore.BackendOrdZiskStir, payloadTag = 0x77) ++ Array[Byte](1, 2, 3)
    val newCertGz = gzip(newCertRaw)
    Files.write(fix1.dir.resolve(NipopowV2BundleStore.DefaultZiskStirCertGz), newCertGz)
    val infoPath = fix1.dir.resolve(NipopowV2BundleStore.ManifestFileName)
    val updatedManifest = new String(Files.readAllBytes(infoPath), StandardCharsets.UTF_8)
      .replace(sha256Hex(fix1.ziskCertGz), sha256Hex(newCertGz))
      .replace("\"bytes\" : " + fix1.ziskCertGz.length, "\"bytes\" : " + newCertGz.length)
    Files.write(infoPath, updatedManifest.getBytes(StandardCharsets.UTF_8))

    Get("/nipopow/v2/certificate") ~> route ~> check {
      status shouldBe StatusCodes.OK
      header[`ETag`] shouldBe Some(`ETag`(EntityTag(sha256Hex(newCertGz))))
      responseAs[ByteString].toArray shouldBe newCertGz
    }

    // Atomic bundleDir symlink rotation (runs wherever OS permits symlink creation, e.g. Linux CI / Windows Dev Mode)
    val parent = createTempDir.toPath
    val dirA = Files.createDirectory(parent.resolve("v1"))
    val dirB = Files.createDirectory(parent.resolve("v2"))
    val link = parent.resolve("current")
    val fixA = writeValidBundle(dirOpt = Some(dirA), includeDual = false, includeRaw = false, includeL1Archive = false, payloadTag = 0x21)
    val fixB = writeValidBundle(dirOpt = Some(dirB), includeDual = false, includeRaw = false, includeL1Archive = false, payloadTag = 0x31)

    if (Try(Files.createSymbolicLink(link, dirA)).isSuccess) {
      val symRoute = NipopowV2ApiRoute(utxoReadersRef, settingsWithBundleDir(link), freshnessCheckIntervalMs = 0L, negativeCacheTtlMs = 0L).route
      Get("/nipopow/v2/certificate") ~> symRoute ~> check {
        status shouldBe StatusCodes.OK
        header[`ETag`] shouldBe Some(`ETag`(EntityTag(sha256Hex(fixA.ziskCertGz))))
      }
      Files.delete(link)
      Files.createSymbolicLink(link, dirB)
      Get("/nipopow/v2/certificate") ~> symRoute ~> check {
        status shouldBe StatusCodes.OK
        header[`ETag`] shouldBe Some(`ETag`(EntityTag(sha256Hex(fixB.ziskCertGz))))
      }
    }
  }

  it should "cache negative validation results for negativeCacheTtlMs and validate real external bundles when NPV2_REAL_BUNDLE_DIR is set" in {
    // Negative cache: missing bundle dir stays cached as 503 during TTL even if files appear immediately
    val lateDir = createTempDir.toPath
    val negRoute = NipopowV2ApiRoute(
      utxoReadersRef,
      settingsWithBundleDir(lateDir),
      freshnessCheckIntervalMs = 0L,
      negativeCacheTtlMs = 60000L
    ).route
    Get("/nipopow/v2/info") ~> negRoute ~> check {
      status shouldBe StatusCodes.ServiceUnavailable
    }
    writeValidBundle(dirOpt = Some(lateDir), includeDual = false, includeRaw = false, includeL1Archive = false)
    // Still returns cached 503 inside negativeCacheTtlMs (prevents repeated disk/CPU DoS on invalid bundles)
    Get("/nipopow/v2/info") ~> negRoute ~> check {
      status shouldBe StatusCodes.ServiceUnavailable
    }

    // Optional real mainnet bundle smoke check (activated only when NPV2_REAL_BUNDLE_DIR is provided)
    sys.env.get("NPV2_REAL_BUNDLE_DIR").filter(_.trim.nonEmpty).foreach { dirStr =>
      val realStore = newStore(Paths.get(dirStr))
      realStore.loadValidatedDetailed() match {
        case Right(bundle) =>
          bundle.profile shouldBe "V2Production128"
          bundle.dualCertGz.isDefined shouldBe true
          bundle.ziskStirCertGz.isDefined shouldBe true
          bundle.tailGz.isDefined shouldBe true
          bundle.ziskL1Archive.isDefined shouldBe true
          log.info(
            s"REAL_MAINNET_BUNDLE_STORE_PASS: tip=${bundle.snapshotTipHeight} " +
            s"dual=${bundle.dualCertGz.get.bytes}B zisk=${bundle.ziskStirCertGz.get.bytes}B " +
            s"tail=${bundle.tailGz.get.bytes}B l1=${bundle.ziskL1Archive.get.bytes}B"
          )
        case Left(err) =>
          fail(s"Real mainnet bundle failed NipopowV2BundleStore validation: $err")
      }
    }
  }
}
