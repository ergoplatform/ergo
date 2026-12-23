package org.ergoplatform.http.routes

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path, Paths}
import java.security.MessageDigest

import akka.http.scaladsl.model.headers._
import akka.http.scaladsl.model.{ContentTypes, MediaTypes, StatusCode, StatusCodes}
import akka.http.scaladsl.server.Route
import akka.http.scaladsl.testkit.ScalatestRouteTest
import akka.util.ByteString
import de.heikoseeberger.akkahttpcirce.FailFastCirceSupport
import io.circe.Json
import io.circe.syntax._
import org.ergoplatform.http.api.{NipopowV2ApiRoute, NipopowV2Bundle, NipopowV2BundleStore}
import org.ergoplatform.http.{ErgoHttpService, NodePanelRoute, SwaggerRoute}
import org.ergoplatform.settings.{Args, ErgoSettings, ErgoSettingsReader, NipopowV2Settings}
import org.ergoplatform.utils.Stubs
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scorex.util.encode.Base16

import scala.concurrent.Await
import scala.concurrent.duration._
import scala.util.Try

class NipopowV2ApiRouteSpec extends AnyFlatSpec
  with Matchers
  with ScalatestRouteTest
  with FailFastCirceSupport
  with Stubs {
  import org.ergoplatform.utils.ErgoNodeTestConstants._

  // The tests of this build use two versions of Akka HTTP, and `~!>` starts a server
  override def testConfigSource: String = "akka.fail-mixed-versions = off"

  private val tip = history.bestHeaderOpt.get

  // Requests under /nipopow/v2 and the artifact that each one selects
  private val requests = Seq(
    "certificate"                                     -> "ziskStirCertGz",
    "certificate?encoding=raw"                        -> "ziskStirCertRaw",
    s"certificate?backend=dual&tip=${tip.height}"     -> "dualCertGz",
    "certificate?encoding=raw&backend=dual"           -> "dualCertRaw",
    "tail?encoding=gzip"                              -> "tailGz",
    s"tail?tip=${tip.height}&encoding=raw"            -> "tailRaw",
    "l1-archive"                                      -> "ziskL1Archive"
  )

  private def sha256(bytes: Array[Byte]): String = Base16.encode(MessageDigest.getInstance("SHA-256").digest(bytes))

  /**
    * Writes a bundle for the best header of the test chain and returns its files. Two versions have the same sizes
    * and different dates.
    */
  private def writeBundle(directory: Path,
                          version: Int = 1,
                          editInfo: Json => Json = identity): Map[String, Array[Byte]] = {
    def write(file: String, bytes: Array[Byte]): Unit =
      Files.setLastModifiedTime(Files.write(directory.resolve(file), bytes), FileTime.fromMillis(version * 10000L))
    val files = requests.map { case (_, name) => name -> s"$name $version".getBytes(UTF_8) }.toMap
    files.foreach { case (name, bytes) => write(NipopowV2Bundle.FileNames(name), bytes) }
    val info = Json.obj(
      "specVersion"       -> "v2.1".asJson,
      "profile"           -> "V2Production128".asJson,
      "snapshotTipHeight" -> tip.height.asJson,
      "snapshotTipId"     -> tip.id.toString.asJson,
      "bootstrapHeight"   -> 1.asJson,
      "queryMatureHeight" -> 2.asJson,
      "statementSha256"   -> ("e7" * 32).asJson,
      "ziskRootVk"        -> Seq("11772000642296811191", "2917608110684279903", "7269122849900466967", "42").asJson,
      "availableBackends" -> Seq("DualZiskV14OpenVmV21", "ZiskStirV14").asJson,
      "artifacts"         -> files.map { case (name, bytes) =>
        name -> Json.obj("bytes" -> bytes.length.asJson, "sha256" -> sha256(bytes).asJson)
      }.asJson
    )
    write(NipopowV2Bundle.InfoFile, editInfo(info).spaces2.getBytes(UTF_8))
    files
  }

  private def newDirectory(): Path = createTempDir.toPath

  private def settingsFor(directory: Path): ErgoSettings = settings.copy(nodeSettings =
    settings.nodeSettings.copy(nipopowV2Settings = NipopowV2Settings(serve = true, Some(directory.toString))))

  private def routeFor(directory: Path): Route = NipopowV2ApiRoute(utxoReadersRef, settingsFor(directory)).route

  private def checkHeaders(cacheControl: String): Unit = {
    headers.filter(_.is("cache-control")).map(_.value) shouldBe Seq(cacheControl)
    header("Access-Control-Expose-Headers").map(_.value) shouldBe
      Some("ETag, Content-Encoding, Content-Length, Cache-Control")
  }

  private def checkFile(bytes: Array[Byte]): Unit = {
    status shouldBe StatusCodes.OK
    checkHeaders("public, no-cache, no-transform")
    header[ETag] shouldBe Some(ETag(EntityTag(sha256(bytes))))
    header("Content-Encoding") shouldBe None
    contentType shouldBe ContentTypes.`application/octet-stream`
    responseEntity.contentLengthOption shouldBe Some(bytes.length)
    responseAs[ByteString].toArray shouldBe bytes
  }

  private def checkError(code: StatusCode): Unit = {
    status shouldBe code
    checkHeaders("no-store")
  }

  it should "be off by default" in {
    ErgoSettingsReader.read().nodeSettings.nipopowV2Settings shouldBe NipopowV2Settings(serve = false, None)
    NipopowV2Settings().directory("node") shouldBe Paths.get("node", "nipopow-v2")

    val config = newDirectory().resolve("node.conf")
    Files.write(config, "ergo.node.nipopowV2 { serve = true, bundleDir = files }".getBytes(UTF_8))
    val read = ErgoSettingsReader.read(Args(Some(config.toString), None)).nodeSettings.nipopowV2Settings
    read shouldBe NipopowV2Settings(serve = true, Some("files"))
    read.directory("node") shouldBe Paths.get("files")
  }

  it should "serve each file, or 304 to a client that has it" in {
    val directory = newDirectory()
    val files = writeBundle(directory)
    val route = routeFor(directory)
    requests.foreach { case (path, name) =>
      Get(s"/nipopow/v2/$path") ~> route ~> check(checkFile(files(name)))
      val current = EntityTag(sha256(files(name)))
      Get(s"/nipopow/v2/$path") ~> `If-None-Match`(current) ~> route ~> check {
        status shouldBe StatusCodes.NotModified
        header[ETag] shouldBe Some(ETag(current))
        checkHeaders("public, no-cache, no-transform")
      }
      Get(s"/nipopow/v2/$path") ~> `If-None-Match`(EntityTag("0" * 64)) ~> Accept(MediaTypes.`application/json`) ~>
        route ~> check(checkFile(files(name)))
    }
  }

  it should "describe the snapshot" in {
    val directory = newDirectory()
    writeBundle(directory)
    val written = io.circe.parser.parse(new String(Files.readAllBytes(directory.resolve("info.json")), UTF_8))
    Get("/nipopow/v2/info") ~> Accept(MediaTypes.`application/octet-stream`) ~> routeFor(directory) ~> check {
      status shouldBe StatusCodes.OK
      checkHeaders("public, no-cache, no-transform")
      val info = responseAs[Json].hcursor
      info.get[Int]("nodeFullHeight") shouldBe Right(history.fullBlockHeight)
      info.downField("nodeFullHeight").delete.top shouldBe written.toOption
    }
  }

  it should "work in the HTTP server of the node, with HEAD and from a browser" in {
    val directory = newDirectory()
    val file = writeBundle(directory)("tailGz")
    val api = NipopowV2ApiRoute(utxoReadersRef, settingsFor(directory))
    val swagger = SwaggerRoute(settings.scorexSettings.restApi, swaggerConfig = "")
    val node = ErgoHttpService(Seq(api), swagger, NodePanelRoute()).compositeRoute

    Get("/nipopow/v2/tail") ~!> node ~> check(checkFile(file))
    Head("/nipopow/v2/tail") ~!> node ~> check {
      status shouldBe StatusCodes.OK
      header[ETag] shouldBe Some(ETag(EntityTag(sha256(file))))
      responseEntity.contentLengthOption shouldBe Some(file.length)
      Await.result(responseEntity.dataBytes.runFold(ByteString.empty)(_ ++ _), 5.seconds) shouldBe ByteString.empty
    }
    Head("/nipopow/v2/tail?tip=1") ~!> node ~> check(checkError(StatusCodes.NotFound))
    Options("/nipopow/v2/tail") ~!> node ~> check {
      header[`Access-Control-Allow-Origin`] shouldBe Some(`Access-Control-Allow-Origin`.*)
      header[`Access-Control-Allow-Headers`].exists(_.headers.contains("If-None-Match")) shouldBe true
    }
  }

  it should "refuse unknown, repeated, empty and invalid parameters" in {
    val directory = newDirectory()
    val files = writeBundle(directory)
    Seq(routeFor(directory), routeFor(directory.resolve("missing"))).foreach { route =>
      Seq(
        "info?tip=1", "info?", "tail?backend=dual", "l1-archive?encoding=raw", "certificate?version=1",
        "certificate?backend=dual&backend=dual", "certificate?encoding=raw&enc%6fding=raw", "tail?=raw", "tail?&",
        "certificate?backend=dual&&encoding=gzip", "certificate?backend=dual&", "certificate?Backend=dual",
        "certificate?backend=Dual", "certificate?backend=openvm", "certificate?encoding=", "tail?encoding=br",
        "tail?tip", "tail?tip=", "tail?tip=0", "tail?tip=-5", "tail?tip=+5", "tail?tip=05", "tail?tip=5.0",
        "tail?tip=2147483648"
      ).foreach { path =>
        withClue(path)(Get(s"/nipopow/v2/$path") ~> route ~> check(checkError(StatusCodes.BadRequest)))
      }
    }
    Get("/nipopow/v2/certificate?b%61ckend=%64ual") ~> routeFor(directory) ~> check(checkFile(files("dualCertGz")))
  }

  it should "answer 404 for a file or a height that it does not have" in {
    val directory = newDirectory()
    writeBundle(directory, editInfo = _.deepMerge(Json.obj("artifacts" -> Json.obj("tailRaw" -> Json.Null)))
      .deepDropNullValues)
    val route = routeFor(directory)
    Seq("tail?encoding=raw", s"tail?tip=${tip.height - 1}", s"certificate?tip=${tip.height + 1}").foreach { path =>
      Get(s"/nipopow/v2/$path") ~> route ~> check(checkError(StatusCodes.NotFound))
    }
  }

  it should "answer 503 without a valid bundle for its best chain" in {
    def edited(name: String, value: Json): Path => Unit =
      writeBundle(_, editInfo = _.deepMerge(Json.obj(name -> value)))
    def damaged(name: String, bytes: String): Path => Unit = { directory =>
      writeBundle(directory)
      Files.write(directory.resolve(name), bytes.getBytes(UTF_8))
    }
    def without(member: String): Path => Unit =
      writeBundle(_, editInfo = _.hcursor.downField(member).delete.top.get)
    val members = Seq("specVersion", "profile", "snapshotTipHeight", "snapshotTipId", "bootstrapHeight",
      "queryMatureHeight", "statementSha256", "ziskRootVk", "availableBackends", "artifacts")
    val file = Json.obj("bytes" -> 1.asJson, "sha256" -> ("0" * 64).asJson)
    // The node knows this header, but its best chain has another one at this height
    val fork = tip.copy(timestamp = tip.timestamp + 1)
    history.append(fork).get
    history.headerIdsAtHeight(tip.height) shouldBe Seq(tip.id, fork.id)
    val cases = Map[String, Path => Unit](
      "no directory"        -> (directory => Files.delete(directory)),
      "no file"             -> (_ => ()),
      "not JSON"            -> damaged("info.json", "{"),
      "height not a number" -> edited("snapshotTipHeight", "last".asJson),
      "unknown artifact"    -> edited("artifacts", Json.obj("../info.json" -> file)),
      "other hash"          -> edited("artifacts", Json.obj("tailGz" -> Json.obj("sha256" -> ("0" * 64).asJson))),
      "other size"          -> edited("artifacts", Json.obj("tailGz" -> Json.obj("bytes" -> 9.asJson))),
      "damaged file"        -> damaged("tail.u32le.gz", "tailGz 9"),
      "missing file"        -> { directory =>
        writeBundle(directory)
        Files.delete(directory.resolve("tail.u32le.gz"))
      },
      "header of a fork"    -> edited("snapshotTipId", fork.id.toString.asJson),
      "future header"       -> edited("snapshotTipHeight", (tip.height + 50).asJson)
    ) ++ members.map(name => s"no $name" -> without(name))
    cases.foreach { case (name, prepare) =>
      withClue(name) {
        val directory = newDirectory()
        prepare(directory)
        val route = routeFor(directory)
        Seq("info", "certificate", "tail").foreach { path =>
          Get(s"/nipopow/v2/$path") ~> route ~> check {
            checkError(StatusCodes.ServiceUnavailable)
            responseAs[Json].noSpaces should not include directory.getFileName.toString
          }
        }
      }
    }
  }

  it should "notice at the next request that files have changed" in {
    val directory = newDirectory()
    val route = routeFor(directory)
    Get("/nipopow/v2/tail") ~> route ~> check(checkError(StatusCodes.ServiceUnavailable))
    val first = writeBundle(directory, version = 1)("tailGz")
    Get("/nipopow/v2/tail") ~> route ~> check(checkFile(first))
    // Another tail for the same height
    val second = writeBundle(directory, version = 2)("tailGz")
    Get("/nipopow/v2/tail") ~> `If-None-Match`(EntityTag(sha256(first))) ~> route ~> check(checkFile(second))
    NipopowV2Bundle.FileNames.values.foreach { name =>
      Files.write(directory.resolve(name), "unfinished".getBytes(UTF_8))
      Get("/nipopow/v2/tail") ~> route ~> check(checkError(StatusCodes.ServiceUnavailable))
      writeBundle(directory, version = 2)
      Get("/nipopow/v2/tail") ~> route ~> check(checkFile(second))
    }
  }

  it should "follow a symbolic link to another directory" in {
    val directories = Seq(newDirectory(), newDirectory())
    val tails = directories.zipWithIndex.map { case (directory, i) => writeBundle(directory, version = i)("tailGz") }
    val link = newDirectory().resolve("current")
    // Windows allows links only with a special right
    assume(Try(Files.createSymbolicLink(link, directories.head)).isSuccess)
    val route = routeFor(link)
    Get("/nipopow/v2/tail") ~> route ~> check(checkFile(tails.head))
    val file = new NipopowV2BundleStore(link).current().get.files("tailGz")
    Files.delete(link)
    Files.createSymbolicLink(link, directories.last)
    Get("/nipopow/v2/tail") ~> route ~> check(checkFile(tails.last))
    // A request that found its file before the switch still sends the bytes of its ETag
    Files.readAllBytes(file.path) shouldBe tails.head
  }

  it should "accept the published files" in {
    val directory = sys.env.get("NPV2_REAL_BUNDLE_DIR")
    assume(directory.isDefined, "NPV2_REAL_BUNDLE_DIR is not set")
    val bundle = NipopowV2Bundle.read(Paths.get(directory.get)).get
    bundle.tipHeight shouldBe 1827840
    bundle.files.keySet shouldBe Set("ziskStirCertGz", "dualCertGz", "tailGz", "ziskL1Archive")
  }
}
