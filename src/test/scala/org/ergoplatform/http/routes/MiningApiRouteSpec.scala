package org.ergoplatform.http.routes

import akka.actor.ActorRef
import akka.http.scaladsl.model.StatusCodes
import akka.http.scaladsl.server.{AuthorizationFailedRejection, Route}
import akka.http.scaladsl.server.Directives.handleRejections
import akka.http.scaladsl.testkit.ScalatestRouteTest
import akka.pattern.StatusReply
import akka.testkit.{TestActor, TestProbe}
import de.heikoseeberger.akkahttpcirce.FailFastCirceSupport
import io.circe.Json
import io.circe.syntax._
import org.ergoplatform.http.api.MiningApiRoute
import org.ergoplatform.http.api.requests.MiningRequest
import org.ergoplatform.mining.{AutolykosSolution, ProofOfUpcomingTransactions}
import org.ergoplatform.mining.CandidateGenerator.{Candidate, GenerateCandidate}
import org.ergoplatform.modifiers.history.extension.ExtensionCandidate
import org.ergoplatform.settings.ErgoSettings
import org.ergoplatform.utils.Stubs
import org.ergoplatform.utils.generators.ErgoCoreGenerators.{defaultHeaderGen, genECPoint}
import org.ergoplatform.{ErgoTreePredef, Pay2SAddress}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scorex.core.api.http.ApiRejectionHandler
import scorex.util.encode.Base16

import scala.concurrent.duration._
import scala.util.Try

class MiningApiRouteSpec
  extends AnyFlatSpec
    with Matchers
    with ScalatestRouteTest
    with Stubs
    with FailFastCirceSupport {

  import org.ergoplatform.utils.ErgoNodeTestConstants._

  val prefix = "/mining"

  val localSetting: ErgoSettings = settings.copy(nodeSettings = settings.nodeSettings.copy(useExternalMiner = true))
  val route: Route = MiningApiRoute(minerRef, localSetting).route

  val settingsWithAuth: ErgoSettings = localSetting.copy(
    scorexSettings = localSetting.scorexSettings.copy(
      restApi = localSetting.scorexSettings.restApi.copy(
        apiKeyHash = Some("e1c7ef7b3b742c5ae8f52c24d2c5f5c5dccd9c23a41fa6e76e5a6b62c8f72a10")
      )
    )
  )
  val routeWithAuth: Route = MiningApiRoute(minerRef, settingsWithAuth).route

  val solution = AutolykosSolution(genECPoint.sample.get, genECPoint.sample.get, Array.fill(32)(9: Byte), BigInt(0))

  // Valid compressed public key hex (33 bytes = 66 hex chars) - using a valid secp256k1 point
  val validPkHex = "020000000000000000000000000000000000000000000000000000000000000001"

  it should "return requested candidate" in {
    Get(prefix + "/candidate") ~> route ~> check {
      status shouldBe StatusCodes.OK
      Try(responseAs[Json]) shouldBe 'success
    }
  }

  it should "process external solution" in {
    Post(prefix + "/solution", solution.asJson) ~> route ~> check {
      status shouldBe StatusCodes.OK
    }
  }

  it should "display miner pk" in {
    Get(prefix + "/rewardAddress") ~> route ~> check {
      status shouldBe StatusCodes.OK
      val script = ErgoTreePredef.rewardOutputScript(settings.chainSettings.monetary.minerRewardDelay, pk)
      val addressStr = Pay2SAddress(script)(settings.addressEncoder).toString()
      responseAs[Json].hcursor.downField("rewardAddress").as[String] shouldEqual Right(addressStr)
    }
  }

  it should "return candidate with valid custom miner public key" in {
    val request = MiningRequest(Seq.empty, validPkHex)

    Post(prefix + "/candidateWithTxsAndPk", request.asJson) ~> route ~> check {
      status shouldBe StatusCodes.OK
      Try(responseAs[Json]) shouldBe 'success
    }
  }

  it should "return candidate without api_key when auth is enabled" in {
    Get(prefix + "/candidate") ~> routeWithAuth ~> check {
      status shouldBe StatusCodes.OK
    }
  }

  it should "return reward address without api_key when auth is enabled" in {
    Get(prefix + "/rewardAddress") ~> routeWithAuth ~> check {
      status shouldBe StatusCodes.OK
    }
  }

  it should "return reward public key without api_key when auth is enabled" in {
    Get(prefix + "/rewardPublicKey") ~> routeWithAuth ~> check {
      status shouldBe StatusCodes.OK
    }
  }

  it should "accept solution without api_key when auth is enabled" in {
    Post(prefix + "/solution", solution.asJson) ~> routeWithAuth ~> check {
      status shouldBe StatusCodes.OK
    }
  }

  it should "reject candidateWithTxs without api_key when auth is enabled" in {
    Post(prefix + "/candidateWithTxs", Json.arr()) ~> routeWithAuth ~> check {
      rejection shouldBe AuthorizationFailedRejection
    }
  }

  it should "encode and decode MiningRequest correctly" in {
    val request = MiningRequest(Seq.empty, validPkHex)

    val json = request.asJson
    val decodedTxs = json.hcursor.downField("txs").as[Seq[Json]]
    val decodedPk = json.hcursor.downField("pk").as[String]

    decodedTxs shouldBe 'right
    decodedPk shouldBe Right(validPkHex)
  }

  // the node's own rejection handling, as in ErgoHttpService
  private def handled(r: Route): Route = handleRejections(ApiRejectionHandler.rejectionHandler)(r)

  private def withExtension(extension: Json): Json =
    Json.obj("txs" -> Json.arr(), "pk" -> validPkHex.asJson, "extension" -> extension)

  private def field(key: String, value: String): Json = Json.obj("key" -> key.asJson, "value" -> value.asJson)

  private def good(i: Int): Json = field(f"04$i%02x", "ab" * 33)

  private def bytesOf(fields: Seq[(Array[Byte], Array[Byte])]): Seq[(Seq[Byte], Seq[Byte])] =
    fields.map { case (k, v) => (k.toSeq, v.toSeq) }

  // records every GenerateCandidate and replies like MinerStub, with a proof of each requested field if any
  private def capturingMiner(): TestProbe = {
    val minerProbe = TestProbe()
    val header = defaultHeaderGen.sample.get
    minerProbe.setAutoPilot(new TestActor.AutoPilot {
      def run(sender: ActorRef, msg: Any): TestActor.AutoPilot = {
        val fields = msg.asInstanceOf[GenerateCandidate].extensionFields
        val extension = ExtensionCandidate(fields)
        val proofOpt = if (fields.isEmpty) {
          None
        } else {
          Some(ProofOfUpcomingTransactions(header, Seq.empty, fields.flatMap(f => extension.proofFor(f._1).toSeq)))
        }
        val workMessage = externalWorkMessage.copy(proofsForMandatoryTransactions = proofOpt)
        sender ! StatusReply.success(Candidate(null, workMessage, Seq.empty))
        TestActor.KeepRunning
      }
    })
    minerProbe
  }

  private def checkRefused(extension: Json, reason: String, route: Route): Unit =
    Post(prefix + "/candidateWithTxsAndPk", withExtension(extension)) ~> route ~> check {
      status shouldBe StatusCodes.BadRequest
      responseAs[Json].hcursor.downField("detail").as[String] shouldBe Right(reason)
    }

  it should "answer candidateWithTxsAndPk with 400 for an extension field the node will not write" in {
    val minerProbe = capturingMiner()
    val capturingRoute: Route = handled(MiningApiRoute(minerProbe.ref, localSetting).route)
    val keySize = "key must be 2 bytes"
    val keySpace = "key must start with 0x04"
    val refused = Seq(
      field("04", "ab" * 33) -> keySize,
      field("040000", "ab" * 33) -> keySize,
      field("", "ab" * 33) -> keySize,
      field("0400", "ab" * 65) -> "value must be at most 64 bytes"
    ) ++ Seq("00", "01", "02", "03", "05", "10").map(prefix => field(prefix + "00", "ab" * 33) -> keySpace)

    refused.foreach { case (extension, reason) =>
      // alone, and after good fields: the reason names the index of the field
      checkRefused(Json.arr(extension), s"Extension field at index 0: $reason", capturingRoute)
      checkRefused(Json.arr(good(1), good(2), extension), s"Extension field at index 2: $reason", capturingRoute)
      // the first unusable field is named
      checkRefused(Json.arr(good(1), extension, good(2), field("0400", "ab" * 65)),
        s"Extension field at index 1: $reason", capturingRoute)
    }
    minerProbe.expectNoMessage(100.millis)
  }

  it should "answer candidateWithTxsAndPk with 400 for a key given twice" in {
    val minerProbe = capturingMiner()
    val capturingRoute: Route = handled(MiningApiRoute(minerProbe.ref, localSetting).route)

    checkRefused(Json.arr(good(0), good(0)), "Extension field at index 1: key 0400 is given twice", capturingRoute)
    // another value under the same key
    checkRefused(Json.arr(good(0), good(1), field("0400", "")), "Extension field at index 2: key 0400 is given twice",
      capturingRoute)
    checkRefused(Json.arr(good(3), good(1), good(2), good(1)), "Extension field at index 3: key 0401 is given twice",
      capturingRoute)
    minerProbe.expectNoMessage(100.millis)
  }

  it should "answer candidateWithTxsAndPk with 400 for more than 16 extension fields" in {
    val minerProbe = capturingMiner()
    val capturingRoute: Route = handled(MiningApiRoute(minerProbe.ref, localSetting).route)

    checkRefused(Json.fromValues((0 until 17).map(good)), "At most 16 extension fields can be written, got 17",
      capturingRoute)
    minerProbe.expectNoMessage(100.millis)

    Post(prefix + "/candidateWithTxsAndPk", withExtension(Json.fromValues((0 until 16).map(good)))) ~>
      capturingRoute ~> check {
      status shouldBe StatusCodes.OK
    }
    minerProbe.expectMsgType[GenerateCandidate].extensionFields.map(_._1.toSeq) shouldBe
      (0 until 16).map(i => Seq[Byte](0x04, i.toByte))
  }

  it should "answer candidateWithTxsAndPk with 400 for malformed extension fields" in {
    val minerProbe = capturingMiner()
    val capturingRoute: Route = handled(MiningApiRoute(minerProbe.ref, localSetting).route)
    val badElements = Seq(
      field("zz00", "ab" * 33),
      field("0400", "0g"),
      field("0x0400", "ab" * 33),
      Json.obj("key" -> "0400".asJson),
      Json.fromString("not an object")
    )
    // the old shape, a single object, is not a list
    val notAList = Seq(field("0400", "ab" * 33), Json.fromString("not a list"), Json.obj())

    (notAList ++ badElements.map(Json.arr(_)) ++ badElements.map(Json.arr(good(0), _))).foreach { extension =>
      Post(prefix + "/candidateWithTxsAndPk", withExtension(extension)) ~> capturingRoute ~> check {
        status shouldBe StatusCodes.BadRequest
        val detail = responseAs[Json].hcursor.downField("detail").as[String].right.get
        detail should startWith("The request content was malformed")
        detail should not include "\tat "
        detail.length should be < 400
      }
    }

    notAList.foreach { extension =>
      Post(prefix + "/candidateWithTxsAndPk", withExtension(extension)) ~> capturingRoute ~> check {
        status shouldBe StatusCodes.BadRequest
        val detail = responseAs[Json].hcursor.downField("detail").as[String].right.get
        detail should include(".extension")
        detail should not include ".extension.key"
        detail should not include ".extension["
      }
    }

    badElements.foreach { element =>
      Post(prefix + "/candidateWithTxsAndPk", withExtension(Json.arr(good(0), element))) ~> capturingRoute ~> check {
        status shouldBe StatusCodes.BadRequest
        responseAs[Json].hcursor.downField("detail").as[String].right.get should include(".extension[1]")
      }
    }
    minerProbe.expectNoMessage(100.millis)
  }

  it should "pass the extension fields of candidateWithTxsAndPk to the candidate generator in their order" in {
    val minerProbe = capturingMiner()
    val capturingRoute: Route = handled(MiningApiRoute(minerProbe.ref, localSetting).route)
    val fields = Seq("0403" -> "ab" * 64, "0400" -> "", "0401" -> "cd")

    Post(prefix + "/candidateWithTxsAndPk", withExtension(Json.fromValues(fields.map { case (k, v) => field(k, v) }))) ~>
      capturingRoute ~> check {
      status shouldBe StatusCodes.OK
      val proofs = responseAs[Json].hcursor.downField("proof")
      proofs.downField("extensionProof").succeeded shouldBe false
      proofs.downField("extensionProofs").as[Seq[Json]].right.get
        .map(_.hcursor.downField("leaf").as[String].right.get) shouldBe fields.map { case (k, v) => "02" + k + v }
    }
    bytesOf(minerProbe.expectMsgType[GenerateCandidate].extensionFields) shouldBe fields.map { case (k, v) =>
      (Base16.decode(k).get.toSeq, Base16.decode(v).get.toSeq)
    }

    // without fields, with a null list or an empty one, the reply is unchanged
    Seq(MiningRequest(Seq.empty, validPkHex).asJson, withExtension(Json.Null), withExtension(Json.arr())).foreach {
      request =>
        Post(prefix + "/candidateWithTxsAndPk", request) ~> capturingRoute ~> check {
          status shouldBe StatusCodes.OK
          responseAs[Json] shouldBe externalWorkMessage.asJson
        }
        minerProbe.expectMsgType[GenerateCandidate].extensionFields shouldBe empty
    }
  }

}
