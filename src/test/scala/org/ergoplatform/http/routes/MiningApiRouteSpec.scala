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

  // records every GenerateCandidate and replies like MinerStub, with a proof of the requested field if any
  private def capturingMiner(): TestProbe = {
    val minerProbe = TestProbe()
    val header = defaultHeaderGen.sample.get
    minerProbe.setAutoPilot(new TestActor.AutoPilot {
      def run(sender: ActorRef, msg: Any): TestActor.AutoPilot = {
        val proofOpt = msg.asInstanceOf[GenerateCandidate].extensionField.map { f =>
          ProofOfUpcomingTransactions(header, Seq.empty, ExtensionCandidate(Seq(f)).proofFor(f._1))
        }
        val workMessage = externalWorkMessage.copy(proofsForMandatoryTransactions = proofOpt)
        sender ! StatusReply.success(Candidate(null, workMessage, Seq.empty))
        TestActor.KeepRunning
      }
    })
    minerProbe
  }

  it should "answer candidateWithTxsAndPk with 400 for an extension field the node will not write" in {
    val minerProbe = capturingMiner()
    val capturingRoute: Route = handled(MiningApiRoute(minerProbe.ref, localSetting).route)
    val keySize = "Extension field key must be 2 bytes"
    val keySpace = "Extension field key must start with 0x04"
    val refused = Seq(
      field("04", "ab" * 33) -> keySize,
      field("040000", "ab" * 33) -> keySize,
      field("", "ab" * 33) -> keySize,
      field("0400", "ab" * 65) -> "Extension field value must be at most 64 bytes"
    ) ++ Seq("00", "01", "02", "03", "05", "10").map(prefix => field(prefix + "00", "ab" * 33) -> keySpace)

    refused.foreach { case (extension, reason) =>
      Post(prefix + "/candidateWithTxsAndPk", withExtension(extension)) ~> capturingRoute ~> check {
        status shouldBe StatusCodes.BadRequest
        responseAs[Json].hcursor.downField("detail").as[String] shouldBe Right(reason)
      }
    }
    minerProbe.expectNoMessage(100.millis)
  }

  it should "answer candidateWithTxsAndPk with 400 for a malformed extension field" in {
    val minerProbe = capturingMiner()
    val capturingRoute: Route = handled(MiningApiRoute(minerProbe.ref, localSetting).route)
    val malformed = Seq(
      field("zz00", "ab" * 33),
      field("0400", "0g"),
      field("0x0400", "ab" * 33),
      Json.obj("key" -> "0400".asJson),
      Json.fromString("not an object")
    )

    malformed.foreach { extension =>
      Post(prefix + "/candidateWithTxsAndPk", withExtension(extension)) ~> capturingRoute ~> check {
        status shouldBe StatusCodes.BadRequest
        val detail = responseAs[Json].hcursor.downField("detail").as[String].right.get
        detail should startWith("The request content was malformed")
        detail should not include "\tat "
        detail.length should be < 400
      }
    }

    Seq(Json.fromString("not an object"), Json.arr()).foreach { extension =>
      Post(prefix + "/candidateWithTxsAndPk", withExtension(extension)) ~> capturingRoute ~> check {
        status shouldBe StatusCodes.BadRequest
        val detail = responseAs[Json].hcursor.downField("detail").as[String].right.get
        detail should include(".extension")
        detail should not include ".extension.key"
      }
    }
    minerProbe.expectNoMessage(100.millis)
  }

  it should "pass the extension field of candidateWithTxsAndPk to the candidate generator" in {
    val minerProbe = capturingMiner()
    val capturingRoute: Route = handled(MiningApiRoute(minerProbe.ref, localSetting).route)

    Post(prefix + "/candidateWithTxsAndPk", withExtension(field("0400", "ab" * 64))) ~> capturingRoute ~> check {
      status shouldBe StatusCodes.OK
      responseAs[Json].hcursor.downField("proof").downField("extensionProof").downField("leaf").as[String] shouldBe
        Right("02" + "0400" + "ab" * 64)
    }
    val (key, value) = minerProbe.expectMsgType[GenerateCandidate].extensionField.get
    key shouldBe Array[Byte](0x04, 0x00)
    value shouldBe Array.fill(64)(0xab.toByte)

    // without the field, or with a null one, the reply is unchanged
    Seq(MiningRequest(Seq.empty, validPkHex).asJson, withExtension(Json.Null)).foreach { request =>
      Post(prefix + "/candidateWithTxsAndPk", request) ~> capturingRoute ~> check {
        status shouldBe StatusCodes.OK
        responseAs[Json] shouldBe externalWorkMessage.asJson
      }
      minerProbe.expectMsgType[GenerateCandidate].extensionField shouldBe None
    }
  }

}
