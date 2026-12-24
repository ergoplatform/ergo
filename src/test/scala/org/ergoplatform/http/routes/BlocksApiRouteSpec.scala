package org.ergoplatform.http.routes

import akka.http.scaladsl.model.{ContentTypes, HttpEntity, StatusCodes, UniversalEntity}
import akka.http.scaladsl.server.Route
import akka.http.scaladsl.testkit.ScalatestRouteTest
import akka.testkit.TestProbe
import de.heikoseeberger.akkahttpcirce.FailFastCirceSupport
import io.circe.Json
import io.circe.syntax._
import org.ergoplatform.http.api.BlocksApiRoute
import org.ergoplatform.modifiers.ErgoFullBlock
import org.ergoplatform.modifiers.history.BlockTransactions
import org.ergoplatform.modifiers.history.header.Header
import org.ergoplatform.network.ErgoNodeViewSynchronizerMessages.NewBlockMined
import org.ergoplatform.nodeView.LocallyGeneratedModifier
import org.ergoplatform.ErgoBoxCandidate
import org.ergoplatform.nodeView.state.BoxHolder
import org.ergoplatform.settings.{Algos, Devnet60LaunchParameters}
import org.ergoplatform.settings.Constants.TrueTree
import org.ergoplatform.utils.Stubs
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scorex.util.{ModifierId, bytesToId}
import scorex.util.encode.Base16
import sigma.VersionContext
import sigma.serialization.ErgoTreeSerializer.DefaultSerializer

class BlocksApiRouteSpec
  extends AnyFlatSpec
  with Matchers
  with ScalatestRouteTest
  with FailFastCirceSupport
  with Stubs {

  import org.ergoplatform.utils.ErgoNodeTestConstants._
  import org.ergoplatform.utils.generators.ValidBlocksGenerators._
  import org.ergoplatform.utils.generators.ErgoNodeTransactionGenerators._

  val prefix = "/blocks"

  val route: Route = BlocksApiRoute(nodeViewRef, digestReadersRef, settings).route

  val headerIdBytes: ModifierId = history.lastHeaders(1).headers.head.id
  val headerIdString: String    = Algos.encode(headerIdBytes)

  it should "get last blocks" in {
    Get(prefix) ~> route ~> check {
      status shouldBe StatusCodes.OK
      history
        .headerIdsAt(0, 50)
        .map(Algos.encode)
        .asJson shouldEqual responseAs[Json]
    }
  }

  it should "post block correctly" in {
    val (st, bh)             = createUtxoState(settings)
    val block: ErgoFullBlock = validFullBlock(parentOpt = None, st, bh)
    val blockJson: UniversalEntity =
      HttpEntity(block.asJson.toString).withContentType(ContentTypes.`application/json`)
    Post(prefix, blockJson) ~> route ~> check {
      status shouldBe StatusCodes.OK
    }
  }

  it should "decode v3 outputs in a posted v4 block" in {
    val fundingBox = new ErgoBoxCandidate(1000000000L, TrueTree, 0)
      .toBox(bytesToId(Array.fill(32)(0.toByte)), 0)
    val state = createUtxoState(BoxHolder(Seq(fundingBox)), Devnet60LaunchParameters)
    try {
      val ergoTree = VersionContext.withVersions(3, 3) {
        DefaultSerializer.deserializeErgoTree(
          Base16.decode("0b15ea02e4dc650cfe020300020008b20e020102020100").get)
      }
      val tx = validTransactionFromBoxes(IndexedSeq(fundingBox), outputsProposition = ergoTree)
      val block = validFullBlock(
        None, state, Seq(tx), blockVersion = Header.Interpreter60Version)
      val blockJson: UniversalEntity =
        HttpEntity(block.asJson.toString).withContentType(ContentTypes.`application/json`)
      val probe = TestProbe()

      Post(prefix, blockJson) ~> BlocksApiRoute(probe.ref, digestReadersRef, settings).route ~> check {
        status shouldBe StatusCodes.OK
      }

      val modifiers = probe.receiveN(1 + block.blockSections.size)
      val forwarded = modifiers.collectFirst {
        case LocallyGeneratedModifier(bt: BlockTransactions) => bt
      }.get
      forwarded.txs.head.outputCandidates.head.ergoTree.isRightParsed shouldBe true
    } finally {
      state.closeStorage()
    }
  }

  it should "announce a posted block before handing it to the node view holder" in {
    val (st, bh)             = createUtxoState(settings)
    val block: ErgoFullBlock = validFullBlock(parentOpt = None, st, bh)
    val blockJson: UniversalEntity =
      HttpEntity(block.asJson.toString).withContentType(ContentTypes.`application/json`)
    // one probe is both the view holder and the event subscriber, so its queue shows the order the route sent them in
    val probe = TestProbe()
    system.eventStream.subscribe(probe.ref, classOf[NewBlockMined])
    try {
      Post(prefix, blockJson) ~> BlocksApiRoute(probe.ref, digestReadersRef, settings).route ~> check {
        status shouldBe StatusCodes.OK
      }
      probe.expectMsgType[NewBlockMined].header.id shouldBe block.header.id
      probe.expectMsg(LocallyGeneratedModifier(block.header))
    } finally {
      system.eventStream.unsubscribe(probe.ref)
    }
  }

  it should "get last headers" in {
    Get(prefix + "/lastHeaders/1") ~> route ~> check {
      status shouldBe StatusCodes.OK
      history
        .lastHeaders(1)
        .headers
        .map(_.asJson)
        .asJson shouldEqual responseAs[Json]
    }
  }

  it should "get block at height" in {
    Get(prefix + "/at/0") ~> route ~> check {
      status shouldBe StatusCodes.OK
      history
        .headerIdsAtHeight(0)
        .map(Algos.encode)
        .asJson shouldEqual responseAs[Json]
    }
  }

  it should "get chain slice" in {
    Get(prefix + "/chainSlice?fromHeight=0") ~> route ~> check {
      status shouldBe StatusCodes.OK
      chain.map(_.header).asJson shouldEqual responseAs[Json]
    }
    Get(prefix + "/chainSlice?fromHeight=2&toHeight=4") ~> route ~> check {
      status shouldBe StatusCodes.OK
      chain.slice(2, 4).map(_.header).asJson shouldEqual responseAs[Json]
    }
  }

  it should "reject chain slice ranges above the maximum headers limit" in {
    Get(prefix + "/chainSlice?fromHeight=0&toHeight=16385") ~> route ~> check {
      status shouldBe StatusCodes.BadRequest
    }
  }

  it should "get block by header id" in {
    Get(prefix + "/" + headerIdString) ~> route ~> check {
      status shouldBe StatusCodes.OK
      val expected = history
        .typedModifierById[Header](headerIdBytes)
        .flatMap(history.getFullBlock)
        .map(_.asJson)
        .get

      responseAs[Json] shouldEqual expected
    }
  }

  it should "get blocks by header ids" in {
    val headerIdsBytes               = history.lastHeaders(10).headers
    val headerIdsString: Seq[String] = headerIdsBytes.map(h => Algos.encode(h.id))

    Post(prefix + "/headerIds", headerIdsString.asJson) ~> route ~> check {
      status shouldBe StatusCodes.OK

      val expected = headerIdsBytes
        .map(_.id)
        .flatMap(headerId =>
          history.typedModifierById[Header](headerId).flatMap(history.getFullBlock)
        )

      responseAs[Seq[ErgoFullBlock]] shouldEqual expected
    }
  }

  it should "get header by header id" in {
    Get(prefix + "/" + headerIdString + "/header") ~> route ~> check {
      status shouldBe StatusCodes.OK
      val expected = history
        .typedModifierById[Header](headerIdBytes)
        .flatMap(history.getFullBlock)
        .map(_.header.asJson)
        .get

      responseAs[Json] shouldEqual expected
    }
  }

  it should "get transactions by header id" in {
    Get(prefix + "/" + headerIdString + "/transactions") ~> route ~> check {
      status shouldBe StatusCodes.OK
      val header    = history.typedModifierById[Header](headerIdBytes).value
      val fullBlock = history.getFullBlock(header).value
      val expected  = fullBlock.blockTransactions.asJson
      responseAs[Json] shouldEqual expected
    }
  }

}
