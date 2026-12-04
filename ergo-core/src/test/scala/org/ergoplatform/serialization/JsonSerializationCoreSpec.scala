package org.ergoplatform.serialization

import io.circe.syntax._
import io.circe.{ACursor, Json}
import org.ergoplatform.ErgoBox
import org.ergoplatform.ErgoBox.{AdditionalRegisters, NonMandatoryRegisterId}
import org.ergoplatform.http.api.ApiCodecs
import org.ergoplatform.http.api.ApiEncoderOption.HideDetails.implicitValue
import org.ergoplatform.http.api.ApiEncoderOption.{Detalization, ShowDetails}
import org.ergoplatform.modifiers.history.{ADProofs, BlockTransactions}
import org.ergoplatform.sdk.wallet.secrets.{DhtSecretKey, DlogSecretKey}
import org.ergoplatform.settings.Algos
import org.ergoplatform.utils.ErgoCorePropertyTest
import org.ergoplatform.wallet.Constants.ScanId
import org.ergoplatform.wallet.boxes.TrackedBox
import cats.syntax.either._
import sigma.ast.{ErgoTree, EvaluatedValue, SType}
import sigmastate.interpreter.SecretProven

import scala.util.Try

class JsonSerializationCoreSpec extends ErgoCorePropertyTest
  with ApiCodecs {
  import org.ergoplatform.wallet.utils.WalletGenerators._
  import org.ergoplatform.utils.generators.ErgoCoreGenerators._
  import org.ergoplatform.utils.generators.ErgoCoreTransactionGenerators._

  property("ErgoBox should be converted into json correctly") {
    forAll(ergoBoxGen) { box =>
      checkErgoBox(box.asJson.hcursor, box)
    }
  }

  property("TrackedBox should be serialized to json") {
    forAll(trackedBoxGen) { b =>
      checkTrackedBox(b.asJson.hcursor, b)
      import ShowDetails.implicitValue
      checkTrackedBox(b.asJson.hcursor, b)
    }
  }


  property("json-encoded dlog secret is always about 32 bytes") {
    forAll(dlogSecretWithPublicImageGen) { case (secret, _) =>
      val wrappedSecret = DlogSecretKey(secret)
      val json = wrappedSecret.asJson
      json.toString().length shouldBe 66 // 32-bytes hex-encoded data (64 ASCII chars) + quotes == 66 ASCII chars
    }
  }

  property("dlog secret roundtrip") {
    forAll(dlogSecretWithPublicImageGen) { case (secret, _) =>
      val wrappedSecret = DlogSecretKey(secret)
      val json = wrappedSecret.asJson
      val parsedSecret = json.as[DlogSecretKey].toOption.get
      parsedSecret shouldBe wrappedSecret
    }
  }

  property("dht secret roundtrip") {
    forAll(dhtSecretWithPublicImageGen) { case (secret, _) =>
      val wrappedSecret = DhtSecretKey(secret)
      val json = wrappedSecret.asJson
      val parsedSecret = json.as[DhtSecretKey].toOption.get
      parsedSecret shouldBe wrappedSecret
    }
  }

  property("secret proof decoder should reject invalid hex without throwing") {
    val pubkey = proveDlogGen.sample.get
    val pubkeyJson = Json.obj("op" -> pubkey.opCode.toByte.asJson, "h" -> pubkey.value.asJson)

    Seq("zz" -> "00", "00" -> "zz").foreach { case (challenge, proof) =>
      val json = Json.obj(
        "hint" -> "proofReal".asJson,
        "challenge" -> challenge.asJson,
        "pubkey" -> pubkeyJson,
        "proof" -> proof.asJson,
        "position" -> "0".asJson
      )

      val decoded = Try(json.as[SecretProven])
      decoded.isSuccess shouldBe true
      decoded.get.isLeft shouldBe true
      decoded.get.left.get.message.toLowerCase should include ("hex")
    }
  }

  property("BlockTransactions json decoder ignores forged size and computes actual serialized size") {
    val bt = invalidBlockTransactionsGen.sample.get
    val expectedSize = bt.bytes.length
    val baseJson = bt.asJson

    Seq(1, -1, 0, Int.MaxValue).foreach { forgedSize =>
      val tampered = baseJson.mapObject(_.add("size", forgedSize.asJson))
      val decoded = tampered.as[BlockTransactions].toOption.get
      decoded.sizeOpt shouldBe None
      decoded.size shouldBe expectedSize
    }

    val withoutSize = baseJson.mapObject(_.remove("size"))
    val decodedWithoutSize = withoutSize.as[BlockTransactions].toOption.get
    decodedWithoutSize.sizeOpt shouldBe None
    decodedWithoutSize.size shouldBe expectedSize
  }

  property("ADProofs json decoder ignores forged size and computes actual serialized size") {
    val proofs = randomADProofsGen.sample.get
    val expectedSize = proofs.bytes.length
    val baseJson = proofs.asJson

    Seq(1, -1, 0, Int.MaxValue).foreach { forgedSize =>
      val tampered = baseJson.mapObject(_.add("size", forgedSize.asJson))
      val decoded = tampered.as[ADProofs].toOption.get
      decoded.sizeOpt shouldBe None
      decoded.size shouldBe expectedSize
    }

    val withoutSize = baseJson.mapObject(_.remove("size"))
    val decodedWithoutSize = withoutSize.as[ADProofs].toOption.get
    decodedWithoutSize.sizeOpt shouldBe None
    decodedWithoutSize.size shouldBe expectedSize
  }

  private def checkTrackedBox(c: ACursor, b: TrackedBox)(implicit opts: Detalization) = {
    c.downField("spent").as[Boolean] shouldBe Right(b.spendingStatus.spent)
    c.downField("onchain").as[Boolean] shouldBe Right(b.chainStatus.onChain)
    c.downField("scans").as[Set[ScanId]] shouldBe Right(b.scans)
    c.downField("creationOutIndex").as[Short] shouldBe Right(b.creationOutIndex)
    c.downField("inclusionHeight").as[Option[Int]] shouldBe Right(b.inclusionHeightOpt)
    c.downField("spendingHeight").as[Option[Int]] shouldBe Right(b.spendingHeightOpt)
    checkErgoBox(c.downField("box"), b.box)
    if (!opts.showDetails) {
      c.downField("creationTransactionId").as[String] shouldBe Right(b.creationTxId)
      c.downField("spendingTransactionId").as[Option[String]] shouldBe Right(b.spendingTxIdOpt)
    }
  }

  private def checkErgoBox(c: ACursor, b: ErgoBox): Unit = {
    c.downField("boxId").as[String] shouldBe Right(Algos.encode(b.id))
    c.downField("value").as[Long] shouldBe Right(b.value)
    c.downField("ergoTree").as[ErgoTree] shouldBe Right(b.ergoTree)
    checkAssets(c.downField("assets"), b.additionalTokens.toArray.toSeq)
    checkRegisters(c.downField("additionalRegisters"), b.additionalRegisters)
    c.downField("creationHeight").as[Int] shouldBe Right(b.creationHeight)
  }

  private def checkAssets(c: ACursor, assets: Seq[(ErgoBox.TokenId, Long)]) = {
    def stringify(assets: Seq[(ErgoBox.TokenId, Long)]) = {
      assets map { case (tokenId, amount) => (Algos.encode(tokenId), amount) }
    }

    val Right(decodedAssets) = c.as[Seq[(ErgoBox.TokenId, Long)]]
    stringify(decodedAssets) should contain theSameElementsAs stringify(assets)
  }

  private def checkRegisters(c: ACursor, registers: AdditionalRegisters) = {
    val Right(decodedRegs) = c.as[Map[NonMandatoryRegisterId, EvaluatedValue[SType]]]
    decodedRegs should contain theSameElementsAs registers
  }

}
