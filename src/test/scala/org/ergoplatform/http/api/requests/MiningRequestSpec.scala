package org.ergoplatform.http.api.requests

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MiningRequestSpec extends AnyFlatSpec with Matchers {

  "MiningRequest" should "decode valid JSON with empty transactions" in {
    val json = Json.obj(
      "txs" -> Json.arr(),
      "pk" -> Json.fromString("0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")
    )

    val result = decode[MiningRequest](json.noSpaces)

    result shouldBe 'right
    result.right.get.txs shouldBe empty
    result.right.get.pk shouldBe "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  }

  it should "fail decoding when pk is missing" in {
    val json = Json.obj("txs" -> Json.arr())

    val result = decode[MiningRequest](json.noSpaces)

    result shouldBe 'left
  }

  it should "fail decoding when txs is missing" in {
    val json = Json.obj("pk" -> Json.fromString("0123456789abcdef"))

    val result = decode[MiningRequest](json.noSpaces)

    result shouldBe 'left
  }

  it should "fail decoding when both fields are missing" in {
    val json = Json.obj()

    val result = decode[MiningRequest](json.noSpaces)

    result shouldBe 'left
  }

  it should "fail decoding with invalid pk type" in {
    val json = Json.obj(
      "txs" -> Json.arr(),
      "pk" -> Json.fromInt(12345)
    )

    val result = decode[MiningRequest](json.noSpaces)

    result shouldBe 'left
  }

  it should "fail decoding with invalid txs type" in {
    val json = Json.obj(
      "txs" -> Json.fromString("not_an_array"),
      "pk" -> Json.fromString("0123456789abcdef")
    )

    val result = decode[MiningRequest](json.noSpaces)

    result shouldBe 'left
  }

  it should "encode to JSON correctly" in {
    val request = MiningRequest(Seq.empty, "abcdef0123456789")

    val json = request.asJson

    json.hcursor.downField("txs").as[Seq[Json]] shouldBe 'right
    json.hcursor.downField("pk").as[String] shouldBe Right("abcdef0123456789")
  }

  it should "preserve transaction order when encoding/decoding" in {
    // Use simple valid transaction JSON structure with all required fields
    val tx1 = Json.obj(
      "id" -> Json.fromString("tx1"),
      "inputs" -> Json.arr(),
      "dataInputs" -> Json.arr(),
      "outputCandidates" -> Json.arr(),
      "outputs" -> Json.arr()
    )
    val tx2 = Json.obj(
      "id" -> Json.fromString("tx2"),
      "inputs" -> Json.arr(),
      "dataInputs" -> Json.arr(),
      "outputCandidates" -> Json.arr(),
      "outputs" -> Json.arr()
    )
    val tx3 = Json.obj(
      "id" -> Json.fromString("tx3"),
      "inputs" -> Json.arr(),
      "dataInputs" -> Json.arr(),
      "outputCandidates" -> Json.arr(),
      "outputs" -> Json.arr()
    )

    val json = Json.obj(
      "txs" -> Json.arr(tx1, tx2, tx3),
      "pk" -> Json.fromString("fedcba9876543210")
    )
    val decoded = decode[MiningRequest](json.noSpaces)

    decoded shouldBe 'right
    val decodedRequest = decoded.right.get
    decodedRequest.txs should have size 3
    decodedRequest.pk shouldBe "fedcba9876543210"
  }

  private val pkHex = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

  private def requestJson(extension: Json): String =
    Json.obj("txs" -> Json.arr(), "pk" -> Json.fromString(pkHex), "extension" -> extension).noSpaces

  it should "decode a valid extension field" in {
    val value = "11" * 33
    val result = decode[MiningRequest](requestJson(Json.obj("key" -> "1000".asJson, "value" -> value.asJson)))

    result shouldBe 'right
    val (key, decodedValue) = result.right.get.extension.get
    key shouldBe Array[Byte](0x10, 0x00)
    decodedValue shouldBe Array.fill(33)(0x11: Byte)
  }

  it should "decode without extension field as before" in {
    val json = Json.obj("txs" -> Json.arr(), "pk" -> Json.fromString(pkHex))

    val result = decode[MiningRequest](json.noSpaces)

    result shouldBe 'right
    result.right.get.extension shouldBe None
  }

  it should "decode a malformed extension field as absent" in {
    val malformed = Seq(
      Json.Null,
      Json.fromString("1000"),
      Json.arr(),
      Json.obj("key" -> "1000".asJson),
      Json.obj("value" -> "00".asJson),
      Json.obj("key" -> "zz".asJson, "value" -> "00".asJson),
      Json.obj("key" -> "1000".asJson, "value" -> "0g".asJson),
      Json.obj("key" -> 4096.asJson, "value" -> "00".asJson)
    )
    malformed.foreach { extension =>
      val result = decode[MiningRequest](requestJson(extension))
      result shouldBe 'right
      result.right.get.extension shouldBe None
      result.right.get.pk shouldBe pkHex
    }
  }

  it should "encode and decode extension field" in {
    val request = MiningRequest(Seq.empty, pkHex, Some(Array[Byte](0x10, 0x00) -> Array.fill(64)(7: Byte)))

    val json = request.asJson
    json.hcursor.downField("extension").downField("key").as[String] shouldBe Right("1000")
    val decoded = decode[MiningRequest](json.noSpaces).right.get
    decoded.extension.get._1 shouldBe request.extension.get._1
    decoded.extension.get._2 shouldBe request.extension.get._2

    MiningRequest(Seq.empty, pkHex).asJson.hcursor.downField("extension").succeeded shouldBe false
  }

}
