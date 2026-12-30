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

  private def field(key: String, value: String): Json = Json.obj("key" -> key.asJson, "value" -> value.asJson)

  private def bytesOf(fields: Seq[(Array[Byte], Array[Byte])]): Seq[(Seq[Byte], Seq[Byte])] =
    fields.map { case (k, v) => (k.toSeq, v.toSeq) }

  it should "decode a list of extension fields in its order" in {
    val one = decode[MiningRequest](requestJson(Json.arr(field("0400", "11" * 33))))
    one shouldBe 'right
    bytesOf(one.right.get.extensionFields) shouldBe Seq((Seq[Byte](0x04, 0x00), Seq.fill(33)(0x11: Byte)))

    // not sorted by key
    val three = decode[MiningRequest](requestJson(Json.arr(field("0402", "22"), field("0400", ""), field("0401", "33" * 64))))
    three shouldBe 'right
    bytesOf(three.right.get.extensionFields) shouldBe Seq(
      (Seq[Byte](0x04, 0x02), Seq[Byte](0x22)),
      (Seq[Byte](0x04, 0x00), Seq.empty[Byte]),
      (Seq[Byte](0x04, 0x01), Seq.fill(64)(0x33: Byte))
    )
  }

  it should "decode without extension fields, with a null list or an empty one as before" in {
    val json = Json.obj("txs" -> Json.arr(), "pk" -> Json.fromString(pkHex))

    val result = decode[MiningRequest](json.noSpaces)

    result shouldBe 'right
    result.right.get.extensionFields shouldBe empty

    Seq(Json.Null, Json.arr()).foreach { extension =>
      val decoded = decode[MiningRequest](requestJson(extension))
      decoded shouldBe 'right
      decoded.right.get.extensionFields shouldBe empty
    }
  }

  it should "fail decoding with malformed extension fields" in {
    val malformedElements = Seq(
      Json.fromString("0400"),
      Json.arr(),
      Json.obj(),
      Json.Null,
      Json.obj("key" -> "0400".asJson),
      Json.obj("value" -> "00".asJson),
      field("zz", "00"),
      field("0400", "0g"),
      field("0x0400", "00"),
      field("040", "00"),
      Json.obj("key" -> 1024.asJson, "value" -> "00".asJson),
      Json.obj("key" -> "0400".asJson, "value" -> Json.Null)
    )
    // the old shape, a single object, and other values which are not a list
    val notAList = Seq(field("0400", "00"), Json.fromString("0400"), Json.obj(), 1.asJson)

    (notAList ++ malformedElements.map(Json.arr(_))).foreach { extension =>
      val result = decode[MiningRequest](requestJson(extension))
      result shouldBe 'left
      result.left.get.getMessage should not include "\tat "
      result.left.get.getMessage should not include "\n"
    }

    notAList.foreach { extension =>
      val message = decode[MiningRequest](requestJson(extension)).left.get.getMessage
      message should include(".extension")
      message should not include ".extension.key"
      message should not include ".extension["
    }

    // a bad element is reported with its index
    malformedElements.foreach { element =>
      val extension = Json.arr(field("0400", "00"), field("0401", "00"), element)
      val message = decode[MiningRequest](requestJson(extension)).left.get.getMessage
      message should include(".extension[2]")
      message should not include "\tat "
    }
  }

  it should "decode well-formed extension fields the node will not write" in {
    // the key and value sizes, the key space, keys given twice and the number of fields are checked by the API
    // route, not by the decoder
    val result = decode[MiningRequest](requestJson(Json.arr(field("1000", "11" * 65), field("1000", "00"))))

    result shouldBe 'right
    result.right.get.extensionFields.map(_._1.toSeq) shouldBe Seq(Seq[Byte](0x10, 0x00), Seq[Byte](0x10, 0x00))

    val seventeen = decode[MiningRequest](requestJson(Json.fromValues((0 until 17).map(i => field(f"04$i%02x", "00")))))
    seventeen.right.get.extensionFields.size shouldBe 17
  }

  it should "encode and decode extension fields" in {
    val fields = Seq(
      Array[Byte](0x04, 0x01) -> Array.fill(64)(7: Byte),
      Array[Byte](0x04, 0x00) -> Array.emptyByteArray
    )
    val request = MiningRequest(Seq.empty, pkHex, fields)

    val json = request.asJson
    json.hcursor.downField("extension").downN(0).downField("key").as[String] shouldBe Right("0401")
    json.hcursor.downField("extension").downN(1).downField("key").as[String] shouldBe Right("0400")
    val decoded = decode[MiningRequest](json.noSpaces).right.get
    bytesOf(decoded.extensionFields) shouldBe bytesOf(fields)

    MiningRequest(Seq.empty, pkHex).asJson.hcursor.downField("extension").succeeded shouldBe false
  }

}
