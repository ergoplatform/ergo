package org.ergoplatform.nodeView.history.extra

import java.nio.charset.StandardCharsets.UTF_8

import org.ergoplatform.nodeView.history.extra.ExtraIndexer.fastIdToBytes
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec
import scorex.util.{ByteArrayBuilder, bytesToId}
import scorex.util.serialization.VLQByteBufferWriter

class IndexedTokenSerializerSpec extends AnyPropSpec with Matchers {

  property("IndexedTokenSerializer encodes and decodes name and description using explicit UTF-8") {
    val tokenId = bytesToId(Array.fill[Byte](32)(0x11.toByte))
    val boxId = bytesToId(Array.fill[Byte](32)(0x22.toByte))
    val name = "Erg\u00f6 \u20ac \u30c8\u30fc\u30af\u30f3"
    val description = "Descripci\u00f3n: \u03c0 \u2248 3.14, 100\u20ac"
    val token = IndexedToken(
      tokenId = tokenId,
      boxId = Some(boxId),
      amount = Some(42L),
      name = Some(name),
      description = Some(description),
      decimals = Some(2)
    )

    val expectedWriter = new VLQByteBufferWriter(new ByteArrayBuilder())
    expectedWriter.putBytes(fastIdToBytes(tokenId))
    expectedWriter.putOption(Some(boxId))((w, id) => w.putBytes(fastIdToBytes(id)))
    expectedWriter.putOption(Some(42L))((w, amt) => w.putULong(amt))
    expectedWriter.putOption(Some(name)) { (w, s) =>
      val utf8 = s.getBytes(UTF_8)
      w.putUShort(utf8.length)
      w.putBytes(utf8)
    }
    expectedWriter.putOption(Some(description)) { (w, s) =>
      val utf8 = s.getBytes(UTF_8)
      w.putUShort(utf8.length)
      w.putBytes(utf8)
    }
    expectedWriter.putOption(Some(2))((w, dec) => w.putInt(dec))
    SegmentSerializer.serialize(token, expectedWriter)
    val expectedBytes = expectedWriter.result().toBytes

    val serialized = IndexedTokenSerializer.toBytes(token)
    serialized shouldBe expectedBytes

    val parsed = IndexedTokenSerializer.parseBytes(expectedBytes)
    parsed.tokenId shouldBe tokenId
    parsed.boxId shouldBe Some(boxId)
    parsed.amount shouldBe Some(42L)
    parsed.name shouldBe Some(name)
    parsed.description shouldBe Some(description)
    parsed.decimals shouldBe Some(2)
  }

  property("IndexedTokenSerializer preserves absent name and description") {
    val tokenId = bytesToId(Array.fill[Byte](32)(0x33.toByte))
    val token = IndexedToken(tokenId = tokenId)

    val parsed = IndexedTokenSerializer.parseBytes(IndexedTokenSerializer.toBytes(token))
    parsed.tokenId shouldBe tokenId
    parsed.name shouldBe None
    parsed.description shouldBe None
  }
}
