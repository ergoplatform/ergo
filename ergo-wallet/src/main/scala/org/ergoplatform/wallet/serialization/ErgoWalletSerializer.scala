package org.ergoplatform.wallet.serialization

import java.nio.ByteBuffer
import org.ergoplatform.sdk.wallet.secrets.{ExtendedSecretKey, ExtendedSecretKeySerializer}
import scorex.util.ByteArrayBuilder
import scorex.util.serialization._
import sigma.serialization.{ConstantStore, SigmaByteReader, SigmaByteWriter, SigmaSerializer}

import scala.util.Try

trait ErgoWalletSerializer[T] extends Serializer[T, T, Reader, Writer] {

  def toBytes(obj: T): Array[Byte] = {
    val writer = new VLQByteBufferWriter(new ByteArrayBuilder())
    serialize(obj, writer)
    writer.result().toBytes
  }

  def parseBytes(bytes: Array[Byte]): T = {
    val reader = new VLQByteBufferReader(ByteBuffer.wrap(bytes))
    parse(reader)
  }

  def parseBytesTry(bytes: Array[Byte]): Try[T] = Try(parseBytes(bytes))

}

object ErgoWalletSerializer {

  /** Creates a new serializer which delegates to the given [[SigmaSerializer]]. */
  def fromSigmaSerializer[T](ss: SigmaSerializer[T, T]): ErgoWalletSerializer[T] = new ErgoWalletSerializer[T] {
    override def serialize(obj: T, w: Writer): Unit = {
      obj match {
        case key: ExtendedSecretKey if ss eq ExtendedSecretKeySerializer =>
          require(!key.usePre1627KeyDerivation && key.keyBytes.length == 32 && key.chainCode.length == 32,
            "Unversioned extended key export requires modern derivation and full-width key material")
        case _ =>
      }
      val sw = new SigmaByteWriter(w, None, None, None)
      ss.serialize(obj, sw)
    }

    override def parse(r: Reader): T = {
      val sr = new SigmaByteReader(r, new ConstantStore(), resolvePlaceholdersToConstants = false)
      ss.parse(sr)
    }
  }
}
