package org.ergoplatform.wallet.serialization

import org.ergoplatform.sdk.wallet.secrets.{DerivationPathSerializer, ExtendedPublicKeySerializer, ExtendedSecretKeySerializer}
import org.ergoplatform.wallet.boxes.TrackedBoxSerializer
import org.scalacheck.Gen
import org.scalatest.Assertion
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

class SerializationSpec
  extends AnyPropSpec
    with Matchers
    with ScalaCheckPropertyChecks {
  import org.ergoplatform.wallet.utils.WalletGenerators._

  def checkSerializationRoundtrip[A](generator: Gen[A],
                                     serializer: ErgoWalletSerializer[A]): Assertion = {
    forAll(generator) { b: A =>
      val recovered = serializer.parseBytes(serializer.toBytes(b))
      val bytes = serializer.toBytes(b)
      bytes shouldEqual serializer.toBytes(recovered)
      b shouldEqual recovered
    }
  }

  property("DerivationPath serialization") {
    checkSerializationRoundtrip(derivationPathGen, ErgoWalletSerializer.fromSigmaSerializer(DerivationPathSerializer))
  }

  property("TrackedBox serialization") {
    checkSerializationRoundtrip(trackedBoxGen, TrackedBoxSerializer)
  }

  property("ExtendedSecretKey serialization") {
    checkSerializationRoundtrip(extendedSecretGen, ErgoWalletSerializer.fromSigmaSerializer(ExtendedSecretKeySerializer))
  }

  property("unversioned extended key export preserves modern derivation and rejects legacy or non-32-byte keys") {
    val codec = ErgoWalletSerializer.fromSigmaSerializer(ExtendedSecretKeySerializer)
    forAll(extendedSecretGen) { key =>
      val recovered = codec.parseBytes(codec.toBytes(key))
      recovered.usePre1627KeyDerivation shouldBe false
      recovered.keyBytes shouldBe key.keyBytes
      recovered.child(1).keyBytes shouldBe key.child(1).keyBytes
      val legacy = new org.ergoplatform.sdk.wallet.secrets.ExtendedSecretKey(key.keyBytes.clone(),
        key.chainCode.clone(), true, key.path)
      intercept[IllegalArgumentException] { codec.toBytes(legacy) }
      val shortKey = new org.ergoplatform.sdk.wallet.secrets.ExtendedSecretKey(
        key.keyBytes.take(31), key.chainCode.clone(), false, key.path)
      intercept[IllegalArgumentException] { codec.toBytes(shortKey) }
      val shortChain = new org.ergoplatform.sdk.wallet.secrets.ExtendedSecretKey(
        key.keyBytes.clone(), key.chainCode.take(31), false, key.path)
      intercept[IllegalArgumentException] { codec.toBytes(shortChain) }
    }
  }

  property("ExtendedPublicKey serialization") {
    checkSerializationRoundtrip(extendedPubKeyGen, ErgoWalletSerializer.fromSigmaSerializer(ExtendedPublicKeySerializer))
  }

}
