package org.ergoplatform.wallet.crypto

import org.ergoplatform.wallet.crypto
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

class EncryptionSpec
  extends AnyPropSpec
    with Matchers {
  import org.ergoplatform.wallet.utils.WalletGenerators._

  property("AES encryption/decryption") {
    (0 to 100).foreach { _ =>
      (dataGen.sample, passwordGen.sample, encryptionSettingsGen.sample) match {
        case (Some(data), Some(pass), Some(settings)) =>
          val iv = scorex.utils.Random.randomBytes(16)
          val salt = scorex.utils.Random.randomBytes(32)
          val (encrypted, mac) = crypto.AES.encrypt(data, pass.toCharArray(), salt, iv)(settings)
          val decryptedTry = crypto.AES.decrypt(encrypted, pass.toCharArray(), salt, iv, mac)(settings)

          decryptedTry shouldBe 'success
          decryptedTry.get shouldEqual data
        case _ =>
      }
    }
  }

  property("AES encryption/decryption - failure on corrupted data decryption") {
    (0 to 100).foreach { _ =>
      (dataGen.sample, passwordGen.sample, encryptionSettingsGen.sample) match {
        case (Some(data), Some(pass), Some(settings)) =>
          val iv = scorex.utils.Random.randomBytes(16)
          val salt = scorex.utils.Random.randomBytes(32)
          val (encrypted, mac) = crypto.AES.encrypt(data, pass.toCharArray(), salt, iv)(settings)
          val modifiedBytes = encrypted.clone
          val idx = scala.util.Random.nextInt(encrypted.length)
          modifiedBytes.update(idx, ((modifiedBytes(idx) + 1) % Byte.MaxValue).toByte)
          val decryptedTry = crypto.AES.decrypt(modifiedBytes, pass.toCharArray(), salt, iv, mac)(settings)

          decryptedTry shouldBe 'failure
        case _ =>
      }
    }
  }

  property("AES key derivation preserves caller buffers across cleanup and fails cleanly on invalid PRF") {
    val settings = org.ergoplatform.sdk.wallet.settings.EncryptionSettings("HmacSHA256", 4096, 256)
    val pass = "wallet-pass".toCharArray
    val expectedPass = pass.clone()
    val salt = Array.fill[Byte](32)(2)
    val expectedSalt = salt.clone()
    val iv = Array.fill[Byte](12)(3)
    val data = Array.fill[Byte](32)(1)

    val (ciphertext, tag) = crypto.AES.encrypt(data, pass, salt, iv)(settings)
    pass shouldEqual expectedPass
    salt shouldEqual expectedSalt
    crypto.AES.decrypt(ciphertext, pass, salt, iv, tag)(settings).get shouldEqual data
    pass shouldEqual expectedPass
    salt shouldEqual expectedSalt

    val invalidSettings = settings.copy(prf = "UnknownPRF")
    intercept[java.security.NoSuchAlgorithmException] {
      crypto.AES.encrypt(data, pass, salt, iv)(invalidSettings)
    }
    pass shouldEqual expectedPass
    salt shouldEqual expectedSalt
  }
}
