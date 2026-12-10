package org.ergoplatform.wallet.mnemonic

import org.ergoplatform.sdk.SecretString

import java.text.Normalizer.Form.NFKD
import java.text.Normalizer.normalize
import javax.crypto.SecretKeyFactory
import javax.crypto.spec.PBEKeySpec
import scodec.bits.BitVector
import sigma.crypto.CryptoFacade

import scala.util.{Failure, Try}

/**
  * BIP39 mnemonic sentence (see: https://github.com/bitcoin/bips/blob/master/bip-0039.mediawiki)
  * @param languageId - language identifier to be used in sentence
  * @param strength - number of bits in the seed
  */
final class Mnemonic(languageId: String, strength: Int) {

  import Mnemonic._

  /**
    * Generates new mnemonic phrase from system randomness.
    */
  def generate: Try[SecretString] = {
    if (!AllowedStrengths.contains(strength))
      Failure(new Error(s"Strength should be one of $AllowedStrengths, but it is $strength."))
    else toMnemonic(scorex.utils.Random.randomBytes(strength / 8))
  }

  /**
    * Generates new mnemonic phrase from a given entropy.
    */
  def toMnemonic(entropy: Array[Byte]): Try[SecretString] = {
    if (!AllowedEntropyLengths.contains(entropy.length))
      Failure(new Error(s"Entropy length should be one of $AllowedEntropyLengths, but it is ${entropy.length}."))
    else {
      val checksum = BitVector(scorex.crypto.hash.Sha256.hash(entropy))
      val entropyWithChecksum = BitVector(entropy) ++ checksum.take(entropy.length / 4)

      WordList.load(languageId).map { wordList =>
        SecretString.create(entropyWithChecksum
          .grouped(BitsGroupSize)
          .map { wordIndex =>
            wordList.words(wordIndex.toInt(signed = false))
          }
          .mkString(wordList.delimiter))
      }
    }
  }

}

object Mnemonic {

  val MnemonicSentenceSizes: Seq[Int] = Seq(12, 15, 18, 21, 24)
  val AllowedStrengths: Seq[Int] = Seq(128, 160, 192, 224, 256)
  val AllowedEntropyLengths: Seq[Int] = AllowedStrengths.map(_ / 8)
  val BitsGroupSize = 11
  val Pbkdf2Algorithm = "PBKDF2WithHmacSHA512"
  val Pbkdf2Iterations = 2048 // number of iteration specified in BIP39 standard.
  val Pbkdf2KeyLength = 512

  /**
    * Converts mnemonic phrase to seed it was derived from.
    * After normalizing the inputs, erases `passOpt` if present.
    * The mnemonic is not erased.
    */
  def toSeed(mnemonic: SecretString, passOpt: Option[SecretString] = None): Array[Byte] = {
    val normalizedMnemonic = normalize(ArrayCharSequence(mnemonic.getData()), NFKD).toCharArray
    val saltChars = "mnemonic".toCharArray ++ passOpt.fold(Array.emptyCharArray)(_.getData())
    try {
      val salt = normalize(ArrayCharSequence(saltChars), NFKD).getBytes(CryptoFacade.Encoding)
      try {
        val spec = new PBEKeySpec(normalizedMnemonic, salt, Pbkdf2Iterations, Pbkdf2KeyLength)
        try SecretKeyFactory.getInstance(Pbkdf2Algorithm).generateSecret(spec).getEncoded
        finally spec.clearPassword()
      } finally java.util.Arrays.fill(salt, 0.toByte)
    } finally {
      java.util.Arrays.fill(normalizedMnemonic, 0.toChar)
      java.util.Arrays.fill(saltChars, 0.toChar)
      passOpt.foreach(_.erase())
    }
  }

}
