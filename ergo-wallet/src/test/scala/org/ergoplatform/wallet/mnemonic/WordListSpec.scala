package org.ergoplatform.wallet.mnemonic

import java.text.Normalizer
import org.ergoplatform.sdk.SecretString
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

import scala.io.Source

class WordListSpec extends AnyPropSpec with Matchers {

  property("All bundled BIP39 word lists load 2048 distinct clean NFKD words without BOM or whitespace") {
    WordList.AvailableLanguages.foreach { lang =>
      val wordList = WordList.load(lang).get
      withClue(s"language=$lang: ") {
        wordList.words.size shouldBe 2048
        wordList.words.distinct.size shouldBe 2048
        wordList.words.head.startsWith("\uFEFF") shouldBe false
        wordList.words.foreach { word =>
          word should not be empty
          word shouldBe word.trim
          word.contains('\uFEFF') shouldBe false
          word shouldBe Normalizer.normalize(word, Normalizer.Form.NFKD)
        }
      }
    }
  }

  property("WordList.loadFile defensively strips a leading UTF-8 BOM from the first line") {
    val bomBytes = "\uFEFFabaisser\nabandon\nabdiquer\n".getBytes("UTF-8")
    val loaded = WordList.loadFile(() =>
      Source.fromInputStream(new java.io.ByteArrayInputStream(bomBytes))(scala.io.Codec.UTF8)
    ).get
    loaded shouldBe List("abaisser", "abandon", "abdiquer")
  }

  property("French word #0 is 'abaisser' without UTF-8 BOM and legacy BOM recovery seed remains distinct") {
    val french = WordList.load("french").get
    french.words.head shouldBe "abaisser"

    val mnemonic = new Mnemonic("french", 128)
    val zeroEntropy = Array.fill[Byte](16)(0)
    val phrase = mnemonic.toMnemonic(zeroEntropy).get

    // Independent BIP39 zero-entropy 12-word French phrase: 11x word #0 ('abaisser') + word #2 ('abeille')
    val expectedCleanPhrase = (Seq.fill(11)("abaisser") :+ "abeille").mkString(" ")
    phrase.toStringUnsecure shouldBe expectedCleanPhrase
    Mnemonic.toSeed(phrase) shouldEqual Mnemonic.toSeed(SecretString.create(expectedCleanPhrase))

    // Legacy wallets generated before the BOM fix had U+FEFF prefixed to every occurrence of 'abaisser';
    // Mnemonic.toSeed preserves exact input text so affected users can still recover by passing the legacy string.
    val legacyBomPhrase = (Seq.fill(11)("\uFEFFabaisser") :+ "abeille").mkString(" ")
    Mnemonic.toSeed(SecretString.create(legacyBomPhrase)) should not equal Mnemonic.toSeed(phrase)
  }

}
