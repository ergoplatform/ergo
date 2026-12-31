package org.ergoplatform.wallet.boxes

import org.ergoplatform.wallet.Constants.PaymentsScanId
import org.ergoplatform.ErgoBox.TokenId
import org.ergoplatform.ErgoLikeTransaction
import org.ergoplatform.wallet.boxes.BoxSelector.BoxSelectionResult
import sigmastate.helpers.TestingHelpers._
import org.scalatest.EitherValues
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec
import scorex.crypto.hash.Blake2b256
import scorex.util.ModifierId
import sigma.Extensions._
import sigmastate.eval.Extensions._
import sigmastate.utils.Extensions._
import sigma.ast.{ErgoTree, TrueLeaf}
import sigma.ast.syntax.SigmaPropValue

class ReplaceCompactCollectBoxSelectorSpec extends AnyPropSpec with Matchers with EitherValues {

  private val noFilter: TrackedBox => Boolean = _ => true
  val parentTx = ErgoLikeTransaction(IndexedSeq(), IndexedSeq())


  def box(value:Long) = testBox(value, ErgoTree.fromProposition(TrueLeaf.toSigmaProp), 0)
  def trackedBox(value:Long) = TrackedBox(parentTx, 0, None, box(value), Set(PaymentsScanId))

  property("compress() done properly") {
    val selector = new ReplaceCompactCollectBoxSelector(3, 2, None)

    val inputValues = Seq(100L, 1L, 2L, 200L, 1000L)
    val targetBalance = 1300

    val boxSelectionResult = new BoxSelectionResult(
      inputValues.map(trackedBox), Seq(), None
    )
    val res = selector.compress(boxSelectionResult, targetBalance, Map()).right.value
    res.inputBoxes.length shouldBe 3
    res.inputBoxes.map(_.value) shouldBe Seq(100L, 200L, 1000L)

    //now we test that compress works under select
    val sr = selector.select(inputValues.map(trackedBox).toIterator, noFilter, targetBalance, Map()).right.value
    sr.inputBoxes shouldBe res.inputBoxes
    sr.changeBoxes shouldBe res.changeBoxes
    sr.payToReemissionBox shouldBe res.payToReemissionBox
  }

  property("replace() - no candidates") {
    val selector = new ReplaceCompactCollectBoxSelector(3, 2, None)
    val inputValues = Seq(100L, 1L, 2L, 200L, 1000L)
    val targetBalance = 1303
    val boxSelectionResult = new BoxSelectionResult(inputValues.map(trackedBox), Seq(), None)
    val res = selector.replace(boxSelectionResult, Seq(), targetBalance, Map()).right.value
    res.inputBoxes.map(_.value) shouldBe inputValues
  }

  property("replace() done - partial replacement") {
    val selector = new ReplaceCompactCollectBoxSelector(3, 2, None)
    val inputValues = Seq(100L, 1L, 2L, 200L, 1000L)
    val targetBalance = 1303
    val boxSelectionResult = new BoxSelectionResult(inputValues.map(trackedBox), Seq(), None)
    val res = selector.replace(boxSelectionResult, Seq(trackedBox(300), trackedBox(200)), targetBalance, Map()).right.value
    res.inputBoxes.length shouldBe 3
    res.inputBoxes.map(_.value) shouldBe Seq(200L, 1000L, 300L)
  }

  property("replace() done - full replacement") {
    val selector = new ReplaceCompactCollectBoxSelector(3, 2, None)
    val inputValues = Seq(100L, 1L, 2L, 200L, 1000L)
    val targetBalance = 1303
    val boxSelectionResult = new BoxSelectionResult(inputValues.map(trackedBox), Seq(), None)
    val res = selector.replace(boxSelectionResult, Seq(trackedBox(2000)), targetBalance, Map()).right.value
    res.inputBoxes.length shouldBe 1
    res.inputBoxes.map(_.value) shouldBe Seq(2000L)
  }

  property("compact() and replace() under select()"){
    val selector = new ReplaceCompactCollectBoxSelector(3, 3, None)
    val inputValues = (1 to 10).map(v => trackedBox(v))

    {
      val targetBalance = 6
      val res = selector.select(inputValues.toIterator, noFilter, targetBalance, Map()).right.value
      res.inputBoxes.map(_.value) shouldBe Seq(1, 2, 3)
    }

    {
      val targetBalance = 17
      val res = selector.select(inputValues.toIterator, noFilter, targetBalance, Map()).right.value
      res.inputBoxes.map(_.value) shouldBe Seq(10, 9, 8)
    }

    {
      val targetBalance = 25
      val res = selector.select(inputValues.toIterator, noFilter, targetBalance, Map()).right.value
      res.inputBoxes.map(_.value) shouldBe Seq(10, 9, 8)
    }

    {
      val targetBalance = 27
      val res = selector.select(inputValues.toIterator, noFilter, targetBalance, Map()).right.value
      res.inputBoxes.map(_.value) shouldBe Seq(10, 9, 8)
    }
  }

  property("dust collection under select()") {
    val optimalInputs = 5
    val selector = new ReplaceCompactCollectBoxSelector(20, optimalInputs, None)
    val inputValues = (1 to 10).map(v => trackedBox(v))

    {
      val targetBalance = 6
      val res = selector.select(inputValues.toIterator, noFilter, targetBalance, Map()).right.value
      res.inputBoxes.length shouldBe optimalInputs
    }

    {
      val targetBalance = 1
      val res = selector.select(inputValues.toIterator, noFilter, targetBalance, Map()).right.value
      res.inputBoxes.length shouldBe res.inputBoxes.distinct.length
      res.inputBoxes.length shouldBe optimalInputs
    }
  }

  // boxes with tokens t(from), t(from + 1), ... and given amount of each
  private def tokenBox(value: Long, from: Int, count: Int, amount: Long, extra: (TokenId, Long)*) =
    TrackedBox(parentTx, 0, None, testBox(value, ErgoTree.fromProposition(TrueLeaf.toSigmaProp), 0,
      (from until from + count).map(i => token(i) -> amount) ++ extra), Set(PaymentsScanId))
  private def token(i: Int): TokenId = Blake2b256(s"t$i").toTokenId

  private def select(selector: BoxSelector, boxes: Seq[TrackedBox], target: Long, assets: Map[ModifierId, Long] = Map.empty) = {
    val res = selector.select(boxes.iterator, noFilter, target, assets)
    res.right.foreach { r =>
      r.inputBoxes.map(_.value).sum shouldBe target + r.changeBoxes.map(_.value).sum
      val spent = r.inputBoxes.flatMap(_.tokens.toSeq) // token ids are unique in these tests, except requested ones
      r.changeBoxes.flatMap(_.tokens.toSeq).toSet shouldBe spent.filterNot { case (id, _) => assets.contains(id) }.toSet
    }
    res
  }

  property("change is split by size") {
    val selector = new ReplaceCompactCollectBoxSelector(100, 3, None).withChangeBySize
    val own = trackedBox(1000000000L)

    // too many big amounts for one box
    val r1 = select(selector, Seq(own, tokenBox(1000000L, 0, 50, Long.MaxValue), tokenBox(1000000L, 50, 50, Long.MaxValue)), 990000000L).right.value
    r1.changeBoxes.length shouldBe 2
    r1.changeBoxes.forall(DefaultBoxSelector.isValidChange) shouldBe true

    // equal shares of ERG are not enough for the bigger box
    val r2 = select(selector, Seq(own, tokenBox(700000L, 0, 51, 1L), tokenBox(700000L, 51, 51, 1L)), 1000000000L - 100000L).right.value
    r2.changeBoxes.map(_.tokens.size) shouldBe Seq(100, 2)
    r2.changeBoxes.forall(DefaultBoxSelector.isValidChange) shouldBe true

    // less than MinBoxValue is enough for one token
    val r3 = select(selector, Seq(tokenBox(1000100000L, 0, 1, 1L)), 1000000000L).right.value
    r3.changeBoxes.map(_.value) shouldBe Seq(100000L)

    // one more box is used if ERG left is not enough for a box
    val r4 = select(selector, Seq(own, trackedBox(500000000L)), 999999999L).right.value
    r4.changeBoxes.map(_.value) shouldBe Seq(500000001L)
  }

  property("collecting dust does not break a payment which is fine without it, if change is split by size") {
    val selector = new ReplaceCompactCollectBoxSelector(100, 3, None).withChangeBySize
    val own = trackedBox(1000000000L)
    val dust = Seq(tokenBox(600000L, 0, 49, 1L), tokenBox(600000L, 50, 52, 1L))
    select(selector, own +: dust, 1000000000L).right.value.inputBoxes shouldBe Seq(own)
    select(selector, own +: dust, 990000000L).right.value.inputBoxes shouldBe (own +: dust)
  }

  property("nothing to throw away in compaction") {
    val asset = token(1000)
    val inputs = (1 to 3).map(i => tokenBox(1000000000L + i, 0, 0, 1L, asset -> 1L))
    val selector = new ReplaceCompactCollectBoxSelector(2, 2, None)
    Seq(selector, selector.withChangeBySize).foreach { s =>
      s.select(inputs.iterator, noFilter, 1000000000L, Map(asset.toModifierId -> 3L)).left.value shouldBe
        a[ReplaceCompactCollectBoxSelector.MaxInputsExceededError]
    }
  }
}
