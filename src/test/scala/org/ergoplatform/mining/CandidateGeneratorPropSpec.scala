package org.ergoplatform.mining

import org.ergoplatform.{DataInput, ErgoBox, ErgoBoxCandidate, ErgoTreePredef, Input}
import org.ergoplatform.ErgoBox.TokenId
import org.ergoplatform.modifiers.mempool.{ErgoTransaction, UnconfirmedTransaction}
import org.ergoplatform.nodeView.history.ErgoHistoryUtils._
import org.ergoplatform.nodeView.state.{BoxHolder, ErgoStateContext}
import org.ergoplatform.sdk.wallet.Constants.MaxAssetsPerBox
import org.ergoplatform.settings.{MonetarySettings, Parameters}
import org.ergoplatform.settings.Constants.TrueTree
import org.ergoplatform.utils.{BoxUtils, ErgoCorePropertyTest, RandomWrapper}
import org.ergoplatform.wallet.interpreter.ErgoInterpreter
import org.scalacheck.Gen
import scorex.crypto.hash.Blake2b256
import scorex.util.{ModifierId, bytesToId}
import sigma.Colls
import sigma.data.{Digest32Coll, ProveDlog}
import sigma.interpreter.ProverResult

import scala.annotation.tailrec
import scala.concurrent.duration._
import scala.util.{Success, Try}

class CandidateGeneratorPropSpec extends ErgoCorePropertyTest {
  import org.ergoplatform.utils.ErgoNodeTestConstants._
  import org.ergoplatform.utils.ErgoCoreTestConstants._
  import org.ergoplatform.utils.generators.ErgoCoreGenerators._
  import org.ergoplatform.utils.generators.ErgoNodeTransactionGenerators._
  import org.ergoplatform.utils.generators.ValidBlocksGenerators._

  val delta: Int = settings.chainSettings.monetary.minerRewardDelay

  private def expectedRewardOutputScriptBytes(pk: ProveDlog): Array[Byte] =
    ErgoTreePredef.rewardOutputScript(delta, pk).bytes

  implicit private val verifier: ErgoInterpreter = ErgoInterpreter(parameters)

  property("minersRewardAtHeight test vectors") {
    emission.minersRewardAtHeight(525000) shouldBe 67500000000L
    emission.minersRewardAtHeight(525600) shouldBe 67500000000L
    emission.minersRewardAtHeight(590400) shouldBe 67500000000L
    emission.minersRewardAtHeight(655200) shouldBe 66000000000L
    emission.minersRewardAtHeight(720000) shouldBe 63000000000L
    emission.minersRewardAtHeight(784800) shouldBe 60000000000L
    emission.minersRewardAtHeight(849600) shouldBe 57000000000L
    emission.minersRewardAtHeight(914400) shouldBe 54000000000L
    emission.minersRewardAtHeight(979200) shouldBe 51000000000L
    emission.minersRewardAtHeight(1044000) shouldBe 48000000000L
    emission.minersRewardAtHeight(1108800) shouldBe 45000000000L
    emission.minersRewardAtHeight(1173600) shouldBe 42000000000L
    emission.minersRewardAtHeight(1238400) shouldBe 39000000000L
    emission.minersRewardAtHeight(1303200) shouldBe 36000000000L
    emission.minersRewardAtHeight(1368000) shouldBe 33000000000L
    emission.minersRewardAtHeight(1432800) shouldBe 30000000000L
    emission.minersRewardAtHeight(1497600) shouldBe 27000000000L
    emission.minersRewardAtHeight(1562400) shouldBe 24000000000L
    emission.minersRewardAtHeight(1627200) shouldBe 21000000000L
    emission.minersRewardAtHeight(1692000) shouldBe 18000000000L
    emission.minersRewardAtHeight(1756800) shouldBe 15000000000L
    emission.minersRewardAtHeight(1821600) shouldBe 12000000000L
    emission.minersRewardAtHeight(1886400) shouldBe 9000000000L
    emission.minersRewardAtHeight(1951200) shouldBe 6000000000L
    emission.minersRewardAtHeight(2016000) shouldBe 3000000000L
    emission.minersRewardAtHeight(2080799) shouldBe 3000000000L
    emission.minersRewardAtHeight(2080800) shouldBe 0L
  }

  property("collect reward from emission box only") {
    val us = createUtxoState(settings)._1
    us.emissionBoxOpt should not be None
    val expectedReward = emission.minersRewardAtHeight(us.stateContext.currentHeight)

    val incorrectTxs =
      CandidateGenerator.collectEmission(us, proveDlogGen.sample.get, emptyStateContext).toSeq
    val txs = CandidateGenerator.collectEmission(us, defaultMinerPk, emptyStateContext).toSeq

    txs.size shouldBe 1
    val emissionTx = txs.head
    emissionTx.outputs.length shouldBe 2
    emissionTx.outputs.last.value shouldBe expectedReward
    emissionTx.outputs.last.propositionBytes shouldEqual expectedRewardOutputScriptBytes(
      defaultMinerPk
    )

    us.applyModifier(validFullBlock(None, us, incorrectTxs), None)(_ => ()) shouldBe 'failure
    us.applyModifier(validFullBlock(None, us, txs), None)(_ => ()) shouldBe 'success
  }

  property("collect reward from transaction fees only") {
    val bh     = boxesHolderGen.sample.get
    val us     = createUtxoState(bh, parameters)
    val height = us.stateContext.currentHeight
    val blockTx = validTransactionFromBoxes(
      bh.boxes.take(2).values.toIndexedSeq,
      outputsProposition = feeProp
    )

    val txs =
      CandidateGenerator.collectFees(height, Seq(blockTx), defaultMinerPk, emptyStateContext).toSeq
    val incorrect = CandidateGenerator
      .collectFees(height, Seq(blockTx), proveDlogGen.sample.get, emptyStateContext)
      .toSeq
    txs.length shouldBe 1
    val feeTx = txs.head
    feeTx.outputs.length shouldBe 1
    feeTx.outputs.head.value shouldBe txs.flatMap(_.outputs).map(_.value).sum
    feeTx.outputs.head.propositionBytes shouldEqual expectedRewardOutputScriptBytes(
      defaultMinerPk
    )

    us.applyModifier(validFullBlock(None, us, blockTx +: incorrect), None)(_ => ()) shouldBe 'failure
    us.applyModifier(validFullBlock(None, us, blockTx +: txs), None)(_ => ()) shouldBe 'success
  }

  property("filter out double spend txs") {
    val tx = validErgoTransactionGen.sample.get._2
    CandidateGenerator.doublespend(Seq(tx), tx) shouldBe true

    val inputs = validErgoTransactionGenTemplate(minAssets = 0, maxAssets = -1).sample.get._1
    val (l, r) = inputs.splitAt(50)
    val tx_1   = validTransactionFromBoxes(l)
    val tx_2   = validTransactionFromBoxes(r :+ l.last) //conflicting with tx_1
    val tx_3   = validTransactionFromBoxes(r) //conflicting with tx_2, not conflicting with tx_1

    CandidateGenerator.doublespend(Seq(tx_1), tx_2) shouldBe true
    CandidateGenerator.doublespend(Seq(tx_1), tx_3) shouldBe false
    CandidateGenerator.doublespend(Seq(tx_1, tx_2), tx_1) shouldBe true
    CandidateGenerator.doublespend(Seq(tx_1, tx_2), tx_2) shouldBe true
    CandidateGenerator.doublespend(Seq(tx_1, tx_3), tx) shouldBe false
  }

  property("should only collect valid transactions") {
    def checkCollectTxs(
      maxCost: Int,
      maxSize: Int,
      withTokens: Boolean = false
    ): Unit = {

      val bh          = boxesHolderGen.sample.get
      val rnd         = new RandomWrapper
      val us          = createUtxoState(bh, parameters)
      val minValue    = BoxUtils.sufficientAmount(parameters)
      val inputs      = bh.boxes.values.toIndexedSeq.filter(_.value >= minValue * 2).takeRight(100)
      val txsWithFees = inputs.map(i =>
        validTransactionFromBoxes(IndexedSeq(i), rnd, issueNew = withTokens, feeProp)
      )
      val head = txsWithFees.head

      val h = validFullBlock(None, us, bh, rnd).header
      val upcomingContext = us.stateContext.upcoming(
        h.minerPk,
        h.timestamp,
        h.nBits,
        h.votes,
        emptyVSUpdate,
        h.version
      )
      upcomingContext.currentHeight shouldBe (us.stateContext.currentHeight + 1)

      val fromSmallMempool = CandidateGenerator
        .collectTxs(
          defaultMinerPk,
          maxCost,
          maxSize,
          us,
          upcomingContext,
          Seq(head)
        )
        ._1
      fromSmallMempool.size shouldBe 2
      fromSmallMempool.contains(head) shouldBe true

      val fromBigMempool = CandidateGenerator
        .collectTxs(
          defaultMinerPk,
          maxCost,
          maxSize,
          us,
          upcomingContext,
          txsWithFees
        )
        ._1

      val newBoxes = fromBigMempool.flatMap(_.outputs)
      val costs: Seq[Int] = fromBigMempool.map { tx =>
        us.validateWithCost(tx, upcomingContext, Int.MaxValue, Some(verifier)).getOrElse {
          val boxesToSpend =
            tx.inputs.map(i => newBoxes.find(b => b.id sameElements i.boxId).get)
          tx.statefulValidity(boxesToSpend, IndexedSeq(), upcomingContext).get
        }
      }

      fromBigMempool.length should be > 2
      fromBigMempool.map(_.size).sum should be < maxSize
      costs.sum should be < maxCost
      if (!withTokens) fromBigMempool.size should be < txsWithFees.size
    }

    // transactions reach computation cost block limit
    checkCollectTxs(parameters.maxBlockCost, Int.MaxValue)

    // transactions reach block size limit
    checkCollectTxs(Int.MaxValue, 4096)

    // miner collects correct transactions from mempool even if they have tokens
    checkCollectTxs(Int.MaxValue, Int.MaxValue, withTokens = true)

  }

  property("collect the same transactions as when validating the fee transaction after each of them") {
    type Tokens = Seq[(TokenId, Long)]

    // boxes anyone can spend
    def box(n: Int, value: Long, tokens: Tokens = Seq.empty): ErgoBox =
      new ErgoBox(value, TrueTree, Colls.fromItems(tokens: _*), Map.empty, ModifierId @@ f"$n%064x", 0.toShort, 0)

    // transaction which pays the whole box as fees of the same size, or to anyone if there are none
    def pay(from: ErgoBox, fees: Int = 1, dataInput: Option[ErgoBox] = None): ErgoTransaction = {
      val n         = Math.max(fees, 1)
      val allTokens = from.additionalTokens.toArray.toSeq
      val outputs   = (0 until n).map { i =>
        val tokens = allTokens.slice(allTokens.size * i / n, allTokens.size * (i + 1) / n)
        val value  = from.value * (i + 1) / n - from.value * i / n
        new ErgoBoxCandidate(value, if (fees == 0) TrueTree else feeProp, 0, Colls.fromItems(tokens: _*))
      }
      val inputs = IndexedSeq(Input(from.id, ProverResult.empty))
      ErgoTransaction(inputs, dataInput.map(b => DataInput(b.id)).toIndexedSeq, outputs)
    }

    // `rewardSpace` is what the tokens have to take in a box, each of them takes from 33 to 41 bytes
    def tokens(rewardSpace: Int): Tokens = {
      val n = Math.min(rewardSpace / 33, MaxAssetsPerBox)
      (0 until n).map { i =>
        val id: TokenId = Digest32Coll @@ Colls.fromArray(Blake2b256(s"token $i"))
        id -> (1L << (7 * Math.min(8, Math.max(0, rewardSpace - 33 * n - 8 * i))))
      }
    }

    val payments = (1 to 12).map(n => box(n, 1000000L * n))
    val many     = box(20, 127000000L)
    val big      = box(21, 1000000000000000L)
    val height   = EmptyHistoryHeight

    def contextWith(params: Parameters): ErgoStateContext =
      ErgoStateContext.empty(genesisStateDigest, settings.chainSettings, params)
        .upcoming(defaultMinerPkPoint, 1L, settings.chainSettings.initialNBits, defaultVotes, emptyVSUpdate, params.blockVersion)
    val upcomingContext = contextWith(parameters)

    def feeTxFor(txs: Seq[ErgoTransaction]): ErgoTransaction =
      CandidateGenerator.collectFees(height, txs, defaultMinerPk, upcomingContext).get

    // the box which collects the fees of the transaction with tokens is almost of the maximal size
    val rewardSpace = ErgoBox.MaxBoxSize - 2 - feeTxFor(Seq(pay(box(22, 2000000000L)))).outputs.head.bytes.length
    val withTokens  = box(22, 2000000000L, tokens(rewardSpace))
    val fewTokens   = box(23, 2000000000L, tokens(100))
    feeTxFor(Seq(pay(withTokens, fees = 2))).outputs.head.bytes.length should be <= ErgoBox.MaxBoxSize

    val us = createUtxoState(BoxHolder(payments ++ Seq(many, big, withTokens, fewTokens)), parameters)

    def costed(txs: Seq[ErgoTransaction], context: ErgoStateContext, maxCost: Int = Int.MaxValue): Try[Seq[(ErgoTransaction, Int)]] = Try {
      val verifier = ErgoInterpreter(context.currentParameters)
      txs.map(tx => tx -> us.withTransactions(txs).validateWithCost(tx, context, maxCost, Some(verifier)).get)
    }

    // the simple way to assemble a block
    @tailrec
    def assemble(txs: Seq[ErgoTransaction],
                 context: ErgoStateContext,
                 maxCost: Int,
                 maxSize: Int,
                 collected: Seq[ErgoTransaction] = Seq.empty,
                 block: Seq[ErgoTransaction] = Seq.empty,
                 invalid: Seq[ModifierId] = Seq.empty): (Seq[ErgoTransaction], Seq[ModifierId]) = txs match {
      case Seq() => block -> invalid
      case tx +: others if CandidateGenerator.doublespend(block, tx) || costed(collected :+ tx, context, maxCost).isFailure =>
        assemble(others, context, maxCost, maxSize, collected, block, invalid :+ tx.id)
      case tx +: others =>
        val newCollected = collected :+ tx
        val newBlock = newCollected ++ CandidateGenerator.collectFees(height, newCollected, defaultMinerPk, context)
        costed(newBlock, context) match {
          case Success(txs) if CandidateGenerator.correctLimits(txs, maxCost, maxSize) =>
            assemble(others, context, maxCost, maxSize, newCollected, newBlock, invalid)
          case _ => block -> invalid
        }
    }

    def check(txs: Seq[ErgoTransaction], context: ErgoStateContext, maxCost: Int, maxSize: Int): Seq[ErgoTransaction] = {
      val expected = assemble(txs, context, maxCost, maxSize)
      CandidateGenerator.collectTxs(defaultMinerPk, maxCost, maxSize, us, context, txs) shouldBe expected
      expected._1
    }

    val Seq(first, second) = payments.take(2).map(pay(_))
    val parent = pay(payments(3), fees = 0)

    // transactions, and how many of them have to be in a block without limits
    val sequences = Seq(
      12 -> (payments.map(pay(_)) :+ first),
      // the 128th input of the fee transaction and a much greater value in one step, both numbers need more bytes then
      2 -> Seq(pay(many, fees = 127), pay(big), pay(many, fees = 127)),
      // the greater value makes the box which collects the fees too big
      1 -> Seq(pay(withTokens, fees = 2), pay(big), pay(withTokens, fees = 2)),
      // several new fees at once
      5 -> Seq(first, second, pay(fewTokens), pay(many, fees = 4), pay(big), first),
      // boxes created by other transactions of the block, whose fees can be spent only once
      5 -> Seq(first, second,
        pay(payments(2), dataInput = Some(feeTxFor(Seq(first)).outputs.head)),
        pay(payments(2), dataInput = Some(feeTxFor(Seq(first, second)).outputs.head)),
        feeTxFor(Seq(first)), feeTxFor(Seq(second)),
        pay(parent.outputs.head), parent, pay(parent.outputs.head), pay(big))
    )

    try sequences.foreach { case (number, txs) =>
      val collected = check(txs, upcomingContext, Int.MaxValue, Int.MaxValue).init
      collected.size should be >= number
      // limits which let in one transaction less, and just enough for each of them
      (1 to collected.size).foreach { n =>
        val payments = collected.take(n)
        val block    = costed(payments :+ feeTxFor(payments), upcomingContext).get
        val cost     = block.map(_._2).sum
        val size     = block.map(_._1.size).sum
        Seq(cost, cost + 1).foreach(check(txs, upcomingContext, _, Int.MaxValue))
        Seq(size, size + 1).foreach(check(txs, upcomingContext, Int.MaxValue, _))
        check(txs, contextWith(parameters.withBlockCost(block.last._2)), Int.MaxValue, Int.MaxValue)
      }
    } finally us.closeStorage()
  }

  property("should not be able to spend recent fee boxes") {

    val delta          = 1
    val inputsNum      = 2
    val feeProposition = ErgoTreePredef.feeProposition(delta)

    val bh     = boxesHolderGen.sample.get
    var us     = createUtxoState(bh, parameters)
    val height = EmptyHistoryHeight

    val ms = MonetarySettings(minerRewardDelay = delta)
    val st = settings.copy(chainSettings = settings.chainSettings.copy(monetary = ms))
    val sc = ErgoStateContext.empty(genesisStateDigest, st.chainSettings, parameters)
    val txBoxes = bh.boxes.grouped(inputsNum).map(_.values.toIndexedSeq).toSeq

    val blockTx =
      validTransactionFromBoxes(txBoxes.head, outputsProposition = feeProposition)
    val txs = CandidateGenerator
      .collectFees(height, Seq(blockTx), defaultMinerPk, sc)
      .toSeq
    val block = validFullBlock(None, us, blockTx +: txs)

    us = us.applyModifier(block, None)(_ => ()).get

    val blockTx2 =
      validTransactionFromBoxes(txBoxes(1), outputsProposition = feeProposition)
    val block2 = validFullBlock(Some(block), us, IndexedSeq(blockTx2))

    val earlySpendingTx =
      validTransactionFromBoxes(txs.head.outputs, stateCtxOpt = Some(us.stateContext))

    val invalidBlock2 =
      validFullBlock(Some(block), us, IndexedSeq(earlySpendingTx, blockTx2))

    us.applyModifier(invalidBlock2, None)(_ => ()) shouldBe 'failure

    us = us.applyModifier(block2, None)(_ => ()).get

    val earlySpendingTx2 =
      validTransactionFromBoxes(txs.head.outputs, stateCtxOpt = Some(us.stateContext))

    val blockTx3 =
      validTransactionFromBoxes(txBoxes(2), outputsProposition = feeProposition)
    val block3 = validFullBlock(Some(block2), us, IndexedSeq(earlySpendingTx2, blockTx3))

    us.applyModifier(block3, None)(_ => ()) shouldBe 'success
  }

  property("collect reward from both emission box and fees") {
    val (us, _) = createUtxoState(settings)
    us.emissionBoxOpt should not be None
    val expectedReward = emission.minersRewardAtHeight(us.stateContext.currentHeight)

    forAll(
      Gen.nonEmptyListOf(validErgoTransactionGenTemplate(minAssets = 0, propositionGen = feeProp))
    ) { btxs =>
      val blockTxs = btxs.map(_._2)
      val height   = EmptyHistoryHeight
      val txs = CandidateGenerator.collectRewards(
        us.emissionBoxOpt,
        height,
        blockTxs,
        defaultMinerPk,
        emptyStateContext
      )
      txs.length shouldBe 2

      val emissionTx = txs.head
      emissionTx.outputs.length shouldBe 2
      emissionTx.outputs.last.value shouldBe expectedReward
      emissionTx.outputs.last.propositionBytes shouldEqual expectedRewardOutputScriptBytes(
        defaultMinerPk
      )

      val feeTx = txs.last
      feeTx.outputs.length shouldBe 1
      feeTx.outputs.head.value shouldBe blockTxs.flatMap(_.outputs).map(_.value).sum
      feeTx.outputs.head.propositionBytes shouldEqual expectedRewardOutputScriptBytes(
        defaultMinerPk
      )
    }
  }

  property("stale emission tx is invalidated when its box was spent by concurrently applied block") {
    val us0 = createUtxoState(settings)._1
    us0.emissionBoxOpt should not be None
    val emissionTx =
      CandidateGenerator.collectEmission(us0, defaultMinerPk, emptyStateContext).toSeq.head

    val appliedBlock = validFullBlock(None, us0, Seq(emissionTx))
    val us1          = us0.applyModifier(appliedBlock, None)(_ => ()).get

    val h = appliedBlock.header
    val upcomingContext = us1.stateContext.upcoming(
      h.minerPk,
      h.timestamp,
      h.nBits,
      h.votes,
      emptyVSUpdate,
      h.version
    )

    val (collected, invalid) = CandidateGenerator.collectTxs(
      defaultMinerPk,
      parameters.maxBlockCost,
      parameters.maxBlockSize,
      us1,
      upcomingContext,
      Seq(emissionTx)
    )

    collected shouldBe empty
    invalid shouldBe Seq(emissionTx.id)
  }

  property("mempool transactions spent by applied block are invalidated at next candidate assembly") {
    val bh       = boxesHolderGen.sample.get
    val rnd      = new RandomWrapper
    val us0      = createUtxoState(bh, parameters)
    val minValue = BoxUtils.sufficientAmount(parameters)
    val inputs   = bh.boxes.values.toIndexedSeq.filter(_.value >= minValue * 2).takeRight(10)
    val mempoolTxs =
      inputs.map(i => validTransactionFromBoxes(IndexedSeq(i), rnd, issueNew = false, feeProp))

    val appliedBlock = validFullBlock(None, us0, mempoolTxs)
    val us1          = us0.applyModifier(appliedBlock, None)(_ => ()).get

    val h = appliedBlock.header
    val upcomingContext = us1.stateContext.upcoming(
      h.minerPk,
      h.timestamp,
      h.nBits,
      h.votes,
      emptyVSUpdate,
      h.version
    )

    val (collected, invalid) = CandidateGenerator.collectTxs(
      defaultMinerPk,
      parameters.maxBlockCost,
      parameters.maxBlockSize,
      us1,
      upcomingContext,
      mempoolTxs
    )

    collected shouldBe empty
    invalid should contain theSameElementsAs mempoolTxs.map(_.id)
  }

  property("zero-fee transactions are collected without creating fee transaction") {
    val bh       = boxesHolderGen.sample.get
    val rnd      = new RandomWrapper
    val us       = createUtxoState(bh, parameters)
    val minValue = BoxUtils.sufficientAmount(parameters)
    val inputs   = bh.boxes.values.toIndexedSeq.filter(_.value >= minValue * 2).takeRight(5)
    val zeroFeeTxs = inputs.map(i => validTransactionFromBoxes(IndexedSeq(i), rnd, issueNew = false))
    zeroFeeTxs should not be empty

    val h = validFullBlock(None, us, bh, rnd).header
    val upcomingContext = us.stateContext.upcoming(
      h.minerPk,
      h.timestamp,
      h.nBits,
      h.votes,
      emptyVSUpdate,
      h.version
    )

    val (collected, invalid) = CandidateGenerator.collectTxs(
      defaultMinerPk,
      parameters.maxBlockCost,
      parameters.maxBlockSize,
      us,
      upcomingContext,
      zeroFeeTxs
    )

    invalid shouldBe empty
    collected should contain theSameElementsAs zeroFeeTxs
  }

  property("excludeAppliedTxs filters transactions of the applied best block only") {
    val now = System.currentTimeMillis()
    def utx(t: ErgoTransaction): UnconfirmedTransaction =
      new UnconfirmedTransaction(t, None, now, now, None, None)

    val tx1 = validErgoTransactionGen.sample.get._2
    val tx2 = validErgoTransactionGen.sample.get._2
    val tx3 = validErgoTransactionGen.sample.get._2
    val pool = Seq(utx(tx1), utx(tx2), utx(tx3))
    val appliedId = bytesToId(Array.fill(32)(11.toByte))
    val otherId = bytesToId(Array.fill(32)(22.toByte))

    CandidateGenerator.excludeAppliedTxs(
      pool,
      Some(appliedId -> Set(tx1.id, tx3.id)),
      Some(appliedId)
    ).map(_.id) shouldBe Seq(tx2.id)

    CandidateGenerator.excludeAppliedTxs(
      pool,
      Some(appliedId -> Set(tx1.id, tx3.id)),
      Some(otherId)
    ).map(_.id) shouldBe Seq(tx1.id, tx2.id, tx3.id)

    CandidateGenerator.excludeAppliedTxs(pool, None, Some(appliedId)) shouldBe pool

    CandidateGenerator.excludeAppliedTxs(
      pool,
      Some(appliedId -> Set.empty[ModifierId]),
      Some(appliedId)
    ) shouldBe pool
  }

  property("isChainSynced compares best full block id with state context last header id") {
    CandidateGenerator.isChainSynced(None, emptyStateContext) shouldBe true
    CandidateGenerator.isChainSynced(Some(bytesToId(Array.fill(32)(33.toByte))), emptyStateContext) shouldBe false
  }

  property("it should calculate average block mining time from creation timestamps") {
    val timestamps1 = System.currentTimeMillis()
    val timestamps2 = timestamps1 + 100
    val timestamps3 = timestamps2 + 200
    val timestamps4 = timestamps3 + 300
    val avgMiningTime = {
      CandidateGenerator.getBlockMiningTimeAvg(
        Vector(timestamps1, timestamps2, timestamps3, timestamps4)
      )
    }
    avgMiningTime shouldBe 200.millis
  }

  property("average block mining time with fewer than two timestamps is zero") {
    // a chain with only its first block gives one timestamp, so there is no interval to average
    CandidateGenerator.getBlockMiningTimeAvg(Vector(System.currentTimeMillis())) shouldBe Duration.Zero
    CandidateGenerator.getBlockMiningTimeAvg(Vector.empty) shouldBe Duration.Zero
  }
}
