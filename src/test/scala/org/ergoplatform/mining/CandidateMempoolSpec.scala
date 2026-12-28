package org.ergoplatform.mining

import org.ergoplatform.{ErgoBox, ErgoBoxCandidate, Input, UnsignedInput}
import org.ergoplatform.modifiers.mempool.{
  ErgoTransaction,
  UnconfirmedTransaction,
  UnsignedErgoTransaction
}
import org.ergoplatform.nodeView.mempool.ErgoMemPool
import org.ergoplatform.nodeView.mempool.ErgoMemPoolUtils.ProcessingOutcome
import org.ergoplatform.nodeView.state.{BoxHolder, StateType, UtxoState}
import org.ergoplatform.settings.Constants.TrueTree
import org.ergoplatform.utils.{ErgoCorePropertyTest, HistoryTestHelpers}
import org.ergoplatform.utils.ErgoCoreTestConstants.{
  defaultMinerPk,
  defaultNBits,
  defaultProver,
  defaultTimestamp,
  defaultVotes,
  emptyVSUpdate,
  feeProp,
  parameters
}
import org.ergoplatform.utils.ErgoNodeTestConstants.settings
import org.ergoplatform.utils.generators.ValidBlocksGenerators.createUtxoState
import scorex.util.{ModifierId, bytesToId}
import sigma.ast.ErgoTree
import sigma.interpreter.ProverResult

class CandidateMempoolSpec extends ErgoCorePropertyTest {
  private val fee = 1000000L
  private val fundingId = bytesToId(Array.fill(32)(1.toByte))
  private val funding = new ErgoBoxCandidate(1000000000L, TrueTree, 0)
    .toBox(fundingId, 0.toShort)
  private val other = new ErgoBoxCandidate(1000000000L, TrueTree, 0)
    .toBox(fundingId, 1.toShort)
  private val locked = new ErgoBoxCandidate(
    1000000000L, ErgoTree.fromSigmaBoolean(defaultMinerPk), 0
  ).toBox(fundingId, 2.toShort)

  private def withState(test: UtxoState => Unit): Unit = {
    val state = createUtxoState(BoxHolder(Seq(funding, other, locked)), parameters)
    try test(state)
    finally state.closeStorage()
  }

  private def spend(box: ErgoBox, amount: Long = fee): ErgoTransaction =
    ErgoTransaction(
      IndexedSeq(Input(box.id, ProverResult.empty)),
      IndexedSeq(
        new ErgoBoxCandidate(box.value - amount, TrueTree, 0),
        new ErgoBoxCandidate(amount, feeProp, 0)
      )
    )

  private def admit(state: UtxoState, txs: ErgoTransaction*): ErgoMemPool =
    txs.foldLeft(ErgoMemPool.empty(settings)) { (pool, tx) =>
      val (next, outcome) = pool.process(UnconfirmedTransaction(tx, None), state)
      outcome shouldBe a[ProcessingOutcome.Accepted]
      next
    }

  private def collect(
    state: UtxoState,
    txs: Seq[ErgoTransaction],
    size: Int = Int.MaxValue
  ): (Seq[ErgoTransaction], Seq[ModifierId]) =
    CandidateGenerator.collectTxs(
      defaultMinerPk, parameters.maxBlockCost, size, state,
      state.stateContext.upcoming(
        defaultMinerPk.value, defaultTimestamp, defaultNBits, defaultVotes,
        emptyVSUpdate, parameters.blockVersion
      ), txs
    )

  property("requested mempool parents survive repeated candidate generation with a child") {
    withState { state =>
      val parent = spend(funding)
      val child = spend(parent.outputs.head)
      val pool = admit(state, parent)
      val history = HistoryTestHelpers.generateHistory(
        verifyTransactions = true, stateType = StateType.Utxo,
        PoPoWBootstrap = false, blocksToKeep = 100
      )
      try {
        def refresh(before: ErgoMemPool, request: Seq[ErgoTransaction]): ErgoMemPool = {
          val (candidate, eliminate) = CandidateGenerator.generateCandidate(
            history, state, before, defaultMinerPk, request, None, settings
          ).get.get
          val selected = candidate.candidateBlock.transactions
          selected.map(_.id).dropRight(1) shouldBe Seq(parent.id, child.id)
          selected.last.outputs.head.value shouldBe 2 * fee
          val after = eliminate.ids.foldLeft(before)((p, id) => p.invalidate(id))
          after.contains(parent.id) shouldBe true
          eliminate.ids shouldBe empty
          state.boxById(funding.id) shouldBe defined
          after
        }
        val retained = refresh(pool, Seq(parent, child))
        refresh(retained, Seq(parent, parent, child, child))
      } finally history.closeStorage()
    }
  }

  property("a duplicate does not mask a distinct conflicting spend") {
    withState { state =>
      val parent = spend(funding)
      val conflict = spend(funding, 2 * fee)
      val (selected, rejected) = collect(state, Seq(parent, parent, conflict))
      selected.dropRight(1).map(_.id) shouldBe Seq(parent.id)
      rejected shouldBe Seq(conflict.id)
    }
  }

  property("genuinely invalid pool entries are still removed") {
    withState { state =>
      val good = spend(funding)
      val unsigned = spend(locked)
      val orphan = spend(spend(other).outputs.head)
      // Bypass admission to simulate a stale snapshot at candidate recheck.
      val pool = admit(state, good).put(Seq(unsigned, orphan).map(UnconfirmedTransaction(_, None)))
      pool.size shouldBe 3
      val (selected, invalid) = collect(state, pool.getAllPrioritized.map(_.transaction))
      selected.dropRight(1).map(_.id) shouldBe Seq(good.id)
      invalid should contain theSameElementsAs Seq(unsigned.id, orphan.id)
      val retained = invalid.foldLeft(pool)((p, id) => p.invalidate(id))
      retained.getAllPrioritized.map(_.id) shouldBe Seq(good.id)
    }
  }

  property("a bad signature cannot eliminate a valid version with the same id") {
    withState { state =>
      val context = state.stateContext.simplifiedUpcoming()
      val unsigned = UnsignedErgoTransaction(
        IndexedSeq(new UnsignedInput(locked.id)), spend(locked).outputCandidates
      )
      val valid = ErgoTransaction(
        defaultProver.sign(unsigned, IndexedSeq(locked), IndexedSeq.empty, context).get
      )
      val invalid = valid.copy(inputs = IndexedSeq(Input(locked.id, ProverResult.empty)))
      valid.id shouldBe invalid.id
      invalid.statelessValidity().isSuccess shouldBe true
      state.validateWithCost(invalid, context, Int.MaxValue, None).isFailure shouldBe true
      val pool = admit(state, valid)
      val child = spend(valid.outputs.head)
      for (versions <- Seq(Seq(invalid, valid), Seq(valid, invalid), Seq(invalid, valid, valid))) {
        val (selected, rejected) = collect(state, versions :+ child)
        selected.dropRight(1).map(_.id) shouldBe Seq(valid.id, child.id)
        selected.head.bytes shouldEqual valid.bytes
        rejected.foldLeft(pool)((p, id) => p.invalidate(id)).contains(valid.id) shouldBe true
        rejected shouldBe empty
      }
      collect(state, Seq(invalid, child))._2 shouldBe Seq(invalid.id, child.id)
      collect(state, Seq(invalid, invalid))._2 shouldBe Seq(invalid.id)
      // The later valid witness does not excuse a separate missing input.
      collect(state, Seq(invalid, child, valid))._2 shouldBe Seq(child.id)
      // A valid version may be at or beyond a size stop.
      collect(state, Seq(invalid, spend(other), valid), size = 1)._2 shouldBe empty
      collect(state, Seq(invalid, valid), size = 1)._2 shouldBe empty
      collect(state, Seq(invalid, spend(other)), size = 1)._2 shouldBe Seq(invalid.id)
    }
  }
}
