package org.ergoplatform.nodeView.viewholder

import akka.actor.{ActorSystem, Props}
import akka.testkit.{TestActorRef, TestProbe}
import org.ergoplatform.consensus.{ModifierSemanticValidity, ProgressInfo}
import org.ergoplatform.modifiers.history.BlockTransactions
import org.ergoplatform.modifiers.mempool.ErgoTransaction
import org.ergoplatform.modifiers.{BlockSection, ErgoFullBlock}
import org.ergoplatform.network.ErgoNodeViewSynchronizerMessages._
import org.ergoplatform.nodeView.UtxoNodeViewHolder
import org.ergoplatform.nodeView.history.ErgoHistory
import org.ergoplatform.nodeView.state.{StateType, UtxoState}
import org.ergoplatform.nodeView.state.wrapped.WrappedUtxoState
import org.ergoplatform.utils.HistoryTestHelpers._
import org.ergoplatform.utils.generators.ValidBlocksGenerators._
import org.ergoplatform.utils.{ErgoCorePropertyTest, NodeViewTestConfig}
import org.ergoplatform.validation.MalformedModifierError

import scala.concurrent.duration._
import scala.concurrent.Await

class ModifierApplicationHandlersSpec extends ErgoCorePropertyTest with BlockTransactionsFixtures {
  import org.ergoplatform.utils.ErgoNodeTestConstants._

  private case class Prepared(history: ErgoHistory,
                              state: UtxoState,
                              parent: ErgoFullBlock,
                              original: ErgoFullBlock,
                              altered: ErgoFullBlock,
                              progressInfo: ProgressInfo[BlockSection])

  private def prepareBlock(): Prepared = {
    val (utxoState, boxHolder) = createUtxoState(settings)
    val genesis = validFullBlock(None, utxoState, boxHolder)
    val stateAfterGenesis = WrappedUtxoState(utxoState, boxHolder, settings).applyModifier(genesis)(_ => ()).get
    val (funding, stateAfterFunding) = fundingBlock(genesis, stateAfterGenesis)
    val (original, altered) = alternativeProofBlock(funding, stateAfterFunding)

    val history = generateHistory(verifyTransactions = true, StateType.Utxo, PoPoWBootstrap = false, blocksToKeep = -1)
    Seq(genesis, funding).foreach { block =>
      history.append(block.header).isSuccess shouldBe true
      block.blockSections.foreach(section => history.append(section).isSuccess shouldBe true)
      history.reportModifierIsValid(block).isSuccess shouldBe true
    }
    history.append(original.header).isSuccess shouldBe true
    original.blockSections.filterNot(_.modifierTypeId == BlockTransactions.modifierTypeId)
      .foreach(section => history.append(section).isSuccess shouldBe true)
    val progressInfo = history.append(altered.blockTransactions).get._2
    progressInfo.toApply.last.id shouldBe original.id
    history.bestFullBlockIdOpt shouldBe Some(original.id)
    Prepared(history, stateAfterFunding, funding, original, altered, progressInfo)
  }

  private def withPreparedHolder(test: (TestActorRef[UtxoNodeViewHolder], Prepared, ActorSystem) => Unit): Unit = {
    implicit val system: ActorSystem = ActorSystem()
    val configuredSettings = NodeViewTestConfig(StateType.Utxo, verifyTransactions = true, popowBootstrap = false)
      .toSettings.copy(directory = java.nio.file.Files.createTempDirectory("handler-spec").toFile.getAbsolutePath)
    val holder = TestActorRef[UtxoNodeViewHolder](Props(new UtxoNodeViewHolder(configuredSettings)))
    var preparedOpt = Option.empty[Prepared]
    try {
      val prepared = prepareBlock()
      preparedOpt = Some(prepared)
      test(holder, prepared, system)
    } finally {
      preparedOpt.foreach { prepared =>
        prepared.history.closeStorage()
        prepared.state.closeStorage()
      }
      Await.result(system.terminate(), Duration.Inf)
    }
  }

  private def successEventProbe(system: ActorSystem): TestProbe = {
    val probe = TestProbe()(system)
    system.eventStream.subscribe(probe.ref, classOf[LocalBlockApplied])
    system.eventStream.subscribe(probe.ref, classOf[RemoteBlockApplied])
    system.eventStream.subscribe(probe.ref, classOf[SyntacticallySuccessfulModifier])
    probe
  }

  property("applyModifierAndReport applies a block and publishes its success") {
    withPreparedHolder { (holderRef, prepared, system) =>
      import prepared._
      val holder = holderRef.underlyingActor
      val probe = successEventProbe(system)
      val updateInfo = holder.UpdateInformation(history, state, None, None, IndexedSeq.empty)

      val result = holder.applyModifierAndReport(updateInfo, original, history, progressInfo, IndexedSeq.empty, local = false)

      result.isSuccess shouldBe true
      result.get.failedMod shouldBe None
      result.get.suffix shouldBe Seq(original)
      result.get.state.version shouldBe org.ergoplatform.core.idToVersion(original.id)
      probe.expectMsgType[RemoteBlockApplied].header shouldBe original.header
    }
  }

  property("reportModifierApplied marks validity and returns the applied suffix") {
    withPreparedHolder { (holderRef, prepared, system) =>
      import prepared._
      val holder = holderRef.underlyingActor
      val stateAfterApply = state.applyModifier(original, None)(_ => ()).get
      val updateInfo = holder.UpdateInformation(history, state, None, None, IndexedSeq.empty)

      val result = holder.reportModifierApplied(updateInfo, original, stateAfterApply, history, local = true)

      result.isSuccess shouldBe true
      result.get.suffix shouldBe Seq(original)
      history.isSemanticallyValid(original.header.id) shouldBe ModifierSemanticValidity.Valid
      result.get.state shouldBe stateAfterApply
    }
  }

  property("publishFullBlockApplied clears deferred state and emits local and remote events") {
    withPreparedHolder { (holderRef, prepared, system) =>
      import prepared._
      val holder = holderRef.underlyingActor
      val probe = successEventProbe(system)
      val transactionsId = original.header.transactionsId

      holder.blockTransactionsRecoveryAttempts.update(transactionsId, 2)
      holder.deferredBlockTransactions += transactionsId
      holder.publishFullBlockApplied(original, local = true)

      holder.blockTransactionsRecoveryAttempts should not contain transactionsId
      holder.deferredBlockTransactions should not contain transactionsId
      probe.expectMsgType[SyntacticallySuccessfulModifier].modifierId shouldBe transactionsId
      probe.expectMsgType[LocalBlockApplied].header shouldBe original.header

      holder.deferredBlockTransactions += transactionsId
      holder.publishFullBlockApplied(original, local = false)
      probe.expectMsgType[SyntacticallySuccessfulModifier].modifierId shouldBe transactionsId
      probe.expectMsgType[RemoteBlockApplied].header shouldBe original.header
    }
  }

  property("recoverFullBlock removes the candidate and returns recovery progress") {
    withPreparedHolder { (holderRef, prepared, system) =>
      import prepared._
      val holder = holderRef.underlyingActor
      val probe = TestProbe()(system)
      system.eventStream.subscribe(probe.ref, classOf[RecoverableFailedModification])
      val updateInfo = holder.UpdateInformation(history, state, None, None, IndexedSeq.empty)
      val error = new Exception("invalid candidate")

      val result = holder.recoverFullBlock(updateInfo, altered, error, history, progressInfo, IndexedSeq.empty)

      result.isSuccess shouldBe true
      result.get.failedMod shouldBe Some(altered)
      result.get.alternativeProgressInfo.get.toDownload shouldBe
        Seq(BlockTransactions.modifierTypeId -> altered.header.transactionsId)
      history.contains(altered.header.transactionsId) shouldBe false
      history.bestFullBlockIdOpt shouldBe Some(parent.id)
      result.get.state shouldBe state
      probe.expectMsgType[RecoverableFailedModification].modifierId shouldBe altered.header.transactionsId
    }
  }

  property("reportModifierFailure recovers three times and invalidates the fourth candidate") {
    withPreparedHolder { (holderRef, prepared, system) =>
      import prepared._
      val holder = holderRef.underlyingActor
      val error = new Exception("invalid candidate")
      var currentHistory = history
      var currentProgress = progressInfo

      (1 to 3).foreach { _ =>
        val updateInfo = holder.UpdateInformation(currentHistory, state, None, None, IndexedSeq.empty)
        val result = holder.reportModifierFailure(updateInfo, altered, error, currentHistory, currentProgress,
          IndexedSeq.empty, local = false)
        result.isSuccess shouldBe true
        result.get.failedMod shouldBe Some(altered)
        currentHistory.contains(altered.header.transactionsId) shouldBe false
        currentHistory = result.get.history
        currentProgress = currentHistory.append(altered.blockTransactions).get._2
      }

      val finalUpdate = holder.UpdateInformation(currentHistory, state, None, None, IndexedSeq.empty)
      val finalResult = holder.reportModifierFailure(finalUpdate, altered, error, currentHistory, currentProgress,
        IndexedSeq.empty, local = false)
      finalResult.isSuccess shouldBe true
      currentHistory.isSemanticallyValid(altered.header.id) shouldBe ModifierSemanticValidity.Invalid
      currentHistory.bestFullBlockIdOpt shouldBe Some(parent.id)
    }
  }

  property("reportModifierFailure immediately invalidates a locally generated block") {
    withPreparedHolder { (holderRef, prepared, system) =>
      import prepared._
      val holder = holderRef.underlyingActor
      val updateInfo = holder.UpdateInformation(history, state, None, None, IndexedSeq.empty)

      val result = holder.reportModifierFailure(updateInfo, altered, new Exception("invalid"), history, progressInfo,
        IndexedSeq.empty, local = true)

      result.isSuccess shouldBe true
      history.isSemanticallyValid(altered.header.id) shouldBe ModifierSemanticValidity.Invalid
      history.contains(altered.header.transactionsId) shouldBe true
    }
  }

  property("invalidateModifier emits section and block failures and removes the failed transaction") {
    withPreparedHolder { (holderRef, prepared, system) =>
      import prepared._
      val holder = holderRef.underlyingActor
      val probe = TestProbe()(system)
      system.eventStream.subscribe(probe.ref, classOf[SemanticallyFailedModification])
      system.eventStream.subscribe(probe.ref, classOf[FailedOnRecheckTransaction])
      val transactionId = altered.blockTransactions.txs.head.id
      val error = new MalformedModifierError("transaction failed", transactionId, ErgoTransaction.modifierTypeId)
      val updateInfo = holder.UpdateInformation(history, state, None, None, IndexedSeq.empty)

      val result = holder.invalidateModifier(updateInfo, altered, error, history, progressInfo, local = false)

      result.isSuccess shouldBe true
      history.isSemanticallyValid(altered.header.id) shouldBe ModifierSemanticValidity.Invalid
      val failures = Seq(probe.expectMsgType[SemanticallyFailedModification], probe.expectMsgType[SemanticallyFailedModification])
      failures.map(_.typeId) should contain theSameElementsAs
        Seq(BlockTransactions.modifierTypeId, ErgoFullBlock.modifierTypeId)
      probe.expectMsgType[FailedOnRecheckTransaction].id shouldBe transactionId
    }
  }
}
