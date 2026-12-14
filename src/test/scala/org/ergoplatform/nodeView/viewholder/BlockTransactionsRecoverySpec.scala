package org.ergoplatform.nodeView.viewholder

import org.ergoplatform.consensus.ModifierSemanticValidity
import org.ergoplatform.modifiers.history.BlockTransactions
import org.ergoplatform.modifiers.{BlockSection, ErgoFullBlock}
import org.ergoplatform.network.ErgoNodeViewSynchronizerMessages._
import org.ergoplatform.nodeView.ErgoNodeViewHolder.DownloadRequest
import org.ergoplatform.nodeView.ErgoNodeViewHolder.ReceivableMessages._
import org.ergoplatform.nodeView.state.StateType
import org.ergoplatform.nodeView.state.wrapped.WrappedUtxoState
import org.ergoplatform.settings.Constants.TrueTree
import org.ergoplatform.utils.fixtures.NodeViewFixture
import org.ergoplatform.utils.generators.ErgoNodeTransactionGenerators._
import org.ergoplatform.utils.generators.ValidBlocksGenerators._
import org.ergoplatform.utils.{ErgoCorePropertyTest, NodeViewTestConfig, NodeViewTestOps}

import scala.concurrent.duration._

class BlockTransactionsRecoverySpec extends ErgoCorePropertyTest with NodeViewTestOps with BlockTransactionsFixtures {
  import org.ergoplatform.utils.ErgoCoreTestConstants._

  private val MaxRecoveryAttempts = 3

  private def deliverHeaderAndOtherSections(block: ErgoFullBlock)(implicit ctx: Ctx): Unit = {
    ctx.nodeViewHolderRef ! ModifiersFromRemote(Seq(block.header))
    deliverOtherSections(block)
  }

  private def deliverOtherSections(block: ErgoFullBlock)(implicit ctx: Ctx): Unit = {
    val otherSections = block.blockSections.filterNot(_.modifierTypeId == BlockTransactions.modifierTypeId)
    ctx.nodeViewHolderRef ! ModifiersFromRemote(otherSections)
  }

  private def deliverTransactions(transactions: BlockSection)(implicit ctx: Ctx): Unit = {
    ctx.nodeViewHolderRef ! ModifiersFromRemote(Seq(transactions))
  }

  private def expectRecovery(block: ErgoFullBlock)(implicit ctx: Ctx): Unit = {
    ctx.testProbe.fishForMessage(ctxTimeout) {
      case event: RecoverableFailedModification
        if event.typeId == BlockTransactions.modifierTypeId &&
          event.modifierId == block.header.transactionsId => true
      case _ => false
    }
    ctx.testProbe.fishForMessage(ctxTimeout) {
      case DownloadRequest(fetch)
        if fetch.get(BlockTransactions.modifierTypeId).contains(Seq(block.header.transactionsId)) => true
      case _ => false
    }
  }

  private def withFixture(stateType: StateType)(test: NodeViewFixture => Unit): Unit = {
    val settings = NodeViewTestConfig(stateType, verifyTransactions = true, popowBootstrap = false).toSettings
    new NodeViewFixture(settings, parameters).apply(test)
  }

  for (stateType <- Seq(StateType.Utxo, StateType.Digest)) {
    property(s"recover original same-ID transaction section after remote proof-boundary change in $stateType mode") {
      withFixture(stateType) { fixture =>
        import fixture._

        val (utxoState, boxHolder) = createUtxoState(settings)
        val genesis = validFullBlock(None, utxoState, boxHolder)
        applyBlock(genesis) shouldBe 'success
        val stateAfterGenesis = WrappedUtxoState(utxoState, boxHolder, settings).applyModifier(genesis)(_ => ()).get
        val (funding, stateAfterFunding) = fundingBlock(genesis, stateAfterGenesis)
        applyBlock(funding) shouldBe 'success
        val (original, altered) = alternativeProofBlock(funding, stateAfterFunding)

        subscribeEvents(classOf[RecoverableFailedModification])
        subscribeEvents(classOf[DownloadRequest])

        unsubscribeEvents(classOf[SyntacticallySuccessfulModifier])
        deliverHeaderAndOtherSections(altered)
        deliverTransactions(altered.blockTransactions)
        expectRecovery(altered)

        getHistory.contains(altered.header.transactionsId) shouldBe false
        getHistory.bestFullBlockIdOpt shouldBe Some(funding.id)
        getHistory.bestHeaderOpt shouldBe Some(altered.header)
        getHistory.isSemanticallyValid(altered.header.id) should not be ModifierSemanticValidity.Invalid
        getCurrentState.version shouldBe org.ergoplatform.core.idToVersion(funding.id)

        subscribeEvents(classOf[SyntacticallySuccessfulModifier])
        deliverTransactions(original.blockTransactions)
        ctx.testProbe.fishForMessage(ctxTimeout) {
          case event: SyntacticallySuccessfulModifier
            if event.typeId == BlockTransactions.modifierTypeId &&
              event.modifierId == original.header.transactionsId => true
          case _ => false
        }
        getHistory.bestFullBlockIdOpt shouldBe Some(original.id)
        getHistory.contains(original.header.transactionsId) shouldBe true
        getHistory.isSemanticallyValid(original.header.id) shouldBe ModifierSemanticValidity.Valid
      }
    }
  }

  property("defer transaction-section success until full-block validation when transactions arrive first") {
    withFixture(StateType.Utxo) { fixture =>
      import fixture._

      val (utxoState, boxHolder) = createUtxoState(settings)
      val genesis = validFullBlock(None, utxoState, boxHolder)
      applyBlock(genesis) shouldBe 'success
      val stateAfterGenesis = WrappedUtxoState(utxoState, boxHolder, settings).applyModifier(genesis)(_ => ()).get
      val (funding, stateAfterFunding) = fundingBlock(genesis, stateAfterGenesis)
      applyBlock(funding) shouldBe 'success
      val (original, altered) = alternativeProofBlock(funding, stateAfterFunding)

      subscribeEvents(classOf[SyntacticallySuccessfulModifier])
      subscribeEvents(classOf[RecoverableFailedModification])
      subscribeEvents(classOf[DownloadRequest])
      nodeViewHolderRef ! ModifiersFromRemote(Seq(altered.header))
      ctx.testProbe.receiveWhile(1.second) { case _ => () }
      deliverTransactions(altered.blockTransactions)
      unsubscribeEvents(classOf[DownloadRequest])
      ctx.testProbe.expectNoMessage(300.millis)

      subscribeEvents(classOf[DownloadRequest])
      deliverOtherSections(altered)
      expectRecovery(altered)

      deliverTransactions(original.blockTransactions)
      ctx.testProbe.fishForMessage(ctxTimeout) {
        case event: SyntacticallySuccessfulModifier
          if event.typeId == BlockTransactions.modifierTypeId &&
            event.modifierId == original.header.transactionsId => true
        case _ => false
      }
      getHistory.bestFullBlockIdOpt shouldBe Some(original.id)
    }
  }

  property("stop retrying after three remote transaction-section failures") {
    withFixture(StateType.Utxo) { fixture =>
      import fixture._

      val (utxoState, boxHolder) = createUtxoState(settings)
      val genesis = validFullBlock(None, utxoState, boxHolder)
      applyBlock(genesis) shouldBe 'success
      val stateAfterGenesis = WrappedUtxoState(utxoState, boxHolder, settings).applyModifier(genesis)(_ => ()).get
      val (funding, stateAfterFunding) = fundingBlock(genesis, stateAfterGenesis)
      applyBlock(funding) shouldBe 'success
      val (_, altered) = alternativeProofBlock(funding, stateAfterFunding)

      subscribeEvents(classOf[RecoverableFailedModification])
      subscribeEvents(classOf[DownloadRequest])
      subscribeEvents(classOf[SemanticallyFailedModification])
      unsubscribeEvents(classOf[SyntacticallySuccessfulModifier])

      deliverHeaderAndOtherSections(altered)
      (1 to MaxRecoveryAttempts).foreach { _ =>
        deliverTransactions(altered.blockTransactions)
        expectRecovery(altered)
        getHistory.contains(altered.header.transactionsId) shouldBe false
        getHistory.isSemanticallyValid(altered.header.id) should not be ModifierSemanticValidity.Invalid
      }

      deliverTransactions(altered.blockTransactions)
      ctx.testProbe.fishForMessage(ctxTimeout) {
        case event: SemanticallyFailedModification
          if event.typeId == BlockTransactions.modifierTypeId &&
            event.modifierId == altered.header.transactionsId => true
        case _ => false
      }
      ctx.testProbe.fishForMessage(ctxTimeout) {
        case event: SemanticallyFailedModification
          if event.typeId == ErgoFullBlock.modifierTypeId &&
            event.modifierId == altered.header.id => true
        case _ => false
      }
      getHistory.bestFullBlockIdOpt shouldBe Some(funding.id)
      getHistory.isSemanticallyValid(altered.header.id) shouldBe ModifierSemanticValidity.Invalid
    }
  }

  property("restore the actual applied parent when recovering during a chain switch") {
    withFixture(StateType.Utxo) { fixture =>
      import fixture._
      val (utxoState, boxHolder) = createUtxoState(settings)
      val genesis = validFullBlock(None, utxoState, boxHolder)
      applyBlock(genesis) shouldBe 'success
      val stateAfterGenesis = WrappedUtxoState(utxoState, boxHolder, settings).applyModifier(genesis)(_ => ()).get
      val (funding, stateAfterFunding) = fundingBlock(genesis, stateAfterGenesis)
      applyBlock(funding) shouldBe 'success

      val oldForkBoxes = stateAfterFunding.takeBoxes(1000).filter(_.ergoTree == TrueTree).take(1).toIndexedSeq
      val oldForkTransaction = validTransactionFromBoxes(oldForkBoxes, stateCtxOpt = Some(stateAfterFunding.stateContext))
      val oldForkBlock = validFullBlock(Some(funding), stateAfterFunding, Seq(oldForkTransaction))
      applyBlock(oldForkBlock) shouldBe 'success
      getHistory.bestFullBlockIdOpt shouldBe Some(oldForkBlock.id)

      val (original, altered) = alternativeProofBlock(funding, stateAfterFunding)
      original.id should not be oldForkBlock.id
      val stateAfterGenuine = stateAfterFunding.applyModifier(original)(_ => ()).get
      val newForkChild = validFullBlock(Some(original), stateAfterGenuine)
      applyHeader(original.header) shouldBe 'success
      applyHeader(newForkChild.header) shouldBe 'success
      getHistory.bestHeaderOpt shouldBe Some(newForkChild.header)
      deliverOtherSections(newForkChild)
      deliverTransactions(newForkChild.blockTransactions)

      subscribeEvents(classOf[RecoverableFailedModification])
      subscribeEvents(classOf[DownloadRequest])
      subscribeEvents(classOf[SyntacticallySuccessfulModifier])
      deliverOtherSections(altered)
      deliverTransactions(altered.blockTransactions)
      expectRecovery(altered)

      getCurrentState.version shouldBe org.ergoplatform.core.idToVersion(funding.id)
      getHistory.bestFullBlockIdOpt shouldBe Some(funding.id)
      getHistory.bestHeaderOpt shouldBe Some(newForkChild.header)
      getHistory.isSemanticallyValid(original.header.id) should not be ModifierSemanticValidity.Invalid

      deliverTransactions(original.blockTransactions)
      ctx.testProbe.fishForMessage(ctxTimeout) {
        case event: SyntacticallySuccessfulModifier
          if event.typeId == BlockTransactions.modifierTypeId &&
            event.modifierId == original.header.transactionsId => true
        case _ => false
      }
      getCurrentState.version shouldBe org.ergoplatform.core.idToVersion(original.id)
      getHistory.bestFullBlockIdOpt shouldBe Some(original.id)
    }
  }

  property("retry arbitrary remote full-block failures but not locally generated failures") {
    withFixture(StateType.Utxo) { fixture =>
      import fixture._
      val (utxoState, boxHolder) = createUtxoState(settings)
      val genesis = validFullBlock(None, utxoState, boxHolder)
      applyBlock(genesis) shouldBe 'success
      val stateAfterGenesis = WrappedUtxoState(utxoState, boxHolder, settings).applyModifier(genesis)(_ => ()).get
      val invalidBlock = invalidSingleInputBlock(genesis, stateAfterGenesis)

      subscribeEvents(classOf[RecoverableFailedModification])
      subscribeEvents(classOf[DownloadRequest])
      unsubscribeEvents(classOf[SyntacticallySuccessfulModifier])
      deliverHeaderAndOtherSections(invalidBlock)
      deliverTransactions(invalidBlock.blockTransactions)
      expectRecovery(invalidBlock)
      getHistory.bestFullBlockIdOpt shouldBe Some(genesis.id)
      getHistory.isSemanticallyValid(invalidBlock.header.id) should not be ModifierSemanticValidity.Invalid
    }

    withFixture(StateType.Utxo) { fixture =>
      import fixture._
      val (utxoState, boxHolder) = createUtxoState(settings)
      val genesis = validFullBlock(None, utxoState, boxHolder)
      applyBlock(genesis) shouldBe 'success
      val stateAfterGenesis = WrappedUtxoState(utxoState, boxHolder, settings).applyModifier(genesis)(_ => ()).get
      val invalidBlock = invalidSingleInputBlock(genesis, stateAfterGenesis)

      subscribeEvents(classOf[RecoverableFailedModification])
      subscribeEvents(classOf[SemanticallyFailedModification])
      applyBlock(invalidBlock) shouldBe 'success
      ctx.testProbe.fishForMessage(ctxTimeout) {
        case _: SemanticallyFailedModification => true
        case _ => false
      }
      ctx.testProbe.expectNoMessage(300.millis)
      getHistory.bestFullBlockIdOpt shouldBe Some(genesis.id)
      getHistory.isSemanticallyValid(invalidBlock.header.id) shouldBe ModifierSemanticValidity.Invalid
    }
  }
}
