package org.ergoplatform.nodeView.viewholder

import org.ergoplatform.modifiers.history.{BlockTransactions, BlockTransactionsSerializer}
import org.ergoplatform.modifiers.history.header.Header
import org.ergoplatform.modifiers.mempool.{ErgoTransaction, UnsignedErgoTransaction}
import org.ergoplatform.modifiers.ErgoFullBlock
import org.ergoplatform.nodeView.state.wrapped.WrappedUtxoState
import org.ergoplatform.settings.Algos
import org.ergoplatform.settings.Constants.TrueTree
import org.ergoplatform.utils.generators.ErgoNodeTransactionGenerators._
import org.ergoplatform.utils.generators.ValidBlocksGenerators._
import org.scalatest.matchers.should.Matchers
import scorex.crypto.authds.ADKey
import sigma.ast.ErgoTree
import sigma.interpreter.ProverResult

trait BlockTransactionsFixtures extends Matchers {
  import org.ergoplatform.utils.ErgoCoreTestConstants._

  def fundingBlock(parent: ErgoFullBlock,
                   state: WrappedUtxoState): (ErgoFullBlock, WrappedUtxoState) = {
    val p2pkTree = ErgoTree.fromSigmaBoolean(defaultMinerPk)
    val boxes = state.takeBoxes(1000).filter(_.ergoTree == TrueTree).take(2).toIndexedSeq
    boxes should have size 2
    val fundingTransaction = validTransactionFromBoxes(
      boxes,
      outputsProposition = p2pkTree,
      stateCtxOpt = Some(state.stateContext)
    )
    val block = validFullBlock(Some(parent), state, Seq(fundingTransaction))
    block -> state.applyModifier(block)(_ => ()).get
  }

  def signedTwoInputTransaction(state: WrappedUtxoState): ErgoTransaction = {
    val provenTrees = defaultProver.hdKeys.map(key => ErgoTree.fromSigmaBoolean(key.publicImage))
    val boxes = state.takeBoxes(1000).filter(box => provenTrees.contains(box.ergoTree)).take(2).toIndexedSeq
    boxes should have size 2
    val unsigned = UnsignedErgoTransaction(
      boxes.map(box => org.ergoplatform.Input(box.id, emptyProverResult)),
      IndexedSeq.empty,
      boxes.map(box => new org.ergoplatform.ErgoBoxCandidate(
        box.value,
        box.ergoTree,
        boxes.map(_.creationHeight).max,
        box.additionalTokens,
        box.additionalRegisters
      ))
    )
    val signed = defaultProver.sign(unsigned, boxes, IndexedSeq.empty, state.stateContext).get
    val transaction = ErgoTransaction(signed)
    transaction.inputs.foreach(_.spendingProof.proof.length should be > 1)
    transaction
  }

  def moveProofBoundary(transaction: ErgoTransaction): ErgoTransaction = {
    val firstProof = transaction.inputs(0).spendingProof.proof
    val secondProof = transaction.inputs(1).spendingProof.proof
    val first = transaction.inputs(0)
    val second = transaction.inputs(1)
    val alteredFirst = first.copy(spendingProof = ProverResult(firstProof.dropRight(1), first.spendingProof.extension))
    val alteredSecond = second.copy(spendingProof = ProverResult(firstProof.last +: secondProof, second.spendingProof.extension))
    transaction.copy(inputs = IndexedSeq(alteredFirst, alteredSecond) ++ transaction.inputs.drop(2), sizeOpt = None)
  }

  def alternativeProofBlock(parent: ErgoFullBlock,
                            state: WrappedUtxoState): (ErgoFullBlock, ErgoFullBlock) = {
    val transaction = signedTwoInputTransaction(state)
    val altered = moveProofBoundary(transaction)
    val block = validFullBlock(Some(parent), state, Seq(transaction))
    val alteredTransactions = block.blockTransactions.copy(txs = Seq(altered), sizeOpt = None)
    val parsedAltered = BlockTransactionsSerializer.parseBytes(alteredTransactions.bytes)

    altered.id shouldBe transaction.id
    altered.witnessSerializedId shouldEqual transaction.witnessSerializedId
    BlockTransactions.transactionsRoot(Seq(altered), Header.Interpreter60Version) shouldEqual
      BlockTransactions.transactionsRoot(Seq(transaction), Header.Interpreter60Version)
    parsedAltered.id shouldBe block.header.transactionsId
    parsedAltered.bytes should not equal block.blockTransactions.bytes

    block -> block.copy(blockTransactions = parsedAltered)
  }

  def invalidSingleInputBlock(parent: ErgoFullBlock,
                              state: WrappedUtxoState): ErgoFullBlock = {
    val box = state.takeBoxes(1000).find(_.ergoTree == TrueTree).get
    val transaction = validTransactionFromBoxes(IndexedSeq(box), stateCtxOpt = Some(state.stateContext))
    transaction.inputs should have size 1
    transaction.inputs.head.spendingProof.proof shouldBe empty
    val block = validFullBlock(Some(parent), state, Seq(transaction))
    val unknownInput = transaction.inputs.head.copy(boxId = ADKey !@@ Algos.hash("unknown input"))
    val invalidTransaction = transaction.copy(inputs = IndexedSeq(unknownInput))
    val invalidTransactions = block.blockTransactions.copy(txs = Seq(invalidTransaction), sizeOpt = None)
    val invalidHeader = block.header.copy(transactionsRoot = invalidTransactions.digest)
    val invalidSections = invalidTransactions.copy(headerId = invalidHeader.id)
    val invalidExtension = block.extension.copy(headerId = invalidHeader.id)
    val invalidProofs = block.adProofs.map(_.copy(headerId = invalidHeader.id))
    ErgoFullBlock(invalidHeader, invalidSections, invalidExtension, invalidProofs)
  }
}
