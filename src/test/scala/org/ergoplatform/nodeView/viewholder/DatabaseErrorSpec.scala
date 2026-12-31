package org.ergoplatform.nodeView.viewholder

import akka.actor.CoordinatedShutdown
import akka.testkit.TestProbe
import org.ergoplatform.ErgoApp.InternalShutdown
import org.ergoplatform.consensus.ModifierSemanticValidity
import org.ergoplatform.core.{idToBytes, idToVersion}
import org.ergoplatform.modifiers.ErgoFullBlock
import org.ergoplatform.network.ErgoNodeViewSynchronizerMessages.SemanticallyFailedModification
import org.ergoplatform.nodeView.ErgoNodeViewHolder.ReceivableMessages.ModifiersFromRemote
import org.ergoplatform.nodeView.LocallyGeneratedModifier
import org.ergoplatform.nodeView.wallet.ErgoWalletActorMessages.CloseWallet
import org.ergoplatform.nodeView.history.ErgoHistory
import org.ergoplatform.nodeView.state.{ErgoStateReader, StateType, UtxoState}
import org.ergoplatform.nodeView.state.wrapped.WrappedUtxoState
import org.ergoplatform.settings.CheckpointSettings
import org.ergoplatform.utils.fixtures.NodeViewFixture
import org.ergoplatform.utils.{ErgoCorePropertyTest, NodeViewTestConfig, NodeViewTestOps}
import org.iq80.leveldb.{DB, DBException}
import scorex.db.{LDBVersionedStore, StoreRegistry}
import scorex.crypto.authds.ADKey
import scorex.crypto.authds.avltree.batch.Lookup
import scorex.util.bytesToId

/**
  * Breaks database of the state of a running node, then sends blocks to it
  */
class DatabaseErrorSpec extends ErgoCorePropertyTest with NodeViewTestOps {
  import org.ergoplatform.utils.ErgoCoreTestConstants._
  import org.ergoplatform.utils.generators.ValidBlocksGenerators._

  // key of the state tree root, see VersionedLDBAVLStorage
  private val rootKey: Array[Byte] = Array.fill(32)(123: Byte)

  private def isRoot(key: Array[Byte]): Boolean = java.util.Arrays.equals(key, rootKey)

  // state context is read before the block is being applied
  private def isContext(key: Array[Byte]): Boolean = java.util.Arrays.equals(key, ErgoStateReader.ContextKey)

  /**
    * Replaces database of the state with a failing one, as a database with damaged files is
    * @param once - whether only the first of the reads to fail fails, or all of them
    * @param missing - whether nothing is found on a read to fail, instead of an error
    * @param toFail - keys to fail reads of
    */
  private def breakDatabase(store: LDBVersionedStore, once: Boolean, missing: Boolean)
                           (toFail: Array[Byte] => Boolean): Unit = {
    val field = classOf[LDBVersionedStore].getDeclaredField("db")
    field.setAccessible(true)
    val registry = StoreRegistry(null)
    @volatile var failed = false
    val broken = new registry.RegisteredDB(field.get(store).asInstanceOf[DB], null) {
      override def get(key: Array[Byte]): Array[Byte] = {
        if (toFail(key) && !(once && failed)) {
          failed = true
          if (missing) null else throw new DBException("Corruption: bad entry in block")
        } else {
          super.get(key)
        }
      }
    }
    field.set(store, broken)
  }

  /**
    * @param prepareState - run on the state before its database is broken
    * @param blocksToSend - makes blocks to send from the last blocks of the chain and its state
    * @param toFail - keys to fail reads of, for the blocks sent
    * @param invalid - whether the first of the blocks sent is invalid. Otherwise, all of them are valid
    * @param local - whether the blocks are sent as locally generated ones
    * @param applied - how many of the blocks sent are in the best chain once the node is started again
    */
  private def check(checkpoint: Option[CheckpointSettings] = None,
                    once: Boolean = false,
                    missing: Boolean = false,
                    prepareState: UtxoState => Unit = _ => (),
                    blocksToSend: (Vector[ErgoFullBlock], WrappedUtxoState) => Seq[ErgoFullBlock] = nextBlocks,
                    invalid: Boolean = false,
                    local: Boolean = false,
                    applied: Int = 1)
                   (toFail: Seq[ErgoFullBlock] => Array[Byte] => Boolean): Unit = {
    val config = NodeViewTestConfig(StateType.Utxo, verifyTransactions = true, popowBootstrap = false).toSettings
    val settings = config.copy(nodeSettings = config.nodeSettings.copy(checkpoint = checkpoint))
    NodeViewFixture(settings, parameters).apply { fixture =>
      import fixture._

      val (us, bh) = createUtxoState(fixture.settings)
      var wus = WrappedUtxoState(us, bh, fixture.settings)
      val chain = (1 to 11).foldLeft(Vector.empty[ErgoFullBlock]) { case (acc, _) =>
        val block = validFullBlock(acc.lastOption, wus)
        wus = wus.applyModifier(block, None)(_ => ()).get
        acc :+ block
      }
      val blocks = blocksToSend(chain, wus)
      us.closeStorage()
      chain.foreach(b => applyBlock(b) shouldBe 'success)

      // on a restart, the state tree is to be read from the database
      val firstWallet = new TestProbe(actorSystem)
      val firstWalletActor = getCurrentView.vault.walletActor
      firstWallet.watch(firstWalletActor)
      stopNodeViewHolder()
      // wallets of all the node view holders started share a database, so the previous one is closed first
      firstWalletActor ! CloseWallet
      firstWallet.expectTerminated(firstWalletActor)
      startNodeViewHolder()
      getHistory.bestFullBlockIdOpt shouldBe Some(chain.last.id)
      val walletProbe = new TestProbe(actorSystem)
      val walletActor = getCurrentView.vault.walletActor
      walletProbe.watch(walletActor)
      val state = getCurrentState.asInstanceOf[UtxoState]
      prepareState(state)
      breakDatabase(state.store, once, missing)(toFail(blocks))

      val shutdown = CoordinatedShutdown(actorSystem)
      shutdown.shutdownReason() shouldBe None
      val deathProbe = new TestProbe(actorSystem)
      deathProbe.watch(nodeViewHolderRef)
      val failureProbe = new TestProbe(actorSystem)
      actorSystem.eventStream.subscribe(failureProbe.ref, classOf[SemanticallyFailedModification])

      if (local) {
        blocks.flatMap(_.toSeq).foreach(section => nodeViewHolderRef ! LocallyGeneratedModifier(section))
      } else {
        nodeViewHolderRef ! ModifiersFromRemote(blocks.map(_.header))
        nodeViewHolderRef ! ModifiersFromRemote(blocks.flatMap(_.blockSections))
      }

      deathProbe.expectTerminated(nodeViewHolderRef)
      walletProbe.expectTerminated(walletActor)
      shutdown.shutdownReason() shouldBe Some(InternalShutdown)
      if (invalid) {
        failureProbe.expectMsgType[SemanticallyFailedModification].modifierId shouldBe blocks.head.id
      }
      failureProbe.expectNoMessage()
      val stoppedHistory = ErgoHistory.readOrGenerate(fixture.settings)(null)
      try {
        if (invalid) {
          // an invalid block on top of the best chain is removed when history is opened, along with its status
          stoppedHistory.bestFullBlockIdOpt shouldBe Some(chain.last.id)
        } else {
          stoppedHistory.contains(blocks.head.id) shouldBe true
          blocks.foreach(b => stoppedHistory.isSemanticallyValid(b.id) should not be ModifierSemanticValidity.Invalid)
        }
      } finally {
        stoppedHistory.closeStorage()
      }

      // the node starts with a working database, and valid blocks are applied
      startNodeViewHolder()
      val best = (chain.last +: blocks).drop(applied).head
      getHistory.bestFullBlockIdOpt shouldBe Some(best.id)
      getCurrentState.version shouldBe idToVersion(best.id)
      getCurrentState.rootDigest shouldBe best.header.stateRoot
    }
  }

  private def extend(chain: Vector[ErgoFullBlock], state: WrappedUtxoState): Seq[ErgoFullBlock] = {
    val first = validFullBlock(chain.lastOption, state)
    Seq(first, validFullBlock(Some(first), state.applyModifier(first, None)(_ => ()).get))
  }

  private def nextBlocks(chain: Vector[ErgoFullBlock], state: WrappedUtxoState): Seq[ErgoFullBlock] =
    extend(chain, state)

  // two blocks on top of the block before the last one
  private def betterFork(chain: Vector[ErgoFullBlock], state: WrappedUtxoState): Seq[ErgoFullBlock] =
    extend(chain.init, state.rollbackTo(idToVersion(chain.init.last.id)).get)

  private def invalidBlock(chain: Vector[ErgoFullBlock], state: WrappedUtxoState): Seq[ErgoFullBlock] = {
    val block = validFullBlock(chain.lastOption, state)
    val header = block.header.copy(stateRoot = chain.last.header.stateRoot)
    Seq(ErgoFullBlock(header, block.blockTransactions.copy(headerId = header.id),
      block.extension.copy(headerId = header.id), block.adProofs.map(_.copy(headerId = header.id))))
  }

  private val emptyCheckpoint = CheckpointSettings(1000, bytesToId(Array.fill(32)(0: Byte)))

  property("node stops and does not invalidate a block if a box can not be read from the database") {
    check(once = true)(_ => key => !isContext(key))
  }

  property("node stops and does not invalidate a locally generated block on a database error") {
    check(once = true, local = true)(_ => key => !isContext(key))
  }

  property("node stops and does not invalidate a block if a state tree node can not be read from the database") {
    // no transaction validation before the checkpoint, so the state tree is read first when it is being updated
    check(checkpoint = Some(emptyCheckpoint), once = true)(_ => key => !isContext(key))
  }

  property("node stops and does not invalidate a block if state update and then rollback fail in the database") {
    // the root is read when an update is being written, and on a rollback
    check()(_ => isRoot)
  }

  property("node stops and does not invalidate a block if state context can not be read from the database") {
    check()(_ => isContext)
  }

  property("node stops and does not invalidate a block if rollback before proof regeneration fails in the database") {
    // a lookup not followed by proof generation gets into the proof of the next block, so it is generated twice
    def wasteTree(state: UtxoState): Unit =
      state.persistentProver.performOneOperation(Lookup(ADKey @@ Array.fill(32)(1: Byte))) shouldBe 'success

    check(prepareState = wasteTree, once = true) { blocks =>
      val written = idToBytes(blocks.head.id)
      @volatile var isWritten = false
      key => {
        // the first read after the update is of the block version, and the root is read on the rollback after it
        isWritten = isWritten || java.util.Arrays.equals(key, written)
        isWritten && isRoot(key)
      }
    }
  }

  property("node stops and does not invalidate a block if data just written is not found in the database") {
    check(missing = true)(blocks => key => java.util.Arrays.equals(key, idToBytes(blocks.head.id)))
  }

  property("node stops and does not invalidate blocks of a better fork on a database error") {
    // the first block of the fork is applied, the second one is not
    check(blocksToSend = betterFork, applied = 2) { blocks =>
      val second = idToBytes(blocks(1).id)
      key => java.util.Arrays.equals(key, second)
    }
  }

  property("node invalidates an invalid block and stops if its changes can not be rolled back") {
    check(blocksToSend = invalidBlock, invalid = true, applied = 0)(_ => isRoot)
  }

}
