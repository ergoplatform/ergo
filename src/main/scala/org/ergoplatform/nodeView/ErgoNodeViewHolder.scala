package org.ergoplatform.nodeView

import akka.actor.SupervisorStrategy.Escalate
import akka.actor.{Actor, ActorRef, ActorSystem, OneForOneStrategy, Props}
import org.ergoplatform.{CriticalSystemException, ErgoApp}
import org.ergoplatform.consensus.ProgressInfo
import org.ergoplatform.core._
import org.ergoplatform.modifiers.history.header.Header
import org.ergoplatform.modifiers.history.{ADProofs, BlockTransactions, HistoryModifierSerializer}
import org.ergoplatform.modifiers.mempool.{ErgoTransaction, UnconfirmedTransaction}
import org.ergoplatform.modifiers.transaction.TooHighCostError
import org.ergoplatform.modifiers.{BlockSection, ErgoFullBlock, NetworkObjectTypeId, TransactionsCarryingBlockSection}
import org.ergoplatform.network.ErgoNodeViewSynchronizerMessages._
import org.ergoplatform.nodeView.ErgoNodeViewHolder.{BlockAppliedTransactions, CurrentView, DownloadRequest}
import org.ergoplatform.nodeView.ErgoNodeViewHolder.ReceivableMessages._
import org.ergoplatform.nodeView.history.ErgoHistory
import org.ergoplatform.nodeView.mempool.ErgoMemPool
import org.ergoplatform.nodeView.mempool.ErgoMemPoolUtils.ProcessingOutcome
import org.ergoplatform.nodeView.state._
import org.ergoplatform.nodeView.wallet.ErgoWallet
import org.ergoplatform.settings.{Algos, Constants, ErgoSettings, NetworkType, ScorexSettings}
import org.ergoplatform.utils.{LoggingUtil, ScorexEncoding}
import org.ergoplatform.validation.{MalformedModifierError, RecoverableModifierError}
import org.ergoplatform.wallet.utils.FileUtils
import scorex.util.{ModifierId, ScorexLogging, bytesToId}
import spire.syntax.all.cfor

import java.io.File
import java.util.UUID
import org.ergoplatform.modifiers.history.extension.Extension

import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.{Failure, Success, Try}
import scala.util.control.NonFatal

/**
  * Composite local view of the node
  *
  * Contains instances for History, ErgoState, Vault, MemoryPool.
  * The instances are read-only for external world.
  * Updates of the composite view instances are to be performed atomically.
  *
  */
abstract class ErgoNodeViewHolder[State <: ErgoState[State]](settings: ErgoSettings)
  extends Actor with ScorexLogging with ScorexEncoding with FileUtils {

  private implicit lazy val actorSystem: ActorSystem = context.system

  type NodeView = (ErgoHistory, State, ErgoWallet, ErgoMemPool)

  case class UpdateInformation(history: ErgoHistory,
                               state: State,
                               failedMod: Option[BlockSection],
                               alternativeProgressInfo: Option[ProgressInfo[BlockSection]],
                               suffix: IndexedSeq[BlockSection])

  val scorexSettings: ScorexSettings = settings.scorexSettings

  /**
    * Cache for modifiers. If modifiers are coming out-of-order, they are to be stored in this cache.
    */
  private val headersCache = new ErgoModifiersCache(8192)

  private val modifiersCache = new ErgoModifiersCache(384)

  private[nodeView] val blockTransactionsRecoveryAttempts = mutable.Map.empty[ModifierId, Int]
  private[nodeView] val deferredBlockTransactions = mutable.Set.empty[ModifierId]
  private val MaxBlockTransactionsRecoveryAttempts = 3

  /**
    * The main data structure a node software is taking care about, a node view consists
    * of four elements to be updated atomically: history (log of persistent modifiers),
    * state (result of log's modifiers application to pre-historical(genesis) state,
    * user-specific information stored in vault (it could be e.g. a wallet), and a memory pool.
    */
  private var nodeView: NodeView = try {
    restoreState().getOrElse(genesisState)
  } catch {
    case NonFatal(ex) =>
      log.error("Failed to initialize node view, shutting down the node. " +
        "Follow the recovery steps logged above, if any; " +
        "otherwise check the error before removing any data", ex)
      // Rethrowing stops the Holder; coordinated shutdown also stops the rest of the node.
      ErgoApp.shutdownSystem()(context.system)
      throw ex
  }

  // Readers share mutable storage. Invalidate in-flight checks before mutation,
  // including attempts which fail or roll back to the same state version.
  private var stateRevision: UUID = UUID.randomUUID()

  /** Tracking last modifier and header & block heights in time, being periodically checked for possible stuck */
  private var chainProgress: Option[ChainProgress] = None

  protected def history(): ErgoHistory = nodeView._1

  protected def minimalState(): State = nodeView._2

  protected def vault(): ErgoWallet = nodeView._3

  protected def memoryPool(): ErgoMemPool = nodeView._4

  override val supervisorStrategy: OneForOneStrategy =
    OneForOneStrategy() {
      case e: Throwable =>
        log.error(s"NodeViewHolder failed, killing whole application ...", e)
        Escalate
    }

  override def postStop(): Unit = {
    log.warn("Stopping ErgoNodeViewHolder")
    history().closeStorage()
    minimalState().closeStorage()
  }

  /**
    * Update NodeView with new components and notify subscribers of changed components
    *
    * @param updatedHistory
    * @param updatedState
    * @param updatedVault
    * @param updatedMempool
    */
  protected def updateNodeView(updatedHistory: Option[ErgoHistory] = None,
                               updatedState: Option[State] = None,
                               updatedVault: Option[ErgoWallet] = None,
                               updatedMempool: Option[ErgoMemPool] = None): Unit = {
    val newNodeView = (updatedHistory.getOrElse(history()),
      updatedState.getOrElse(minimalState()),
      updatedVault.getOrElse(vault()),
      updatedMempool.getOrElse(memoryPool()))
    if (updatedHistory.nonEmpty) {
      context.system.eventStream.publish(ChangedHistory(newNodeView._1.getReader))
    }
    if (updatedState.nonEmpty) {
      context.system.eventStream.publish(ChangedState(newNodeView._2.getReader))
    }
    if (updatedVault.nonEmpty) {
      context.system.eventStream.publish(ChangedVault(newNodeView._3.getReader))
    }
    if (updatedMempool.nonEmpty) {
      context.system.eventStream.publish(ChangedMempool(newNodeView._4.getReader))
    }
    nodeView = newNodeView
  }

  protected def extractTransactions(mod: BlockSection): Seq[ErgoTransaction] = mod match {
    case tcm: TransactionsCarryingBlockSection => tcm.transactions
    case _ => Seq.empty
  }


  private def requestDownloads(pi: ProgressInfo[BlockSection]): Unit = {
    //TODO: actually, pi.toDownload contains only 1 modifierid per type,
    //TODO: see the only case where toDownload is not empty during ProgressInfo construction
    //TODO: so the code below can be optimized
    val toDownload = mutable.Map[NetworkObjectTypeId.Value, Seq[ModifierId]]()
    pi.toDownload.foreach { case (tid, mid) =>
      toDownload.put(tid, toDownload.getOrElse(tid, Seq()) :+ mid)
    }
    context.system.eventStream.publish(DownloadRequest(toDownload.toMap))
  }


  private def trimChainSuffix(suffix: IndexedSeq[BlockSection],
                              rollbackPoint: ModifierId): IndexedSeq[BlockSection] = {
    val idx = suffix.indexWhere(_.id == rollbackPoint)
    if (idx == -1) IndexedSeq.empty else suffix.drop(idx)
  }

  /**

  Assume that history knows the following blocktree:

           G
          / \
         *   G
        /     \
       *       G

    where path with G-s is about canonical chain (G means semantically valid modifier), path with * is sidechain (* means
    that semantic validity is unknown). New modifier is coming to the sidechain, it sends rollback to the root +
    application of the sidechain to the state. Assume that state is finding that some modifier in the sidechain is
    incorrect:

           G
          / \
         G   G
        /     \
       B       G
      /
    *

  In this case history should be informed about the bad modifier and it should retarget state

    //todo: improve the comment below

    We assume that we apply modifiers sequentially (on a single modifier coming from the network or generated locally),
    and in case of failed application of some modifier in a progressInfo, rollback point in an alternative should be not
    earlier than a rollback point of an initial progressInfo.
    **/

  @tailrec
  protected final def updateState(history: ErgoHistory,
                                  state: State,
                                  progressInfo: ProgressInfo[BlockSection],
                                  suffixApplied: IndexedSeq[BlockSection],
                                  local: Boolean = false): (ErgoHistory, Try[State], Seq[BlockSection]) = {
    stateRevision = UUID.randomUUID()
    requestDownloads(progressInfo)

    val (stateToApplyTry: Try[State], suffixTrimmed: IndexedSeq[BlockSection]) = if (progressInfo.chainSwitchingNeeded) {
      @SuppressWarnings(Array("org.wartremover.warts.OptionPartial"))
      val branchingPoint = progressInfo.branchPoint.get //todo: .get
      if (state.version != branchingPoint) {
        state.rollbackTo(idToVersion(branchingPoint)) -> trimChainSuffix(suffixApplied, branchingPoint)
      } else Success(state) -> IndexedSeq.empty
    } else Success(state) -> suffixApplied

    stateToApplyTry match {
      case Success(stateToApply) =>
        applyState(history, stateToApply, suffixTrimmed, progressInfo, local) match {
          case Success(stateUpdateInfo) =>
            stateUpdateInfo.failedMod match {
              case Some(_) =>
                @SuppressWarnings(Array("org.wartremover.warts.OptionPartial"))
                val alternativeProgressInfo = stateUpdateInfo.alternativeProgressInfo.get
                updateState(stateUpdateInfo.history, stateUpdateInfo.state, alternativeProgressInfo, stateUpdateInfo.suffix, local)
              case None =>
                (stateUpdateInfo.history, Success(stateUpdateInfo.state), stateUpdateInfo.suffix)
            }
          case Failure(ex) =>
            (history, Failure(ex), suffixTrimmed)
        }
      case Failure(e) =>
        val branchPoint = progressInfo.branchPoint.fold("none")(Algos.encode)
        log.error(
          s"Rollback to branch point $branchPoint failed, shutting down the node. " +
            "A restart may recover a digest node or a transient I/O error; " +
            "otherwise check the error before resyncing from genesis manually",
          e
        )
        context.system.eventStream.publish(RollbackFailed)
        ErgoApp.shutdownSystem()(context.system)
        context.stop(self)
        throw new Exception(e)
    }
  }

  private def applyState(history: ErgoHistory,
                         stateToApply: State,
                         suffixTrimmed: IndexedSeq[BlockSection],
                         progressInfo: ProgressInfo[BlockSection],
                         local: Boolean): Try[UpdateInformation] = {
    val updateInfoSample = UpdateInformation(history, stateToApply, None, None, suffixTrimmed)
    progressInfo.toApply.foldLeft[Try[UpdateInformation]](Success(updateInfoSample)) {
      case (f@Failure(ex), _) =>
        log.error("Reporting modifier failed", ex)
        f
      case (success@Success(updateInfo), modToApply) =>
        if (updateInfo.failedMod.isEmpty) {
          applyModifierAndReport(updateInfo, modToApply, history, progressInfo, suffixTrimmed, local)
        } else {
          success
        }
    }
  }

  /** Applies one modifier to state and reports success or failure. */
  private[nodeView] def applyModifierAndReport(updateInfo: UpdateInformation,
                                               modToApply: BlockSection,
                                               history: ErgoHistory,
                                               progressInfo: ProgressInfo[BlockSection],
                                               suffixTrimmed: IndexedSeq[BlockSection],
                                               local: Boolean): Try[UpdateInformation] = {
    val chainTipOpt = history.estimatedTip()
    // todo: make cleaner ADProofs dump instead of pmodModify , see https://github.com/ergoplatform/ergo/issues/2413
    updateInfo.state.applyModifier(modToApply, chainTipOpt)(lm => pmodModify(lm.pmod, local = true)) match {
      case Success(stateAfterApply) =>
        reportModifierApplied(updateInfo, modToApply, stateAfterApply, history, local)
      case Failure(e) =>
        reportModifierFailure(updateInfo, modToApply, e, history, progressInfo, suffixTrimmed, local)
    }
  }

  /** Marks a successfully applied modifier valid and publishes full-block application events. */
  private[nodeView] def reportModifierApplied(updateInfo: UpdateInformation,
                                              modToApply: BlockSection,
                                              stateAfterApply: State,
                                              history: ErgoHistory,
                                              local: Boolean): Try[UpdateInformation] = {
    history.reportModifierIsValid(modToApply).map { newHis =>
      modToApply match {
        case fullBlock: ErgoFullBlock => publishFullBlockApplied(fullBlock, local)
        case _ =>
      }
      UpdateInformation(newHis, stateAfterApply, None, None, updateInfo.suffix :+ modToApply)
    }
  }

  /** Clears full-block recovery metadata and publishes local or remote application events. */
  private[nodeView] def publishFullBlockApplied(fullBlock: ErgoFullBlock, local: Boolean): Unit = {
    blockTransactionsRecoveryAttempts.remove(fullBlock.header.transactionsId)
    if (deferredBlockTransactions.remove(fullBlock.header.transactionsId)) {
      context.system.eventStream.publish(SyntacticallySuccessfulModifier(
        BlockTransactions.modifierTypeId,
        fullBlock.header.transactionsId
      ))
    }
    val txIds = fullBlock.blockTransactions.transactions.map(_.id)
    val event = if (local) {
      LocalBlockApplied(fullBlock.header, txIds)
    } else {
      RemoteBlockApplied(fullBlock.header, txIds)
    }
    context.system.eventStream.publish(event)
  }

  /** Chooses bounded transaction-section recovery or final invalidation for a failed modifier. */
  private[nodeView] def reportModifierFailure(updateInfo: UpdateInformation,
                                              modToApply: BlockSection,
                                              error: Throwable,
                                              history: ErgoHistory,
                                              progressInfo: ProgressInfo[BlockSection],
                                              suffixTrimmed: IndexedSeq[BlockSection],
                                              local: Boolean): Try[UpdateInformation] = {
    log.warn(s"Invalid modifier! Typeid: ${modToApply.modifierTypeId} id: ${modToApply.id} ", error)
    modToApply match {
      case fb: ErgoFullBlock
        if !local && blockTransactionsRecoveryAttempts.getOrElse(fb.header.transactionsId, 0) <
          MaxBlockTransactionsRecoveryAttempts =>
        recoverFullBlock(updateInfo, fb, error, history, progressInfo, suffixTrimmed)
      case _ =>
        invalidateModifier(updateInfo, modToApply, error, history, progressInfo, local)
    }
  }

  /** Removes a failed transaction section and prepares a same-ID recovery download. */
  private[nodeView] def recoverFullBlock(updateInfo: UpdateInformation,
                                         failedBlock: ErgoFullBlock,
                                         error: Throwable,
                                         history: ErgoHistory,
                                         progressInfo: ProgressInfo[BlockSection],
                                         suffixTrimmed: IndexedSeq[BlockSection]): Try[UpdateInformation] = {
    val transactionsId = failedBlock.header.transactionsId
    val attempts = blockTransactionsRecoveryAttempts.getOrElse(transactionsId, 0) + 1
    blockTransactionsRecoveryAttempts.update(transactionsId, attempts)
    deferredBlockTransactions.remove(transactionsId)
    val appliedInThisPass = updateInfo.suffix.length - suffixTrimmed.length
    val unappliedBlocks = progressInfo.toApply.drop(appliedInThisPass)
    val lastAppliedId = versionToId(updateInfo.state.version)
    history.recoverBlockTransactions(failedBlock, lastAppliedId, unappliedBlocks).map {
      case (newHis, newProgressInfo) =>
        context.system.eventStream.publish(RecoverableFailedModification(
          BlockTransactions.modifierTypeId,
          transactionsId,
          error
        ))
        UpdateInformation(newHis, updateInfo.state, Some(failedBlock), Some(newProgressInfo), updateInfo.suffix)
    }
  }

  /** Marks a failed modifier invalid and performs related event and mempool cleanup. */
  private[nodeView] def invalidateModifier(updateInfo: UpdateInformation,
                                           failedModifier: BlockSection,
                                           error: Throwable,
                                           history: ErgoHistory,
                                           progressInfo: ProgressInfo[BlockSection],
                                           local: Boolean): Try[UpdateInformation] = {
    failedModifier match {
      case fb: ErgoFullBlock =>
        blockTransactionsRecoveryAttempts.remove(fb.header.transactionsId)
        deferredBlockTransactions.remove(fb.header.transactionsId)
        if (!local) {
          context.system.eventStream.publish(SemanticallyFailedModification(
            BlockTransactions.modifierTypeId,
            fb.header.transactionsId,
            error
          ))
        }
      case _ =>
    }
    history.reportModifierIsInvalid(failedModifier, progressInfo).map { case (newHis, newProgressInfo) =>
      context.system.eventStream.publish(SemanticallyFailedModification(
        failedModifier.modifierTypeId,
        failedModifier.id,
        error
      ))
      ErgoNodeViewHolder.extractFailedTxId(error).foreach { txId =>
        log.warn(s"Removing transaction $txId which caused the block validation failure from the mempool")
        val updatedPool = memoryPool().invalidate(txId)
        updateNodeView(updatedMempool = Some(updatedPool))
        context.system.eventStream.publish(FailedOnRecheckTransaction(txId, new Exception("Became invalid")))
      }
      UpdateInformation(newHis, updateInfo.state, Some(failedModifier), Some(newProgressInfo), updateInfo.suffix)
    }
  }

  protected def txModify(unconfirmedTx: UnconfirmedTransaction): ProcessingOutcome = {
    val tx = unconfirmedTx.transaction
    val (newPool, processingOutcome) = memoryPool().process(unconfirmedTx, minimalState())
    processingOutcome match {
      case acc: ProcessingOutcome.Accepted =>
        log.debug(s"Unconfirmed transaction $tx added to the memory pool")
        val newVault = vault().scanOffchain(tx)
        updateNodeView(updatedVault = Some(newVault), updatedMempool = Some(newPool))
        context.system.eventStream.publish(SuccessfulTransaction(acc.tx))
      case i: ProcessingOutcome.Invalidated =>
        val e = i.e
        log.debug(s"Transaction $tx invalidated. Cause: ${e.getMessage}")
        updateNodeView(updatedMempool = Some(newPool))
        context.system.eventStream.publish(FailedTransaction(unconfirmedTx.withCost(i.cost), e))
      case dbl: ProcessingOutcome.DoubleSpendingLoser => // do nothing
        val winnerTxs = dbl.winnerTxIds
        log.debug(s"Transaction $tx declined, as other transactions $winnerTxs are paying more")
        context.system.eventStream.publish(DeclinedTransaction(unconfirmedTx.withCost(dbl.cost)))
      case dcl: ProcessingOutcome.Declined =>
        val e = dcl.e
        log.debug(s"Transaction $tx declined, reason: ${e.getMessage}")
        // Most declining paths return the pool unchanged, and for them this is a no-op. A path
        // that does record something about the declined transaction (such as caching its id)
        // returns a new pool, and that pool has to be installed or the record is lost.
        if (newPool ne memoryPool()) updateNodeView(updatedMempool = Some(newPool))
        context.system.eventStream.publish(DeclinedTransaction(unconfirmedTx.withCost(dcl.cost)))
    }
    processingOutcome
  }

  /**
    * signal to pull Utxo set snapshot from database and recreate UTXO set from it
    */
  def processStateSnapshot: Receive = {
    case InitStateFromSnapshot(height, blockId) =>
      if (!history().isUtxoSnapshotApplied) {
        stateRevision = UUID.randomUUID()
        val store = minimalState().store
        history().createPersistentProver(store, history(), height, blockId) match {
          case Success(pp) =>
            log.info(s"Restoring state from prover with digest ${pp.digest} reconstructed for height $height")
            history().onUtxoSnapshotApplied(height)
            val newState = new UtxoState(pp, version = VersionTag @@@ blockId, store, settings)
            updateNodeView(updatedState = Some(newState.asInstanceOf[State]))
          case Failure(t) =>
            log.error("UTXO set snapshot application failed: ", t)
        }
      } else {
        log.warn("InitStateFromSnapshot arrived when state already initialized")
      }
    // Process NiPoPoW proof, initialize history if enough proofs collected
    case ProcessNipopow(proof) =>
      if (history().isEmpty) {
        history().applyPopowProof(proof)
        if (!history().isEmpty) {
          // When UTXO set snapshot bootstrap is enabled, mark headers chain as synced right after
          // a trusted NiPoPoW proof is applied. This allows the node to start requesting UTXO set
          // snapshots immediately, instead of waiting for normal header sync to reach the tip.
          if (settings.nodeSettings.utxoSettings.utxoBootstrap) {
            history().setHeadersChainSynced()
          }
          updateNodeView(updatedHistory = Some(history()))
        }
      }
  }

  /**
    * Process new modifiers from remote.
    * Put all candidates to modifiersCache and then try to apply as much modifiers from cache as possible.
    * Clear cache if it's size exceeds size limit.
    * Publish `ModifiersProcessingResult` message with all just applied and removed from cache modifiers.
    */
  protected def processRemoteModifiers: Receive = {
    case ModifiersFromRemote(mods: Seq[BlockSection]@unchecked) =>
      @tailrec
      def applyFromCacheLoop(cache: ErgoModifiersCache): Unit = {
        val at0 = System.currentTimeMillis()
        cache.popCandidate(history()) match {
          case Some(mod) =>
            pmodModify(mod, local = false)
            val at = System.currentTimeMillis()
            log.debug(s"Modifier application time for ${mod.id}: ${at - at0}")
            applyFromCacheLoop(cache)
          case None =>
            ()
        }
      }

      mods.headOption match {
        case Some(h) if h.isInstanceOf[Header] => // modifiers are always of the same type
          val sorted = mods.sortBy(_.asInstanceOf[Header].height)

          if (sorted.head.asInstanceOf[Header].height == history().headersHeight + 1) {
            // we apply sorted headers while headers sequence is not broken
            var linkBroken = false

            cfor(0)(_ < sorted.length, _ + 1) { idx =>
              val header = sorted(idx).asInstanceOf[Header]
              if (!linkBroken && header.height == history().headersHeight + 1) {
                pmodModify(header, local = false)
              } else {
                if (!linkBroken) {
                  linkBroken = true
                }
                // put into cache headers not applied
                headersCache.put(header.id, header)
              }
            }
          } else {
            sorted.foreach(h => headersCache.put(h.id, h))
          }

          applyFromCacheLoop(headersCache)

          // Newly accepted headers may unblock sections received before their headers.
          applyFromCacheLoop(modifiersCache)

          val cleared = headersCache.cleanOverfull()
          val upd = BlockSectionsProcessingCacheUpdate(
            headersCache.size,
            modifiersCache.size,
            Header.modifierTypeId -> cleared.map(_.id)
          )
          context.system.eventStream.publish(upd)
          log.debug(s"Cache size after: ${headersCache.size}")

        case Some(head) =>
          mods.foreach(m => modifiersCache.put(m.id, m))

          log.debug(s"Cache size before: ${modifiersCache.size}")

          val at0 = System.currentTimeMillis()
          applyFromCacheLoop(modifiersCache)
          val at = System.currentTimeMillis()
          log.debug(s"Application time: ${at - at0}")

          val cleared = modifiersCache.cleanOverfull()
          // the cache holds sections of every type, so evicted ones are reported under their own type: the
          // synchronizer resets their delivery status by (id, type), and under another type they stay `Received`
          if (cleared.isEmpty) {
            context.system.eventStream.publish(
              BlockSectionsProcessingCacheUpdate(headersCache.size, modifiersCache.size, head.modifierTypeId -> Seq.empty)
            )
          } else {
            log.debug(s"Cleared from cache: ${modifiersCache.size} block sections")
            cleared.groupBy(_.modifierTypeId).foreach { case (typeId, sections) =>
              context.system.eventStream.publish(
                BlockSectionsProcessingCacheUpdate(headersCache.size, modifiersCache.size, typeId -> sections.map(_.id))
              )
            }
          }
          log.debug(s"Cache size after: ${modifiersCache.size}")
        case None =>
          log.debug("None path in processRemoteModifiers")
      }
  }

  /**
    * Performs mempool update after a block application, transactions
    * from rolled back block are to be returned to the pool, and transactions
    * included in applied block are to be removed.
    */
  protected def updateMemPool(blocksRemoved: Seq[BlockSection],
                              blocksApplied: Seq[BlockSection],
                              memPool: ErgoMemPool): ErgoMemPool = {
    val appliedTxs = blocksApplied.flatMap(extractTransactions)
    context.system.eventStream.publish(BlockAppliedTransactions(appliedTxs.map(_.id)))
    val rolledBackTxs = rolledBackTransactions(blocksRemoved, appliedTxs).map(tx => UnconfirmedTransaction(tx, None))
    memPool.removeWithDoubleSpends(appliedTxs).put(rolledBackTxs)
  }

  /**
    * Transactions of the rolled-back blocks that the applied blocks do not include: `updateMemPool` returns these
    * to the pool.
    */
  private def rolledBackTransactions(blocksRemoved: Seq[BlockSection],
                                     appliedTxs: Seq[ErgoTransaction]): Seq[ErgoTransaction] = {
    blocksRemoved
      .flatMap(extractTransactions)
      .filter(tx => !appliedTxs.exists(_.id == tx.id))
  }

  /**
    * Hard-coded initial view all the honest nodes in a network are making progress from.
    */
  protected def genesisState: (ErgoHistory, State, ErgoWallet, ErgoMemPool) = {

    val state = recreatedState()

    val history = ErgoHistory.readOrGenerate(settings)

    val wallet = ErgoWallet.readOrGenerate(history.getReader, settings, settings.launchParameters)

    val memPool = ErgoMemPool.empty(settings)

    (history, state, wallet, memPool)
  }

  /**
    * Restore a local view during a node startup. If no any stored view found
    * (e.g. if it is a first launch of a node) None is to be returned
    */
  @SuppressWarnings(Array("AsInstanceOf"))
  def restoreState(): Option[NodeView] = if (ErgoHistory.historyDir(settings).listFiles().isEmpty) {
    None
  } else {
    val history = ErgoHistory.readOrGenerate(settings)
    log.info("History database read")
    val memPool = ErgoMemPool.empty(settings)
    val storedState = Try(ErgoState.readOrGenerate(settings).asInstanceOf[State])
    val consistentState = storedState.flatMap(state => Try(restoreConsistentState(state, history)).flatten)
    consistentState match {
      case Success(state) =>
        log.info(s"State database read, state synchronized")
        val wallet = ErgoWallet.readOrGenerate(
          history.getReader,
          settings,
          state.parameters)
        log.info("Wallet database read")
        Some((history, state, wallet, memPool))
      case Failure(ex) =>
        Try(history.closeStorage()).failed.foreach { closeError =>
          if (closeError ne ex) ex.addSuppressed(closeError)
        }
        storedState.toOption.foreach { state =>
          Try(state.closeStorage()).failed.foreach { closeError =>
            if (closeError ne ex) ex.addSuppressed(closeError)
          }
        }
        throw ex
    }
  }

  //todo: update state in async way?

  /**
    * Remote and local persistent modifiers need to be appended to history, applied to state
    * which also needs to be git propagated to mempool and wallet
    *
    * @param pmod  Remote or local persistent modifier
    * @param local whether the modifier was generated locally or not
    */
  protected def pmodModify(pmod: BlockSection, local: Boolean): Unit = {
    if (!history().contains(pmod.id)) { // todo: .contains reads modifier pmod fully here if in db

      // if ADProofs block section generated locally, just dump it into the database
      if (pmod.modifierTypeId == ADProofs.modifierTypeId && local && settings.networkType == NetworkType.MainNet) {
        val bytes = HistoryModifierSerializer.toBytes(pmod) //todo: extra allocation here, eliminate
        history().dumpToDb(pmod.serializedId, bytes) match {
          case Success(_) =>
            context.system.eventStream.publish(SyntacticallySuccessfulModifier(pmod.modifierTypeId, pmod.id))
          case Failure(e) if NonFatal(e) =>
            log.error(s"Could not persist locally generated ADProof ${pmod.encodedId}", e)
            context.system.eventStream.publish(RecoverableFailedModification(pmod.modifierTypeId, pmod.id, e))
          case Failure(e) =>
            log.error(s"Fatal error while persisting locally generated ADProof ${pmod.encodedId}", e)
            ErgoApp.shutdownSystem()(context.system)
            throw e
        }
      } else {

        log.info(s"Apply modifier ${pmod.encodedId} of type ${pmod.modifierTypeId} to nodeViewHolder")

        history().append(pmod) match {
          case Success((historyBeforeStUpdate, progressInfo)) =>
            log.debug(s"Going to apply modifications to the state: $progressInfo , to apply: ")
            if (pmod.modifierTypeId == BlockTransactions.modifierTypeId && progressInfo.toApply.nonEmpty) {
              deferredBlockTransactions += pmod.id
            } else {
              context.system.eventStream.publish(SyntacticallySuccessfulModifier(pmod.modifierTypeId, pmod.id))
            }

            if (progressInfo.toApply.nonEmpty) {
              val (newHistory, newStateTry, blocksApplied) =
                updateState(historyBeforeStUpdate, minimalState(), progressInfo, IndexedSeq.empty, local)

              newStateTry match {
                case Success(newMinState) =>

                  // we assume that wallet scan may be started if fullblocks-chain is no more
                  // than 20 blocks behind headers-chain
                  val almostSyncedGap = 20

                  val headersHeight = newHistory.headersHeight
                  val fullBlockHeight = newHistory.fullBlockHeight
                  val almostSynced = (headersHeight - fullBlockHeight) < almostSyncedGap

                  // A chain switch returns the rolled-back transactions to the pool however far behind the headers
                  // it is, if the node holds the UTXO set (at full sync the rebroadcast checks their inputs against
                  // the UTXO set before announcing them). A digest-mode node never rechecks or rebroadcasts its pool,
                  // so there a switch taken 20 or more blocks behind still drops them.
                  val returnRolledBack = almostSynced ||
                    (progressInfo.chainSwitchingNeeded && settings.nodeSettings.stateType.holdsUtxoSet)
                  val newMemPool = if (returnRolledBack) {
                    updateMemPool(progressInfo.toRemove, blocksApplied, memoryPool())
                  } else {
                    memoryPool()
                  }

                  if (progressInfo.chainSwitchingNeeded) {
                    val returned = if (returnRolledBack) {
                      rolledBackTransactions(progressInfo.toRemove, blocksApplied.flatMap(extractTransactions)).size
                    } else {
                      0
                    }
                    val notReturnedNote = if (returnRolledBack) "" else " (digest mode, 20 or more blocks behind)"
                    log.info(s"Chain switch: gap between headers and full blocks ${headersHeight - fullBlockHeight}, " +
                      s"blocks removed ${progressInfo.toRemove.size}, " +
                      s"rolled-back transactions returned to the mempool $returned$notReturnedNote")
                  }

                  @SuppressWarnings(Array("org.wartremover.warts.OptionPartial"))
                  val v = vault()
                  val newVault = if (progressInfo.chainSwitchingNeeded) {
                    v.rollback(idToVersion(progressInfo.branchPoint.get)) match {
                      case Success(nv) => nv
                      case Failure(e) => log.warn("Wallet rollback failed: ", e); v
                    }
                  } else {
                    v
                  }

                  if (almostSynced) {
                    blocksApplied.foreach(newVault.scanPersistent)
                  }

                  // if blockchain is synced,
                  // send an order to clean mempool up from transactions possibly become invalid
                  // we can check mempool transactions only in "utxo" mode
                  newMinState match {
                    case utxoStateReader: UtxoStateReader if headersHeight == fullBlockHeight =>
                      val recheckCommand = RecheckMempool(utxoStateReader, newMemPool, stateRevision)
                      context.system.eventStream.publish(recheckCommand)
                    case _ =>
                  }

                  log.info(s"Persistent modifier ${pmod.encodedId} applied successfully")
                  updateNodeView(Some(newHistory), Some(newMinState), Some(newVault), Some(newMemPool))
                  chainProgress =
                    Some(ChainProgress(pmod, headersHeight, fullBlockHeight, System.currentTimeMillis()))

                  if (progressInfo.chainSwitchingNeeded) {
                    context.system.eventStream.publish(Rollback(progressInfo.branchPoint.get))
                  }
                case Failure(e) =>
                  log.warn(s"Can`t apply persistent modifier (id: ${pmod.encodedId}, contents: $pmod) to minimal state", e)
                  updateNodeView(updatedHistory = Some(newHistory))
                  context.system.eventStream.publish(SemanticallyFailedModification(pmod.modifierTypeId, pmod.id, e))
              }
            } else {
              requestDownloads(progressInfo)
              updateNodeView(updatedHistory = Some(historyBeforeStUpdate))
            }
          case Failure(CriticalSystemException(error)) =>
            log.error(error)
            ErgoApp.shutdownSystem()(context.system)
          case Failure(e: RecoverableModifierError) =>
            log.warn(s"Can`t yet apply persistent modifier (id: ${pmod.encodedId}, contents: $pmod) to history", e)
            context.system.eventStream.publish(RecoverableFailedModification(pmod.modifierTypeId, pmod.id, e))
          case Failure(e) =>
            log.warn(s"Can`t apply invalid persistent modifier (id: ${pmod.encodedId}, contents: $pmod) to history", e)
            context.system.eventStream.publish(SyntacticallyFailedModification(pmod.modifierTypeId, pmod.id, e))
        }
      }
    } else {
      log.warn(s"Trying to apply modifier ${pmod.encodedId} that's already in history")
    }
  }

  @SuppressWarnings(Array("AsInstanceOf"))
  private def recreatedState(): State = {
    val dir = stateDir(settings)
    deleteRecursive(dir)

    ErgoState.readOrGenerate(settings)
      .asInstanceOf[State]
      .ensuring(
        state => java.util.Arrays.equals(state.rootDigest, settings.chainSettings.genesisStateDigest),
        "State root is incorrect"
      )
  }

  private def isPreparedUtxoSnapshotState(state: State, history: ErgoHistory): Boolean =
    ErgoNodeViewHolder.isPreparedUtxoSnapshotState(
      state.isInstanceOf[UtxoState],
      settings.nodeSettings.utxoSettings.utxoBootstrap,
      history.isUtxoSnapshotApplied,
      state.version,
      state.rootDigest,
      {
        val snapshotHeight = history.minimalFullBlockHeight - 1
        history.bestHeaderAtHeight(snapshotHeight)
      })

  private def restoreConsistentState(stateIn: State, history: ErgoHistory): Try[State] = {
    (stateIn.version, history.bestFullBlockOpt, stateIn) match {
      case (ErgoState.genesisStateVersion, None, _) =>
        log.info("State and history are both empty on startup")
        Success(stateIn)
      case (stateId, Some(block), _: UtxoState) if stateId == block.id && missingRecentProofs(block, history) =>
        val parentVersion = idToVersion(block.parentId)
        if (stateIn.rollbackVersions.exists(_ == parentVersion)) {
          log.info(s"ADProofs of best full block ${block.encodedId} at height ${block.height} are missing " +
            s"(headers height ${history.headersHeight}), re-applying the block to regenerate them")
          stateIn.rollbackTo(parentVersion).flatMap(applyOnStartup(_, Seq(block), history))
        } else {
          log.warn(s"ADProofs of best full block ${block.encodedId} at height ${block.height} are missing, " +
            "and the state keeps no version of its parent to regenerate them from")
          Success(stateIn)
        }
      case (stateId, Some(block), _) if stateId == block.id =>
        log.info(s"State and history have the same version ${encoder.encode(stateId)}, no recovery needed.")
        Success(stateIn)
      case (_, None, _) if isPreparedUtxoSnapshotState(stateIn, history) =>
        log.info(s"Prepared UTXO snapshot state ${encoder.encode(stateIn.version)} restored before the first full block")
        Success(stateIn)
      case (_, None, _) =>
        log.info("State and history are inconsistent. History is empty on startup, rollback state to genesis.")
        stateIn.closeStorage()
        Success(recreatedState())
      case (_, Some(bestFullBlock), _: DigestState) =>
        log.info(s"State and history are inconsistent. Going to switch state to version ${bestFullBlock.encodedId}")
        recoverDigestState(bestFullBlock, history).map(_.asInstanceOf[State])
      case (stateId, Some(historyBestBlock), state) =>
        val stateBestHeaderOpt = history.typedModifierById[Header](versionToId(stateId))
        val (rollbackId, newChain) = history.chainToHeader(stateBestHeaderOpt, historyBestBlock.header)
        log.info(s"State and history are inconsistent. Going to rollback to ${rollbackId.map(Algos.encode)} and " +
          s"apply ${newChain.length} modifiers")
        val initState = rollbackId
          .map(id => state.rollbackTo(idToVersion(id)).get)
          .getOrElse(recreatedState())
        val toApply = newChain.headers.map { h =>
          history.getFullBlock(h)
            .fold(throw new Error(s"Failed to get full block for header $h"))(fb => fb)
        }
        applyOnStartup(initState, toApply, history)
    }
  }

  /**
    * A UTXO node generates the ADProofs of a block within `adProofsSuffixLength` of the tip and stores them after
    * the state update, so a crash between the two leaves an applied block without them.
    */
  private def missingRecentProofs(block: ErgoFullBlock, history: ErgoHistory): Boolean =
    block.adProofs.isEmpty && UtxoState.withinAdProofsSuffix(block.height, startupTip(history), settings)

  /**
    * Tip estimate for blocks applied on start-up. The headers chain is not marked as synced yet, so `estimatedTip()`
    * is `None`, and with it a UTXO state generates no ADProofs. The stored headers height is used instead, the
    * estimate a running node passes. It also decides which re-applied blocks keep undo versions and whether a
    * snapshot is taken; with `None`, a UTXO state keeps versions for every block and takes no snapshot.
    */
  private def startupTip(history: ErgoHistory): Option[Int] = Some(history.headersHeight)

  /**
    * Applies blocks to the state on start-up, with `startupTip` as the tip estimate. History refuses block
    * sections until the headers chain is synced, so the generated ADProofs are written to the database directly.
    */
  private def applyOnStartup(initState: State, blocks: Seq[ErgoFullBlock], history: ErgoHistory): Try[State] = {
    val chainTipOpt = startupTip(history)
    blocks.foldLeft[Try[State]](Success(initState)) { case (acc, m) =>
      log.info(s"Applying block ${m.height} during node start-up to restore consistent state: ${m.id}")
      acc.flatMap(_.applyModifier(m, chainTipOpt)(lm => storeStartupProofs(history, lm.pmod)))
    }
  }

  private def storeStartupProofs(history: ErgoHistory, proofs: BlockSection): Unit = {
    history.dumpToDb(proofs.serializedId, HistoryModifierSerializer.toBytes(proofs)) match {
      case Success(_) =>
        log.info(s"Stored ADProofs ${proofs.encodedId} generated on start-up")
      case Failure(e) =>
        log.error(s"Could not store ADProofs ${proofs.encodedId} generated on start-up", e)
    }
  }

  /**
    * Recovers digest state from history.
    */
  private def recoverDigestState(bestFullBlock: ErgoFullBlock, history: ErgoHistory): Try[DigestState] = {
    val votingLength = settings.chainSettings.voting.votingLength
    val bestHeight = bestFullBlock.header.height
    val newEpochHeadersQty = bestHeight % votingLength // how many blocks current epoch lasts
    val headersQtyToAcquire = newEpochHeadersQty + Constants.LastHeadersInContext
    val acquiredChain = history.headerChainBack(headersQtyToAcquire, bestFullBlock.header, _ => false).headers
    val (lastHeaders, chainToApply) = acquiredChain.splitAt(Constants.LastHeadersInContext)
    val firstExtensionOpt = lastHeaders.lastOption // last extension in the prev epoch to recover from
      .flatMap(h => history.typedModifierById[Extension](h.extensionId))

    val recoveredStateTry = firstExtensionOpt
      .fold[Try[ErgoStateContext]](Failure(new Exception("Could not find extension to recover from"))
      )(ext => ErgoStateContext.recover(settings.chainSettings.genesisStateDigest, ext, lastHeaders)(settings.chainSettings))
      .flatMap { ctx =>
        val recoveredHeader = lastHeaders.last
        val recoverVersion = idToVersion(recoveredHeader.id)
        val recoverRoot = recoveredHeader.stateRoot
        DigestState.recover(recoverVersion, recoverRoot, ctx, stateDir(settings), settings)
      }

    recoveredStateTry match {
      case Success(state) =>
        log.info("Recovering state using current epoch")
        chainToApply.foldLeft[Try[DigestState]](Success(state)) { case (acc, m) =>
          acc.flatMap(_.applyModifier(m, history.estimatedTip())(lm => self ! lm))
        }
      case Failure(exception) => // recover using whole headers chain
        log.warn(s"Failed to recover state from current epoch, using whole chain: ${exception.getMessage}")
        val wholeChain = history.headerChainBack(Int.MaxValue, bestFullBlock.header, _.isGenesis).headers
        val genesisState = DigestState.create(None, None, stateDir(settings), settings)
        wholeChain.foldLeft[Try[DigestState]](Success(genesisState)) { case (acc, m) =>
          acc.flatMap(_.applyModifier(m, history.estimatedTip())(lm => self ! lm))
        }
    }
  }

  private def stateDir(settings: ErgoSettings): File = {
    val dir = ErgoState.stateDir(settings)
    dir.mkdirs()
    dir
  }

  protected def transactionsProcessing: Receive = {
    case TransactionFromRemote(unconfirmedTx) =>
      txModify(unconfirmedTx)
    case LocallyGeneratedTransaction(unconfirmedTx) =>
      sender() ! txModify(unconfirmedTx)
    case RecheckedTransactions(revision, originals, unconfirmedTxs, invalidatedIds) if revision == stateRevision =>
      val currentPool = memoryPool()
      // Candidate generation can remove a parent while its child remains in the pool.
      // Refreshing that child from the old snapshot would defer its next validity check.
      val originalOutputs = originals.iterator.flatMap(_.transaction.outputs).map(b => bytesToId(b.id)).toSet
      val currentOutputs = currentPool.getAll.iterator.flatMap(_.transaction.outputs).map(b => bytesToId(b.id)).toSet
      val eligibleIds = originals.iterator.filter { original =>
        currentPool.getAll(Seq(original.id)).headOption.exists(_ eq original) && {
          val tx = original.transaction
          val dependencies = tx.inputs.iterator.map(i => bytesToId(i.boxId)) ++
            tx.dataInputs.iterator.map(i => bytesToId(i.boxId))
          dependencies.forall(id => originalOutputs.contains(id) == currentOutputs.contains(id))
        }
      }.map(_.id).toSet
      val toEliminate = invalidatedIds.filter(eligibleIds.contains)
      val refreshed = unconfirmedTxs.filter(tx => eligibleIds.contains(tx.id))
      if (refreshed.nonEmpty || toEliminate.nonEmpty) {
        val updatedPool = toEliminate.foldLeft(currentPool.put(refreshed)) { case (pool, id) => pool.invalidate(id) }
        updateNodeView(updatedMempool = Some(updatedPool))
        val e = new Exception("Became invalid")
        toEliminate.foreach(id => context.system.eventStream.publish(FailedOnRecheckTransaction(id, e)))
      }
      val skipped = unconfirmedTxs.size + invalidatedIds.size - refreshed.size - toEliminate.size
      log.debug(s"Mempool cleanup result: refreshed=${refreshed.size}, eliminated=${toEliminate.size}, skipped=$skipped")
    case RecheckedTransactions(_, _, unconfirmedTxs, invalidatedIds) =>
      val skipped = unconfirmedTxs.size + invalidatedIds.size
      log.debug(s"Mempool cleanup result discarded after state revision change: " +
        s"refreshed=0, eliminated=0, skipped=$skipped")
    case EliminateTransactions(ids) =>
      val updatedPool = ids.foldLeft(memoryPool()) { case (pool, txId) => pool.invalidate(txId) }
      updateNodeView(updatedMempool = Some(updatedPool))
      val e = new Exception("Became invalid")
      ids.foreach { id =>
        context.system.eventStream.publish(FailedOnRecheckTransaction(id, e))
      }
  }

  protected def processLocallyGeneratedModifiers: Receive = {
    case lm: LocallyGeneratedModifier =>
      log.info(s"Got locally generated modifier ${lm.pmod.encodedId} of type ${lm.pmod.modifierTypeId}")
      pmodModify(lm.pmod, local = true)
  }

  protected def getCurrentInfo: Receive = {
    case GetDataFromCurrentView(f) =>
      sender() ! f(CurrentView(history(), minimalState(), vault(), memoryPool()))
  }

  protected def getNodeViewChanges: Receive = {
    case GetNodeViewChanges(history, state, vault, mempool) =>
      if (history) sender() ! ChangedHistory(nodeView._1.getReader)
      if (state) sender() ! ChangedState(nodeView._2.getReader)
      if (vault) sender() ! ChangedVault(nodeView._3.getReader)
      if (mempool) sender() ! ChangedMempool(nodeView._4.getReader)
  }

  private def handleHealthCheck: Receive = {
    case IsChainHealthy =>
      log.info(s"Check that chain is healthy, progress is $chainProgress")
      val healthCheckReply = chainProgress.map { progress =>
        ErgoNodeViewHolder.checkChainIsHealthy(progress, history(), settings)
      }.getOrElse(ChainIsStuck("Node already stuck when started"))
      sender() ! healthCheckReply
  }

  override def receive: Receive =
    processRemoteModifiers orElse
      processLocallyGeneratedModifiers orElse
      transactionsProcessing orElse
      getCurrentInfo orElse
      getNodeViewChanges orElse
      processStateSnapshot orElse
      handleHealthCheck orElse {
        case a: Any => log.error("Strange input: " + a)
      }

}


object ErgoNodeViewHolder {

  private[nodeView] def isPreparedUtxoSnapshotState(
      stateIsUtxo: Boolean,
      utxoBootstrap: => Boolean,
      snapshotApplied: => Boolean,
      stateVersion: VersionTag,
      stateRoot: Array[Byte],
      snapshotHeaderOpt: => Option[Header]): Boolean =
    stateIsUtxo &&
      utxoBootstrap &&
      snapshotApplied &&
      snapshotHeaderOpt.exists(matchesPreparedUtxoSnapshotHeader(stateVersion, stateRoot, _))

  private def matchesPreparedUtxoSnapshotHeader(
      stateVersion: VersionTag,
      stateRoot: Array[Byte],
      header: Header): Boolean =
    stateVersion == idToVersion(header.id) &&
      java.util.Arrays.equals(stateRoot, header.stateRoot)

  object ReceivableMessages {
    // Tracking last modifier and header & block heights in time, being periodically checked for possible stuck
    case class ChainProgress(lastMod: BlockSection, headersHeight: Int, blockHeight: Int, lastUpdate: Long)

    // Explicit request of NodeViewChange events of certain types.
    case class GetNodeViewChanges(history: Boolean, state: Boolean, vault: Boolean, mempool: Boolean)

    case class GetDataFromCurrentView[State, A](f: CurrentView[State] => A)

    // Modifiers received from the remote peer with new elements in it
    case class ModifiersFromRemote(modifiers: Iterable[BlockSection])


    /**
      * Wrapper for a transaction submitted via API
      */
    case class LocallyGeneratedTransaction(tx: UnconfirmedTransaction)

    /**
      * Wrapper for transaction coming from P2P network
      */
    case class TransactionFromRemote(unconfirmedTx: UnconfirmedTransaction)

    /**
      * Wrapper for transactions which sit in mempool for long enough time, so `CleanWorker` is re-checking their
      * validity and then sending via this message to update the mempool
      */
    case class RecheckedTransactions(stateRevision: UUID,
                                     originals: Seq[UnconfirmedTransaction],
                                     unconfirmedTxs: Seq[UnconfirmedTransaction],
                                     invalidatedIds: Seq[ModifierId])

    case class EliminateTransactions(ids: Seq[ModifierId])

    case object IsChainHealthy
    sealed trait HealthCheckResult
    case object ChainIsHealthy extends HealthCheckResult
    case class ChainIsStuck(reason: String) extends HealthCheckResult
  }

  case class BlockAppliedTransactions(txs: Seq[ModifierId]) extends NodeViewHolderEvent

  /**
    * When node view holder is realizing it knows IDs of block sections not downloaded yte, it sends this signal
    * to download them
    */
  case class DownloadRequest(modifiersToFetch: Map[NetworkObjectTypeId.Value, Seq[ModifierId]]) extends NodeViewHolderEvent

  case class CurrentView[State](history: ErgoHistory, state: State, vault: ErgoWallet, pool: ErgoMemPool)

  /**
    * Extract id of a transaction which caused block validation failure, walking the cause chain.
    * Transaction-level validation errors are reported as [[MalformedModifierError]] tagged with
    * the transaction id, or as [[TooHighCostError]] carrying the transaction itself.
    */
  @tailrec
  def extractFailedTxId(error: Throwable): Option[ModifierId] = error match {
    case null =>
      None
    case mme: MalformedModifierError
        if mme.modifierTypeId == ErgoTransaction.modifierTypeId =>
      Some(mme.modifierId)
    case TooHighCostError(tx, _) =>
      Some(tx.id)
    case other =>
      extractFailedTxId(other.getCause)
  }

  /**
    * Checks whether chain got stuck by comparing timestamp of bestFullBlock or last time a modifier was applied to history.
    *
    * @param progress metadata of last chain update
    * @return ChainIsHealthy if chain is healthy and ChainIsStuck(error) with details if it got stuck
    */
  def checkChainIsHealthy(
      progress: ChainProgress,
      history: ErgoHistory,
      settings: ErgoSettings): HealthCheckResult = {
    val ChainProgress(lastMod, headersHeight, blockHeight, lastUpdate) = progress
    val chainUpdateDelay = System.currentTimeMillis() - lastUpdate
    val acceptableChainUpdateDelay = settings.nodeSettings.acceptableChainUpdateDelay
    def chainUpdateDelayed = chainUpdateDelay > acceptableChainUpdateDelay.toMillis
    def chainSynced =
      history.bestFullBlockOpt.map(_.id) == history.bestHeaderOpt.map(_.id)

    if (chainUpdateDelayed) {
      val bestFullBlockOpt =
        history.bestFullBlockOpt
          .filter(_.id != lastMod.id)
          .fold("")(fb => s"\n best full block: $fb")
      val repairStatus = ErgoHistory.repairIfNeeded(history) match {
        case Success(false) => "repair not needed"
        case Success(true) => "repair completed"
        case Failure(error) => s"repair failed: ${LoggingUtil.getReasonMsg(error)}"
      }
      ChainIsStuck(s"Chain not modified for $chainUpdateDelay ms, headers-height: $headersHeight, " +
        s"block-height $blockHeight, chain synced: $chainSynced, $repairStatus, " +
        s"last modifier applied: $lastMod, " +
        s"possible best full block $bestFullBlockOpt")
    } else {
      ChainIsHealthy
    }
  }
}

private[nodeView] class DigestNodeViewHolder(settings: ErgoSettings)
  extends ErgoNodeViewHolder[DigestState](settings)

private[nodeView] class UtxoNodeViewHolder(settings: ErgoSettings)
  extends ErgoNodeViewHolder[UtxoState](settings)



object ErgoNodeViewRef {

  private def digestProps(settings: ErgoSettings): Props =
    Props.create(classOf[DigestNodeViewHolder], settings)

  private def utxoProps(settings: ErgoSettings): Props =
    Props.create(classOf[UtxoNodeViewHolder], settings)

  private def props(settings: ErgoSettings): Props =
    (settings.nodeSettings.stateType match {
      case StateType.Digest => digestProps(settings)
      case StateType.Utxo => utxoProps(settings)
    }).withDispatcher("critical-dispatcher")

  def apply(settings: ErgoSettings)(implicit system: ActorSystem): ActorRef =
    system.actorOf(props(settings))
  
}
