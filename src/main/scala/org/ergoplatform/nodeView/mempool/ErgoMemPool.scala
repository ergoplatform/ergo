package org.ergoplatform.nodeView.mempool

import org.ergoplatform.ErgoBoxCandidate
import org.ergoplatform.ErgoBox.BoxId
import org.ergoplatform.mining.emission.EmissionRules
import org.ergoplatform.modifiers.mempool.{ErgoTransaction, ErgoTransactionSerializer, UnconfirmedTransaction}
import org.ergoplatform.nodeView.mempool.OrderedTxPool.WeightedTxId
import org.ergoplatform.nodeView.state.{ErgoState, ErgoStateContext, UtxoState}
import org.ergoplatform.settings.{Algos, Constants, ErgoSettings, MonetarySettings, NodeConfigurationSettings}
import org.ergoplatform.wallet.interpreter.ErgoInterpreter
import scorex.util.{ModifierId, ScorexLogging, bytesToId}
import OrderedTxPool.weighted
import ErgoMemPool.{Available, BudgetExceeded, InputAvailability, Missing, UnresolvedProducer}
import org.ergoplatform.modifiers.history.header.Header
import org.ergoplatform.nodeView.mempool.ErgoMemPoolUtils._
import sigma.VersionContext
import spire.syntax.all.cfor

import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.{Failure, Success, Try}


/**
  * Immutable memory pool implementation.
  *
  * @param pool     - Ordered transaction pool. Acts as transactions storage,
  *                  used for implementing all transaction-related methods
  * @param stats    - Mempool statistics, that allows to track
  *                 information about mempool's state and transactions in it.
  * @param sortingOption - this input sets how transactions are sorted in the pool, by fee-per-byte or fee-per-cycle
  */
class ErgoMemPool private[mempool](private[mempool] val pool: OrderedTxPool,
                                   private[mempool] val stats: MemPoolStatistics,
                                   private[mempool] val sortingOption: SortingOption)
                                  (implicit settings: ErgoSettings)
  extends ErgoMemPoolReader with ScorexLogging {

  import EmissionRules.CoinsInOneErgo

  /**
    * When there's no reason to re-check transactions immediately, we assign fake cost to them
    */
  private val FakeCost = 1000

  /**
    * If the transactions of the pool use more than this part of the limits of a block, they may not all fit: the
    * transaction which collects their fees and the reserve of the miner need about a fifth of the cost if all of them
    * are simple payments, and less if they are larger.
    */
  private val BlockPartForPool = 0.75

  private val nodeSettings: NodeConfigurationSettings = settings.nodeSettings
  private implicit val monetarySettings: MonetarySettings = settings.chainSettings.monetary

  override def size: Int = pool.size

  override def modifierById(modifierId: ModifierId): Option[ErgoTransaction] = {
    unconfirmedById(modifierId).map(unconfirmedTx => unconfirmedTx.transaction)
  }

  override def unconfirmedById(modifierId: ModifierId): Option[UnconfirmedTransaction] = {
    pool.get(modifierId)
  }

  override def contains(modifierId: ModifierId): Boolean = {
    pool.contains(modifierId)
  }

  override def take(limit: Int): Iterable[UnconfirmedTransaction] = {
    pool.orderedTransactions.values.take(limit)
  }

  def random(limit: Int): Iterable[UnconfirmedTransaction] = {
    val result = mutable.WrappedArray.newBuilder[UnconfirmedTransaction]
    val txSeq = pool.orderedTransactions.values.to[Vector]
    val total = txSeq.size
    val start = if (total <= limit) {
      0
    } else {
      // a window of `limit` transactions can start at 0 .. total - limit, the last start included
      scala.util.Random.nextInt(total - limit + 1)
    }

    cfor(start)(_ < Math.min(start + limit, total), _ + 1) { idx =>
      val tx = txSeq.apply(idx)
      result += tx
    }

    result.result()
  }

  override def getAll: Seq[UnconfirmedTransaction] = pool.orderedTransactions.values.toSeq

  override def getAll(ids: Seq[ModifierId]): Seq[UnconfirmedTransaction] = ids.flatMap(pool.get)

  /**
    * Returns all transactions resided in pool sorted by weight in descending order
    */
  override def getAllPrioritized: Seq[UnconfirmedTransaction] = pool.orderedTransactions.values.toSeq

  /**
    * Method to put a transaction into the memory pool. Validation of the transactions against
    * the state is done in NodeViewHolder. This put() method can check whether a transaction is valid
    * @param unconfirmedTx
    * @return Success(updatedPool), if transaction successfully added to the pool, Failure(_) otherwise
    */
  def put(unconfirmedTx: UnconfirmedTransaction): ErgoMemPool = {
    val updatedPool = pool.put(unconfirmedTx, feeFactor(unconfirmedTx))
    new ErgoMemPool(updatedPool, stats, sortingOption)
  }

  def put(txs: TraversableOnce[UnconfirmedTransaction]): ErgoMemPool = {
    txs.foldLeft(this) { case (acc, tx) => acc.put(tx) }
  }

  private def updateStatsOnRemoval(tx: ErgoTransaction): MemPoolStatistics = {
    val wtx = pool.transactionsRegistry.get(tx.id)
    wtx.map(wgtx => stats.add(System.currentTimeMillis(), wgtx))
       .getOrElse(MemPoolStatistics(System.currentTimeMillis(), 0, System.currentTimeMillis()))
  }

  /**
    * Remove transaction from the pool along with its double-spends
    */
  def removeTxAndDoubleSpends(tx: ErgoTransaction): ErgoMemPool = {
    def removeTx(mp: ErgoMemPool, tx: ErgoTransaction): ErgoMemPool = {
      log.debug(s"Removing transaction ${tx.id} from the mempool")
      new ErgoMemPool(mp.pool.remove(tx), mp.updateStatsOnRemoval(tx), sortingOption)
    }

    val poolWithoutTx = removeTx(this, tx)
    val doubleSpentTransactionIds = tx.inputs.flatMap(i =>
      poolWithoutTx.pool.inputs.get(i.boxId)
    ).toSet
    val doubleSpentTransactions = doubleSpentTransactionIds.flatMap { txId =>
      poolWithoutTx.pool.orderedTransactions.get(txId)
    }
    doubleSpentTransactions.foldLeft(poolWithoutTx) { case (pool, tx) =>
      removeTx(pool, tx.transaction)
    }
  }

  /**
    * Remove provided transactions and their doublespends from the pool
    */
  def removeWithDoubleSpends(txs: TraversableOnce[ErgoTransaction]): ErgoMemPool = {
    txs.foldLeft(this) { case (memPool, tx) =>
      if (memPool.contains(tx.id)) { // tx could be removed earlier in this loop as double-spend of another tx
        memPool.removeTxAndDoubleSpends(tx)
      } else {
        memPool
      }
    }
  }

  /**
    * Invalidate transaction and delete it from pool
    *
    * @param unconfirmedTx - Transaction to invalidate
    */
  def invalidate(unconfirmedTx: UnconfirmedTransaction): ErgoMemPool = {
    log.debug(s"Invalidating mempool transaction ${unconfirmedTx.id}")
    new ErgoMemPool(pool.invalidate(unconfirmedTx), updateStatsOnRemoval(unconfirmedTx.transaction), sortingOption)
  }

  def invalidate(unconfirmedTransactionId: ModifierId): ErgoMemPool = {
    pool.get(unconfirmedTransactionId) match {
      case Some(utx) => invalidate(utx)
      case None =>
        log.warn(s"pool.get failed for $unconfirmedTransactionId")
        pool.orderedTransactions.valuesIterator.find(_.id == unconfirmedTransactionId) match {
          case Some(utx) =>
            invalidate(utx)
          case None =>
            log.warn(s"Can't invalidate transaction $unconfirmedTransactionId as it is not in the pool")
            this
        }
    }
  }

  /**
    * Check if transaction was invalidated earlier
    */
  def isInvalidated(id: ModifierId): Boolean = pool.isInvalidated(id)

  /**
    * @return inputs spent by the mempool transactions
    */
  override def spentInputs: Iterator[BoxId] = pool.inputs.keysIterator

  private def feeFactor(unconfirmedTransaction: UnconfirmedTransaction): Int = {
    sortingOption match {
      case SortingOption.FeePerByte =>
        unconfirmedTransaction.transactionBytes.map(_.length).getOrElse(unconfirmedTransaction.transaction.size)
      case SortingOption.FeePerCycle =>
        unconfirmedTransaction.lastCost.getOrElse(FakeCost)
    }
  }

  /**
    * A replacement may remove a transaction which supplied one of its own inputs.
    * Follow surviving unconfirmed producers and check only outputs whose old pool
    * producer disappears. Other inputs were already present before this mutation.
    */
  private val MaxAncestryProducerExpansions = 500
  private val MaxAncestryBoxReferences = 4096
  private val MaxAncestryScanNanos = 500L * 1000L * 1000L

  private[mempool] def inputsRemainAvailable(
    tx: ErgoTransaction,
    proposedPool: OrderedTxPool,
    utxo: UtxoState,
    maxProducerExpansions: Int = MaxAncestryProducerExpansions,
    maxScanNanos: Long = MaxAncestryScanNanos,
    nowNanos: () => Long = () => System.nanoTime(),
    maxBoxReferences: Int = MaxAncestryBoxReferences
  ): InputAvailability = {
    val scanStartNanos = nowNanos()
    val pending = mutable.Queue.empty[BoxId]
    var enqueuedBoxReferences = 0
    def withinDeadline: Boolean = nowNanos() - scanStartNanos < maxScanNanos
    def enqueueBeforeDeadline(boxes: Iterator[BoxId]): Boolean = {
      while (boxes.hasNext) {
        // Count every reference, including repeats, before growing the pending queue.
        if (!withinDeadline || enqueuedBoxReferences >= maxBoxReferences) return false
        pending.enqueue(boxes.next())
        enqueuedBoxReferences += 1
      }
      true
    }
    if (!enqueueBeforeDeadline(tx.inputs.iterator.map(_.boxId))) return BudgetExceeded
    if (!enqueueBeforeDeadline(tx.dataInputs.iterator.map(_.boxId))) return BudgetExceeded
    val visitedProducers = mutable.Set.empty[ModifierId]

    while (pending.nonEmpty) {
      // Abort rather than accept a partially checked ancestry. UTXO-only leaves
      // use the time budget at enqueue and dequeue, but not the producer count.
      if (!withinDeadline) return BudgetExceeded
      val boxId = pending.dequeue()
      proposedPool.outputs.get(boxId) match {
        case Some(producerKey) =>
          proposedPool.orderedTransactions.get(producerKey) match {
            case Some(producer) if producer.id != tx.id =>
              if (visitedProducers.add(producer.id)) {
                if (visitedProducers.size > maxProducerExpansions) return BudgetExceeded
                if (!enqueueBeforeDeadline(producer.transaction.inputs.iterator.map(_.boxId))) return BudgetExceeded
                if (!enqueueBeforeDeadline(producer.transaction.dataInputs.iterator.map(_.boxId))) return BudgetExceeded
              }
            case _ => return UnresolvedProducer
          }
        case None =>
          // Holder recheck can put a just-confirmed producer back in this pool
          // (ErgoNodeViewHolder, #2517). Its box is lost only if UTXO also lacks it.
          if (pool.outputs.contains(boxId) && utxo.boxById(boxId).isEmpty) return Missing(boxId)
      }
    }
    Available
  }

  // Check if transaction is double-spending inputs spent in the mempool.
  // If so, the new transacting is replacing older ones if it has bigger weight (fee/byte) than them on average.
  // Otherwise, the new transaction being rejected.
  private def acceptIfNoDoubleSpend(unconfirmedTransaction: UnconfirmedTransaction,
                                    validationStartTime: Long,
                                    utxoState: Option[UtxoState]): (ErgoMemPool, ProcessingOutcome) = {
    val tx = unconfirmedTransaction.transaction

    def acceptProposedPool(proposedPool: OrderedTxPool): (ErgoMemPool, ProcessingOutcome) = {
      // put() can evict a capacity victim in addition to explicit double-spend losers.
      // Only an eviction can remove a dependency already available during validation.
      val hasEviction = proposedPool.size <= pool.size
      if (proposedPool.get(tx.id).isEmpty) {
        val exc = new Exception("Transaction not retained after mempool update")
        this -> new ProcessingOutcome.Declined(exc, validationStartTime)
      } else {
        val availability = if (hasEviction) {
          utxoState.map(utxo => inputsRemainAvailable(tx, proposedPool, utxo)).getOrElse(Available)
        } else Available
        ErgoMemPool.availabilityDeclineReason(availability) match {
          case Some(reason) =>
            this -> new ProcessingOutcome.Declined(new Exception(reason), validationStartTime)
          case None =>
            new ErgoMemPool(proposedPool, stats, sortingOption) ->
              new ProcessingOutcome.Accepted(unconfirmedTransaction, validationStartTime)
        }
      }
    }

    val doubleSpendingWtxs = tx.inputs.flatMap { inp =>
      pool.inputs.get(inp.boxId)
    }.toSet

    val feeF = feeFactor(unconfirmedTransaction)

    if (doubleSpendingWtxs.nonEmpty) {
      val ownWtx = weighted(tx, feeF)
      val doubleSpendingTotalWeight = doubleSpendingWtxs.map(_.weight).sum / doubleSpendingWtxs.size
      if (ownWtx.weight > doubleSpendingTotalWeight) {
        val doubleSpendingTxs = doubleSpendingWtxs.map(wtx => pool.orderedTransactions(wtx)).toSeq
        val p = pool.remove(doubleSpendingTxs).put(unconfirmedTransaction, feeF)
        acceptProposedPool(p)
      } else {
        this -> new ProcessingOutcome.DoubleSpendingLoser(doubleSpendingWtxs.map(_.id), validationStartTime)
      }
    } else {
      val poolSizeLimit = nodeSettings.mempoolCapacity
      if (pool.size == poolSizeLimit &&
        weighted(tx, feeF).weight <= pool.orderedTransactions.lastKey.weight) {
        val exc = new Exception("Transaction pays less than any other in the pool being full")
        this -> new ProcessingOutcome.Declined(exc, validationStartTime)
      } else {
        acceptProposedPool(pool.put(unconfirmedTransaction, feeF))
      }
    }
  }

  /**
    * Mempool policy check: does the transaction carry the re-emission token in any of its outputs?
    * The only transactions allowed by consensus to have the token in outputs are emission box
    * spends (recreated emission box and miner rewards output), and those are assembled by the
    * miner directly into a block, never relayed through the mempool. Any mempool transaction with
    * the token in outputs can not be included by a conforming miner (`checkReemissionRules` is
    * force-enabled for mainnet miners), so it is not worth running its input scripts.
    * Deliberately independent of `checkReemissionRules`, which is off by default for non-mining nodes.
    */
  private[mempool] def outputsContainReemissionToken(outputCandidates: Seq[ErgoBoxCandidate],
                                                     ctx: ErgoStateContext): Boolean = {
    val reemissionTokenId = ctx.chainSettings.reemission.reemissionTokenId
    reemissionTokenId.nonEmpty && outputCandidates.exists(_.tokens.contains(reemissionTokenId))
  }

  /**
    * Mempool policy check: is the transaction collecting storage rent, i.e. spending a box via
    * an empty spending proof and the storage-rent-specific context extension variable #127
    * (index of the recreated output)? Storage rent is to be collected by miners directly during
    * candidate block generation, not relayed through the mempool, so nodes with
    * `rejectStorageRentTxs` enabled decline such transactions on entry. A transaction using the
    * variable for any input is rejected as a whole, so that rent claims can not be laundered
    * through the mempool inside mixed transactions. Consensus rules are unchanged: the
    * transactions remain valid in blocks.
    *
    * @param tx - transaction to check
    */
  private[mempool] def containsStorageRentClaim(tx: ErgoTransaction): Boolean = {
    tx.inputs.exists { input =>
      input.spendingProof.proof.isEmpty &&
        input.spendingProof.extension.values.contains(Constants.StorageIndexVarId)
    }
  }

  def process(unconfirmedTx: UnconfirmedTransaction, state: ErgoState[_]): (ErgoMemPool, ProcessingOutcome) = {
    val tx = unconfirmedTx.transaction

    val invalidatedCnt = this.pool.invalidatedTxIds.approximateElementCount
    val poolSize = this.size

    log.info(s"Processing mempool transaction: $tx")
    log.debug(s"Mempool: invalidated transactions: $invalidatedCnt, pool size: $poolSize")

    val validationStartTime = System.currentTimeMillis()

    val blacklistedTransactions = nodeSettings.blacklistedTransactions
    if (blacklistedTransactions.nonEmpty && blacklistedTransactions.contains(tx.id)) {
      val exc = new Exception("blacklisted tx")
      this.invalidate(unconfirmedTx) -> new ProcessingOutcome.Invalidated(exc, validationStartTime)
    } else {
      val fee = extractFee(tx)
      val minFee = settings.nodeSettings.minimalFeeAmount
      val canAccept = pool.canAccept(unconfirmedTx)

      if (fee >= minFee) {
        if (canAccept) {
          val costLimit = nodeSettings.maxTransactionCost
          state match {
            case utxo: UtxoState =>
              // Allow proceeded transaction to spend outputs of pooled transactions.
              val utxoWithPool = utxo.withUnconfirmedTransactions(getAll)
              val resolvedInputs = tx.inputIds.map(utxoWithPool.boxById)
              if (resolvedInputs.forall(_.isDefined)) {

                if (outputsContainReemissionToken(tx.outputCandidates, utxo.stateContext)) {
                  log.info(s"Mempool rejecting transaction with reemission token: ${tx.id}")
                  val exc = new Exception(
                    "Mempool policy declines a transaction carrying the re-emission token in outputs")
                  // The pool is rebuilt directly, rather than via `this.invalidate`, because that
                  // helper runs `updateStatsOnRemoval`, which resets statistics for a transaction
                  // that was never in the pool - which is exactly the case here.
                  return (new ErgoMemPool(pool.invalidate(unconfirmedTx), stats, sortingOption),
                    new ProcessingOutcome.Declined(exc, validationStartTime))
                }

                if (nodeSettings.rejectStorageRentTxs && containsStorageRentClaim(tx)) {
                  log.info(s"Mempool rejecting storage rent collection transaction: ${tx.id}")
                  val exc = new Exception(
                    "Mempool policy declines a storage rent collection transaction")
                  // Rebuilt directly, rather than via `this.invalidate`, for the same reason
                  // as the re-emission prefilter above.
                  return (new ErgoMemPool(pool.invalidate(unconfirmedTx), stats, sortingOption),
                    new ProcessingOutcome.Declined(exc, validationStartTime))
                }

                // added in 6.0 to check now versioned serializers
                // as having unparseable outputs is okay per protocol rules, but in some cases in 6.0
                // tree deserialization fails with versioning issues (eg when tree version > activated version),
                // not parsing ones
                val scriptVersion = Header.scriptFromBlockVersion(state.stateContext.blockVersion)
                VersionContext.withVersions(scriptVersion, scriptVersion) {
                  ErgoTransactionSerializer.parseBytesTry(unconfirmedTx.transaction.bytes) match {
                    case Success(_) =>
                    case Failure(e) => return (this, new ProcessingOutcome.Invalidated(e, validationStartTime))
                  }
                }

                val validationContext = utxo.stateContext.simplifiedUpcoming()
                utxoWithPool.validateWithCost(tx, validationContext, costLimit, None) match {
                  case Success(cost) =>
                    acceptIfNoDoubleSpend(unconfirmedTx.withCost(cost), validationStartTime, Some(utxo))
                  case Failure(ex) =>
                    this.invalidate(unconfirmedTx) -> new ProcessingOutcome.Invalidated(ex, validationStartTime)
                }
              } else {
                val exc = new Exception("not all utxos in place yet")
                this -> new ProcessingOutcome.Declined(exc, validationStartTime)
              }
            case _ =>
              // Accept transaction in case of "digest" state. Transactions are not downloaded in this mode from other
              // peers though, so such transactions can come from the local wallet only.
              acceptIfNoDoubleSpend(unconfirmedTx, validationStartTime, None)
          }
        } else {
          val msg = if (this.contains(tx.id)) {
            s"Pool can not accept transaction ${tx.id}, it is already in the mempool"
          } else if (pool.size == settings.nodeSettings.mempoolCapacity) {
            s"Pool can not accept transaction ${tx.id}, the mempool is full"
          } else {
            s"Pool can not accept transaction ${tx.id}"
          }
          val exc = new Exception(msg)
          this -> new ProcessingOutcome.Declined(exc, validationStartTime)
        }
      } else {
        val exc = new Exception(s"Min fee not met: ${minFee.toDouble / CoinsInOneErgo} ergs required, " +
          s"${fee.toDouble / CoinsInOneErgo} ergs given")

        this -> new ProcessingOutcome.Declined(exc, validationStartTime)
      }
    }
  }

  def weightedTransactionIds(limit: Int): Seq[WeightedTxId] = pool.orderedTransactions.keysIterator.take(limit).toSeq

  private def extractFee(tx: ErgoTransaction): Long = {
    tx.outputs
      .filter(_.ergoTree == settings.chainSettings.monetary.feeProposition)
      .map(_.value)
      .sum
  }

  /**
    * Get average fee for the specified wait time interval
    *
    * @param expectedWaitTimeMinutes - maximal amount of time for which transaction can be kept in mempool
    * @param txSize                  - size of transaction (in bytes)
    * @return recommended fee value for transaction to be proceeded in specified time
    */
  def getRecommendedFee(expectedWaitTimeMinutes: Int, txSize: Int): Long = {
    @tailrec def loop(waitMinutes: Int): Option[Long] =
      Try(stats.histogram(waitMinutes)).toOption match {
        case Some(bin) if bin.nTxns != 0 => Some(bin.totalFee / bin.nTxns * txSize / 1024)
        case _ if waitMinutes < expectedWaitTimeMinutes => loop(waitMinutes + 1)
        case _ => None
      }

    val recommendedFee = loop(waitMinutes = 0).getOrElse(settings.nodeSettings.minimalFeeAmount)
    math.max(recommendedFee, settings.nodeSettings.minimalFeeAmount)
  }

  /**
    * Calculate position in mempool corresponding to the specified fee and
    * estimate time of serving this transaction based on average rate of placing
    * transactions in blockchain
    *
    * @param txFee  - transaction fee
    * @param txSize - size of transaction (in bytes)
    * @return average time for this transaction to be placed in block
    */
  def getExpectedWaitTime(txFee : Long, txSize : Int): Long  = {
    // Create dummy transaction entry
    val feePerKb = txFee * 1024 / txSize
    val dummyModifierId = bytesToId(Array.fill(32)(0.toByte))
    val wtx = WeightedTxId(dummyModifierId, feePerKb, feePerKb, 0)

    // Find position of entry in mempool
    val posInPool = pool.orderedTransactions.keySet.until(wtx).size

    // Time since statistics measurement interval (needed to calculate average tx rate)
    val elapsed = System.currentTimeMillis() - stats.startMeasurement
    val cappedElapsed = math.max(0L, math.min(elapsed, MemPoolStatistics.measurementIntervalMsec.toLong))
    if (stats.takenTxns > 0) {
      cappedElapsed * posInPool / stats.takenTxns
    } else {
      0
    }
  }

  /**
    * Get fee which gets a transaction into the first half of the next block, if the pool fills the part of this block
    * which it can use. This is a little more than the fee of the transaction in the middle of this part, for the same
    * size, when those which pay most for their size come first.
    *
    * @param txSize       - size of transaction (in bytes)
    * @param maxBlockCost - current limit for the cost of a block
    * @param maxBlockSize - current limit for the size of a block (in bytes)
    * @return fee, or 0 if the pool does not fill this part
    */
  def getFeeInFullBlock(txSize: Int, maxBlockCost: Int, maxBlockSize: Int): Long = {
    // the own fee of each transaction, as its weight in the pool contains the fees of its descendants
    val txs = pool.orderedTransactions.valuesIterator.map { utx =>
      weighted(utx, utx.transaction.size).feePerFactor -> utx
    }.toVector.sortBy { case (feePerKb, _) => -feePerKb }

    // part of the block which is used after each of them
    val used = txs.scanLeft((0L, 0L)) { case ((cost, size), (_, utx)) =>
      (cost + utx.lastCost.getOrElse(ErgoInterpreter.interpreterInitCost), size + utx.transaction.size)
    }.tail.map { case (cost, size) => math.max(cost.toDouble / maxBlockCost, size.toDouble / maxBlockSize) }

    if (used.lastOption.exists(_ > BlockPartForPool)) {
      val (feePerKb, _) = txs(used.indexWhere(_ > BlockPartForPool / 2))
      // rounded up, so that the fee per byte is higher than that of the transaction in the middle
      (((BigInt(feePerKb) + 1) * txSize + 1023) / 1024).max(0).min(Long.MaxValue).toLong
    } else {
      0L
    }
  }

  /**
    * @return read-only copy of this history
    */
  def getReader: ErgoMemPoolReader = this
}

object ErgoMemPool extends ScorexLogging {
  private[mempool] sealed trait InputAvailability
  private[mempool] case object Available extends InputAvailability
  private[mempool] final case class Missing(boxId: BoxId) extends InputAvailability
  private[mempool] case object UnresolvedProducer extends InputAvailability
  private[mempool] case object BudgetExceeded extends InputAvailability

  private[mempool] def availabilityDeclineReason(result: InputAvailability): Option[String] = result match {
    case Available => None
    case Missing(boxId) =>
      Some("Transaction input box " + Algos.encode(boxId) +
        " was available at validation, but its unconfirmed producer would be evicted")
    case UnresolvedProducer =>
      Some("Transaction input producer could not be resolved after mempool update")
    case BudgetExceeded =>
      Some("Transaction input ancestry check exceeded mempool admission budget")
  }

  /**
   * Create empty mempool
   *
   * @param settings - node settings (to get mempool settings from)
   * @return empty mempool
   */
  def empty(settings: ErgoSettings): ErgoMemPool = {
    val sortingOption = settings.nodeSettings.mempoolSorting
    sortingOption match {
      case SortingOption.FeePerByte => log.info("Sorting mempool by fee-per-byte")
      case SortingOption.FeePerCycle => log.info("Sorting mempool by fee-per-cycle")
    }
    new ErgoMemPool(
      OrderedTxPool.empty(settings),
      MemPoolStatistics(System.currentTimeMillis(), 0, System.currentTimeMillis()),
      sortingOption
    )(settings)
  }
}
