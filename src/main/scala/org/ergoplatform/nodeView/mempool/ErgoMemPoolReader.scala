package org.ergoplatform.nodeView.mempool

import org.ergoplatform.ErgoBox.BoxId
import org.ergoplatform.NodeViewComponent
import org.ergoplatform.consensus.ContainsModifiers
import org.ergoplatform.modifiers.mempool.{ErgoTransaction, UnconfirmedTransaction}
import org.ergoplatform.nodeView.mempool.OrderedTxPool.WeightedTxId
import scorex.util.ModifierId

trait ErgoMemPoolReader extends NodeViewComponent with ContainsModifiers[ErgoTransaction] {

  /**
    * @param id -  transaction id
    * @return `true` if mempool holds this transaction or it was invalidated earlier, `false` otherwise
    */
  def contains(id: ModifierId): Boolean

  def getAll(ids: Seq[ModifierId]): Seq[UnconfirmedTransaction]

  def size: Int

  /**
    * @return inputs spent by the mempool transactions
    */
  def spentInputs: Iterator[BoxId]

  def getAll: Seq[UnconfirmedTransaction]

  /**
    * Returns all transactions resided in pool sorted by weight in descending order
    */
  def getAllPrioritized: Seq[UnconfirmedTransaction]


  /**
    * Returns given number of transactions resided in pool sorted by weight in descending order
    */
  def take(limit: Int): Iterable[UnconfirmedTransaction]

  /**
    * Returns up to given number of transactions randomly
    */
  def random(limit: Int): Iterable[UnconfirmedTransaction]

  def modifierById(modifierId: ModifierId): Option[ErgoTransaction]

  /**
    * Returns the pooled transaction along with the data the pool keeps for it
    * (validation cost, timestamps, source peer), unlike `modifierById` which returns
    * the transaction only.
    *
    * @param modifierId - transaction id
    * @return unconfirmed transaction wrapper, or None if the pool does not hold it
    */
  def unconfirmedById(modifierId: ModifierId): Option[UnconfirmedTransaction]

  /**
    * Returns transaction ids with weights. Weight depends on a fee a transaction is paying.
    * Resulting transactions are sorted by weight in descending order.
    *
    * @param limit - number of weighted transactions to return
    * @return an ordered sequence of transaction ids with weights
    */
  def weightedTransactionIds(limit: Int): Seq[WeightedTxId]

  /**
    * Get expected wait time for the transaction with specified fee and size
    * @param txFee transaction fee
    * @param txSize size of transaction (in bytes)
    * @return average time in milliseconds for this transaction to be placed in block
    */
  def getExpectedWaitTime(txFee: Long, txSize: Int): Long

  /**
    * Get recommended fee for transaction with specified size to be placed in pool within specified interval of time
    * @param expectedWaitTimeMinutes maximum delay for transaction to get out of the mempool
    * @param txSize size of transaction (in bytes)
    * @return recommended fee value for transaction to be proceeded in specified time
    */
  def getRecommendedFee(expectedWaitTimeMinutes: Int, txSize: Int) : Long

  /**
    * Get fee which gets a transaction into the first half of the next block, if the waiting transactions use more than
    * three quarters of this block
    * @param txSize size of transaction (in bytes)
    * @param maxBlockCost current limit for the cost of a block
    * @param maxBlockSize current limit for the size of a block (in bytes)
    * @return fee, or 0 if the waiting transactions use at most three quarters of a block
    */
  def getFeeInFullBlock(txSize: Int, maxBlockCost: Int, maxBlockSize: Int): Long
}
