package scorex.core

import org.ergoplatform.consensus.ContainsModifiers
import org.ergoplatform.modifiers.{BlockSection, ErgoNodeViewModifier}
import org.ergoplatform.nodeView.history.ErgoHistory

import scala.annotation.tailrec
import scala.collection.mutable

/**
  * A cache which is storing persistent modifiers not applied to history yet.
  *
  * This trait is not thread-safe so it should be used only as a local field of an actor
  * and its methods should not be called from lambdas, Future, Future.map, etc.
  *
  */
trait ModifiersCache extends ContainsModifiers[ErgoNodeViewModifier] {
  require(maxSize >= 1)

  type K = scorex.util.ModifierId
  type V = BlockSection

  protected val cache: mutable.Map[K, V] = mutable.LinkedHashMap[K, V]()

  override def modifierById(modifierId: scorex.util.ModifierId): Option[ErgoNodeViewModifier] = {
    cache.get(modifierId)
  }

  def size: Int = cache.size

  /**
    * How many elements are to be stored in the cache
    */
  def maxSize: Int

  /**
    * Defines a best (and application-specific) candidate to be applied.
    *
    * @param history - an interface to history which could be needed to define a candidate
    * @return - candidate if it is found
    */
  def findCandidateKey(history: ErgoHistory): Option[K]

  protected def onPut(key: K): Unit = {
    assert(key != null)
  }

  protected def onRemove(key: K): Unit = {
    assert(key != null)
  }

  /**
    * Remove elements from cache when it is overfull
    *
    * @return collection of just removed elements
    */
  def cleanOverfull(): Seq[V]

  def put(key: K, value: V): Unit = {
    if (!contains(key)) {
      onPut(key)
      cache.put(key, value)
    }
  }

  /**
    * Remove an element from the cache.
    *
    * @param key - modifier's key
    * @return - removed value if existed
    */
  def remove(key: K): Option[V] = {
    cache.remove(key).map { removed =>
      onRemove(key)
      removed
    }
  }

  def popCandidate(history: ErgoHistory): Option[V] = {
    findCandidateKey(history).flatMap(k => remove(k))
  }

}

trait LRUCache extends ModifiersCache {

  private var nextGeneration: Long = 0L
  private val keyGeneration = mutable.Map[K, Long]()
  private val evictionQueue = mutable.Queue[(K, Long)]()

  // The eviction queue can contain stale entries for keys that were already removed or reinserted.
  // Each put assigns a monotonic generation so stale queue entries are ignored on eviction and
  // pruned once the queue exceeds maximum cache size by `cleaningThreshold`.
  private val cleaningThreshold = 50


  override protected def onPut(key: K): Unit = {
    nextGeneration += 1L
    keyGeneration.put(key, nextGeneration)
    // The key is not in cache until ModifiersCache.put returns from onPut.
    if (evictionQueue.size >= maxSize + cleaningThreshold) {
      evictionQueue.dequeueAll { case (k, gen) => !keyGeneration.get(k).contains(gen) }
    }
    evictionQueue.enqueue((key, nextGeneration))
  }

  override protected def onRemove(key: K): Unit = {
    keyGeneration.remove(key)
  }

  def cleanOverfull(): Seq[V] = {
    @tailrec
    def removeUntilCorrectSize(acc: List[V]): List[V] = if (size <= maxSize || evictionQueue.isEmpty) {
      acc
    } else {
      val (k, gen) = evictionQueue.dequeue()
      if (keyGeneration.get(k).contains(gen)) {
        removeUntilCorrectSize(remove(k).map(_ :: acc).getOrElse(acc))
      } else {
        removeUntilCorrectSize(acc)
      }
    }

    removeUntilCorrectSize(List())
  }

}
