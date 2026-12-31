package scorex.db

import java.util.concurrent.locks.ReentrantReadWriteLock

import org.fusesource.leveldbjni.internal.NativeDB
import org.iq80.leveldb.{DB, DBException, ReadOptions}

import scala.annotation.tailrec
import scala.collection.mutable

/**
  * Basic interface for reading from LevelDB key-value storage.
  * Both keys and values are var-sized byte arrays.
  */
trait KVStoreReader extends AutoCloseable {

  type K = Array[Byte]
  type V = Array[Byte]

  protected val db: DB

  protected val lock = new ReentrantReadWriteLock()

  /**
    * Read database element by its key
    * @param key - key
    * @return element if exists, None otherwise
    */
  def get(key: K): Option[V] = {
    lock.readLock().lock()
    try {
      Option(db.get(key))
    } finally {
      lock.readLock().unlock()
    }
  }


  /**
    * Iterate through the database to read elements according to a filter function.
    * @param cond - the filter function
    * @return iterator over elements satisfying the filter function
    */
  def getWithFilter(cond: (K, V) => Boolean): Iterator[(K, V)] = {
    val ro = new ReadOptions()
    ro.snapshot(db.getSnapshot)
    val iter = db.iterator(ro)
    try {
      iter.seekToFirst()
      val bf = mutable.ArrayBuffer.empty[(K, V)]
      while (iter.hasNext) {
        val next = iter.next()
        val key = next.getKey
        val value = next.getValue
        if (cond(key, value)) bf += (key -> value)
      }
      bf.toIterator
    } finally {
      iter.close()
      ro.snapshot().close()
    }
  }

  /**
    * Read all the database elements.
    * @return iterator over database contents
    */
  def getAll: Iterator[(K, V)] = getWithFilter((_, _) => true)

  /** Returns value associated with the key, or default value from user
    */
  def getOrElse(key: K, default: => V): V =
    get(key).getOrElse(default)

  /**
    * Batch get.
    *
    * Finds all keys from given iterable.
    * Result is returned in an iterable of key-value pairs.
    * If key is not found, None value is included in a resulting pair.
    *
    *
    * @param keys keys to lookup
    * @return iterable over key-value pairs found in store
    */
  def get(keys: Iterable[K]): Iterable[(K, Option[V])] = {
    val ret = scala.collection.mutable.ArrayBuffer.empty[(K, Option[V])]
    keys.foreach { key =>
      ret += key -> get(key)
    }
    ret
  }

  /**
    * Get keys in range
    * @param start - beginning of the range (inclusive)
    * @param end - end of the range (inclusive)
    * @return
    */
  def getRange(start: K, end: K, limit: Int = Int.MaxValue): Array[(K, V)] = {
    val ro = new ReadOptions()
    ro.snapshot(db.getSnapshot)
    val iter = db.iterator(ro)
    try {
      iter.seek(start)
      val bf = mutable.ArrayBuffer.empty[(K, V)]
      var elemCounter = 0
      while (iter.hasNext && elemCounter < limit) {
        val next = iter.next()
        if(ByteArrayUtils.compare(next.getKey, end) <= 0) {
          elemCounter += 1
          bf += (next.getKey -> next.getValue)
        } else elemCounter = limit // break
      }
      bf.toArray[(K,V)]
    } finally {
      iter.close()
      ro.snapshot().close()
    }
  }

  /**
    * Close the database
    */
  def close(): Unit = {
    lock.writeLock().lock()
    try {
      db.close()
    } finally {
      lock.writeLock().unlock()
    }
  }

}

object KVStoreReader {

  /**
    * Whether an error, or one of its causes, was thrown by the database. Such an error comes from the local storage
    * and says nothing about validity of the data being processed.
    */
  @tailrec
  def isDatabaseError(error: Throwable): Boolean = error match {
    case null => false
    // the native one is wrapped into a RuntimeException by database iterators
    case _: DBException | _: NativeDB.DBException => true
    case e => isDatabaseError(e.getCause)
  }

}
