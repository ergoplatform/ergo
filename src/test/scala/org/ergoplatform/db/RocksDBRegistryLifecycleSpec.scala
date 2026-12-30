package org.ergoplatform.db

import org.ergoplatform.utils.ErgoCorePropertyTest
import org.ergoplatform.wallet.utils.FileUtils
import org.rocksdb.RocksDB
import scorex.db.RocksDBFactory
import scorex.db.RocksDBFactory.RegisteredDB

/**
  * RocksDB counterpart of the 6.0.x StoreRegistryLifecycleSpec (LevelDB StoreRegistry):
  * a close is forwarded at most once and unlinks only its own registry entry.
  */
class RocksDBRegistryLifecycleSpec extends ErgoCorePropertyTest with FileUtils {

  private val k = Array[Byte](1, 2, 3)
  private val v = Array[Byte](4, 5, 6)

  property("registry lifecycle reuses an open handle and reopens after normal close") {
    val path = createTempDir
    val first = RocksDBFactory.open(path)
    RocksDBFactory.open(path) should be theSameInstanceAs first
    first.close()
    val second = RocksDBFactory.open(path)
    try {
      second should not be theSameInstanceAs(first)
      RocksDBFactory.open(path) should be theSameInstanceAs second
    } finally second.close()
  }

  property("registry lifecycle stale close preserves the replacement handle") {
    val path = createTempDir
    val first = RocksDBFactory.open(path)
    first.close()
    val second = RocksDBFactory.open(path)
    try {
      first.close()
      RocksDBFactory.open(path) should be theSameInstanceAs second
      second.put(k, v)
      second.get(k).toSeq shouldBe v.toSeq
    } finally second.close()
  }

  property("registry lifecycle repeated close is harmless and the path reopens") {
    val path = createTempDir
    val first = RocksDBFactory.open(path)
    first.put(k, v)
    first.close()
    first.close()
    first.get(k) shouldBe null
    val second = RocksDBFactory.open(path)
    try {
      second should not be theSameInstanceAs(first)
      second.get(k).toSeq shouldBe v.toSeq
    } finally second.close()
  }

  property("contains makes no native call after close") {
    // stands in for the native instance, where a lookup after close crashes the JVM only sometimes
    class CountingDB extends RocksDB(0L) {
      var lookups = 0
      override def keyExists(key: Array[Byte]): Boolean = { lookups += 1; true }
      override def syncWal(): Unit = ()
      override def close(): Unit = ()
    }
    val impl = new CountingDB
    val db = RegisteredDB(impl, createTempDir)
    db.contains(k) shouldBe true
    impl.lookups shouldBe 1
    db.close()
    db.contains(k) shouldBe false
    impl.lookups shouldBe 1
  }
}
