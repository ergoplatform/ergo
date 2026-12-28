package org.ergoplatform.db

import akka.util.ByteString
import java.io.File
import org.ergoplatform.settings.Algos
import org.ergoplatform.wallet.utils.FileUtils
import scorex.db.RocksDBFactory.RegisteredDB
import scorex.db.{RocksDBFactory, RocksDBKVStore, RocksDBVersionedStore}

trait DBSpec extends FileUtils {

  implicit class ValueOps(x: Option[Array[Byte]]) {
    def toBs: Option[ByteString] = x.map(ByteString.apply)
  }

  implicit class KeyValueOps(xs: Seq[(Array[Byte], Array[Byte])]) {
    def toBs: Seq[(ByteString, ByteString)] = xs.map(x => ByteString(x._1) -> ByteString(x._2))
  }

  implicit class ArrayPairsOps(xs: Array[(Array[Byte], Array[Byte])]) {
    def toBs: Seq[(ByteString, ByteString)] = xs.toSeq.toBs
  }

  protected def byteString(s: String): Array[Byte] = s.getBytes("UTF-8")

  protected def byteString32(s: String): Array[Byte] = Algos.hash(byteString(s))

  protected def withDb[T](body: RegisteredDB => T): T = {
    val db = RocksDBFactory.open(createTempDir)
    try body(db) finally db.close()
  }

  protected def versionId(s: String): Array[Byte] = byteString32(s)

  protected def withStore[T](body: RocksDBKVStore => T): T =
    withDb { db: RegisteredDB => body(new RocksDBKVStore(db)) }

  protected def withVersionedStore[T](keepVersions: Int, dir: File = createTempDir)(body: RocksDBVersionedStore => T): T = {
    val db = new RocksDBVersionedStore(dir, keepVersions)
    try body(db) finally db.close()
  }

}
