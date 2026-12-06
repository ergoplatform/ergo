package org.ergoplatform.nodeView.state

import org.ergoplatform.utils.ErgoCorePropertyTest
import org.scalacheck.Gen
import scorex.crypto.authds.{ADKey, ADValue}
import scorex.crypto.authds.avltree.batch.{BatchAVLProver, Insert, PersistentBatchAVLProver, VersionedLDBAVLStorage}
import scorex.crypto.hash.{Blake2b256, Digest32}
import scorex.db.{LDBFactory, LDBKVStore, LDBVersionedStore}
import scorex.util.{ModifierId, bytesToId, idToBytes}

import scala.util.{Failure, Random, Try}

class SnapshotsDbSpecification extends ErgoCorePropertyTest {
    import org.ergoplatform.utils.generators.CoreObjectGenerators._
    import org.ergoplatform.utils.generators.ValidBlocksGenerators._

  def seededDatabase(manifestIds: Seq[ModifierId]): (SnapshotsInfo, SnapshotsDb) = {
    val m = manifestIds.map { mid =>
      Random.nextInt(1000000) -> (Digest32 @@ idToBytes(mid))
    }.toMap
    val si = new SnapshotsInfo(m)
    val dir = createTempDir.getAbsolutePath
    val db = SnapshotsDb.create(dir)
    db.writeSnapshotsInfo(si)
    si -> db
  }

  property("snapshotsInfo round-trip") {
    forAll(Gen.nonEmptyListOf(modifierIdGen)) { manifestIds =>
      val (si, db) = seededDatabase(manifestIds)
      val read = db.readSnapshotsInfo.availableManifests.mapValues(bs => bytesToId(bs))
      val siTocompare = si.availableManifests.mapValues(bs => bytesToId(bs))
      read shouldBe siTocompare
    }
  }

  property("pruneSnapshots choosing snapshots correctly") {
    forAll(Gen.nonEmptyListOf(modifierIdGen)) { manifestIds =>
      val (si, db) = seededDatabase(manifestIds)

      val toStore = Random.nextInt(manifestIds.size + 3)

      db.pruneSnapshots(toStore)

      val after = db.readSnapshotsInfo

      if (toStore >= manifestIds.size) {
        after.availableManifests.size shouldBe manifestIds.size
      } else {
        val storedKeys = si.availableManifests.keySet.toSeq.sorted.takeRight(toStore)
        val stored = si.availableManifests.filterKeys(h => storedKeys.contains(h))
        after.availableManifests.mapValues(bytesToId) shouldBe stored.mapValues(bytesToId)
      }
    }
  }

  property("writeSnapshot propagates subtree, manifest, and metadata write failures without corrupting existing snapshots") {
    val avlDir = createTempDir
    val vStore = new LDBVersionedStore(avlDir, initialKeepVersions = 10)
    val avlStorage = new VersionedLDBAVLStorage(vStore)
    val prover = PersistentBatchAVLProver.create(
      new BatchAVLProver[Digest32, org.ergoplatform.settings.Algos.HF](keyLength = 32, valueLengthOpt = None),
      avlStorage
    ).get
    (0 until 32).foreach { i =>
      prover.performOneOperation(
        Insert(ADKey @@ Blake2b256(s"k-$i").toArray, ADValue @@ Blake2b256(s"v-$i").toArray)
      ).get
    }
    prover.generateProofAndUpdateStorage()
    val expectedRootHash = prover.digest.dropRight(1)
    val manifestDepth: Byte = 2

    def runWithFailingInsert(failOnCall: Int): (Try[Array[Byte]], SnapshotsInfo, Int, Boolean) = {
      val dbDir = createTempDir
      val options = new org.iq80.leveldb.Options()
      options.createIfMissing(true)
      val rawDb = LDBFactory.factory.open(dbDir, options)
      var injectEnabled = false
      var calls = 0
      val flakyStore = new LDBKVStore(rawDb) {
        override def insert(id: Array[Byte], value: Array[Byte]): Try[Unit] = {
          if (injectEnabled) {
            calls += 1
            if (calls == failOnCall) {
              return Failure(new java.io.IOException(s"injected write failure at call $calls"))
            }
          }
          super.insert(id, value)
        }
      }
      val snapshotsDb = new SnapshotsDb(flakyStore)
      try {
        // Seed an already-valid snapshot at height 50 so we verify failure leaves prior snapshots intact
        val priorManifest = snapshotsDb.writeSnapshot(avlStorage, height = 50, expectedRootHash, manifestDepth).get
        injectEnabled = true
        val res = snapshotsDb.writeSnapshot(avlStorage, height = 100, expectedRootHash, manifestDepth)
        val priorStillReadable = snapshotsDb.readManifestBytes(Digest32 @@ priorManifest).isDefined
        (res, snapshotsDb.readSnapshotsInfo, calls, priorStillReadable)
      } finally {
        flakyStore.close()
      }
    }

    val (okRes, okInfo, totalWrites, okPrior) = runWithFailingInsert(failOnCall = -1)
    okRes.isSuccess shouldBe true
    okInfo.availableManifests.keySet shouldBe Set(50, 100)
    okPrior shouldBe true
    totalWrites should be >= 3

    val (subRes, subInfo, _, subPrior) = runWithFailingInsert(failOnCall = 1)
    subRes.isFailure shouldBe true
    subInfo.availableManifests.keySet shouldBe Set(50)
    subPrior shouldBe true

    val (manRes, manInfo, _, manPrior) = runWithFailingInsert(failOnCall = totalWrites - 1)
    manRes.isFailure shouldBe true
    manInfo.availableManifests.keySet shouldBe Set(50)
    manPrior shouldBe true

    val (metaRes, metaInfo, _, metaPrior) = runWithFailingInsert(failOnCall = totalWrites)
    metaRes.isFailure shouldBe true
    metaInfo.availableManifests.keySet shouldBe Set(50)
    metaPrior shouldBe true

    vStore.close()
  }
}
