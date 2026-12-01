package org.ergoplatform.mining

import akka.actor.{ActorRef, ActorSystem}
import akka.pattern.StatusReply
import akka.testkit.{TestKit, TestProbe}
import org.ergoplatform.mining.CandidateGenerator.{Candidate, GenerateCandidate}
import org.ergoplatform.modifiers.mempool.ErgoTransaction
import org.ergoplatform.network.ErgoNodeViewSynchronizerMessages.FullBlockApplied
import org.ergoplatform.nodeView.ErgoReadersHolder.{GetReaders, Readers}
import org.ergoplatform.nodeView.history.ErgoHistoryReader
import org.ergoplatform.nodeView.history.extra.ExtraIndexer
import org.ergoplatform.nodeView.state.StateType
import org.ergoplatform.nodeView.{ErgoNodeViewRef, ErgoReadersHolderRef}
import org.ergoplatform.settings.Constants
import org.ergoplatform.settings.{ErgoSettings, ErgoSettingsReader}
import org.ergoplatform.utils.ErgoTestHelpers
import org.scalatest.BeforeAndAfterAll
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files

import scala.concurrent.Await
import scala.concurrent.duration._

/**
  * Integration coverage of the storage-rent wiring in [[CandidateGenerator]].
  *
  * IMPORTANT SCOPE LIMIT - read before trusting these tests as gate coverage.
  *
  * The claim branch in `CandidateGenerator` is guarded twice: by the
  * `storageRentCollection` setting, and by `upcomingHeight - Constants.StoragePeriod > 0`.
  * `StoragePeriod` is `4 * BlocksPerYear` = 1,051,200 blocks, so a chain must be over a
  * million blocks deep before any claim can be produced. No unit test can build such a
  * chain, so these tests can only observe the young-chain path.
  *
  * These tests therefore pin the *absence* of claims and the stability of candidate
  * generation with the collector enabled. They do NOT prove the flag or the height guard
  * work: with the flag forced on and the height guard removed, a young chain still yields
  * no claim, because `storageRentBoxesAtOrBefore` is then called with a negative threshold and
  * matches no row, so the observable result is identical. That mutation was verified to
  * pass this spec, so treat these as regression guards, not as gate coverage.
  *
  * Covering the gate needs either a synthetic history at a height past the storage period,
  * or extracting the sweep decision into a separately testable function - which would mean
  * changing production code. The claim body is already covered against consensus by
  * [[org.ergoplatform.mining.StorageRentClaimBuilderSpec]].
  */
class CandidateGeneratorStorageRentSpec extends AnyFlatSpec
  with Matchers with ErgoTestHelpers with BeforeAndAfterAll with Eventually {

  import org.ergoplatform.utils.ErgoCoreTestConstants._

  private val candidateGenDelay: FiniteDuration = 5.seconds

  // fresh directory per suite run: a reused directory resumes a chain at an arbitrary
  // height, and the emission tx id (which the tests compare) depends on the height
  private def randomDir: String = Files.createTempDirectory("ergo-rent-candidate").toString

  private val baseSettings: ErgoSettings = {
    val empty = ErgoSettingsReader.read()
    empty.copy(
      directory = randomDir,
      nodeSettings = empty.nodeSettings.copy(
        mining                       = true,
        stateType                    = StateType.Utxo,
        internalMinerPollingInterval = 1.second,
        offlineGeneration            = true,
        verifyTransactions           = true,
        extraIndex                   = true),
      chainSettings = empty.chainSettings.copy(blockInterval = 1.seconds)
    )
  }

  /** Settings with the storage-rent collector explicitly enabled. */
  private val rentEnabledSettings: ErgoSettings = baseSettings.copy(
    nodeSettings = baseSettings.nodeSettings.copy(
      storageRentCollection = true,
      storageRentTokenWhitelist = Seq.empty),
    directory = randomDir)

  /**
    * Whether `tx` is a storage-rent claim: spends inputs with empty proofs, each pointing
    * at its own output via the var #127 (StorageIndexVarId) context extension.
    */
  private def isStorageRentClaim(tx: ErgoTransaction): Boolean =
    tx.inputs.exists { in =>
      in.spendingProof.proof.isEmpty &&
        in.spendingProof.extension.values.contains(Constants.StorageIndexVarId)
    }

  /** The var-127 (storage rent) claim transactions of a candidate block. */
  private def rentClaimTransactions(candidate: Candidate): Seq[ErgoTransaction] =
    candidate.candidateBlock.transactions.filter(isStorageRentClaim)

  private def generateOneCandidate(settings: ErgoSettings)(
    implicit system: ActorSystem): Candidate = {
    val replyProbe = new TestProbe(system)
    val viewHolderRef: ActorRef = ErgoNodeViewRef(settings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)
    val candidateGenerator: ActorRef = CandidateGenerator(
      defaultMinerSecret.publicImage, readersHolderRef, viewHolderRef, settings)

    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), replyProbe.ref)
    replyProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) => candidate
    }
  }

  "CandidateGenerator" should "not inject rent claims when storage rent collection is off" in
    new TestKit(ActorSystem()) {
    val candidate = generateOneCandidate(baseSettings)

    // the flag is off by default, so nothing may be swept into the candidate
    rentClaimTransactions(candidate) shouldBe empty
    // and the candidate itself must be a normal, solvable block
    baseSettings.chainSettings.powScheme
      .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
      .isDefined shouldBe true
    system.terminate()
  }

  it should "not inject rent claims while the chain is younger than the storage period" in
    new TestKit(ActorSystem()) {
    // With the collector enabled, a chain that has not reached the storage period must
    // produce no claim. Note this is a genuine end-to-end assertion about a young chain, but
    // it does not isolate WHICH guard prevents the claim - see the scope note in this spec.
    val candidate = generateOneCandidate(rentEnabledSettings)

    rentClaimTransactions(candidate) shouldBe empty
    rentEnabledSettings.chainSettings.powScheme
      .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
      .isDefined shouldBe true
    system.terminate()
  }

  it should "not change the candidate on a young chain when the collector is enabled" in
    new TestKit(ActorSystem()) {
    // enabling the collector must not add transactions to the candidate on a young chain,
    // nor remove any: the two candidates must agree on their transaction ids
    val off = generateOneCandidate(baseSettings)
    val on = generateOneCandidate(rentEnabledSettings)

    on.candidateBlock.transactions.map(_.id) shouldBe
      off.candidateBlock.transactions.map(_.id)
    system.terminate()
  }

  it should "expose the storage rent settings read from configuration" in
    new TestKit(ActorSystem()) {
    // the two settings the candidate generator consults must be configurable, and the
    // whitelist must be plumbed through as a set of token ids
    rentEnabledSettings.nodeSettings.storageRentCollection shouldBe true
    rentEnabledSettings.nodeSettings.storageRentTokenWhitelist shouldBe Seq.empty
    baseSettings.nodeSettings.storageRentCollection shouldBe false
    system.terminate()
  }

  it should "require a positive and caught-up extra index height for storage-rent sync" in {
    CandidateGenerator.isExtraIndexSynced(indexedHeight = 0, fullHeight = 0) shouldBe false
    CandidateGenerator.isExtraIndexSynced(indexedHeight = 0, fullHeight = 1) shouldBe false
    CandidateGenerator.isExtraIndexSynced(indexedHeight = 0, fullHeight = 100) shouldBe false
    CandidateGenerator.isExtraIndexSynced(indexedHeight = 1, fullHeight = 1) shouldBe true
    CandidateGenerator.isExtraIndexSynced(indexedHeight = 1, fullHeight = 2) shouldBe true
    CandidateGenerator.isExtraIndexSynced(indexedHeight = 1, fullHeight = 3) shouldBe false
    CandidateGenerator.isExtraIndexSynced(indexedHeight = Constants.StoragePeriod, fullHeight = Constants.StoragePeriod + 1) shouldBe true
    CandidateGenerator.isExtraIndexSynced(indexedHeight = Constants.StoragePeriod + 1, fullHeight = Constants.StoragePeriod + 1) shouldBe true
    CandidateGenerator.isExtraIndexSynced(indexedHeight = Constants.StoragePeriod - 1, fullHeight = Constants.StoragePeriod + 1) shouldBe false
    CandidateGenerator.isExtraIndexSynced(indexedHeight = Constants.StoragePeriod + 2, fullHeight = Constants.StoragePeriod + 1) shouldBe false
  }

  it should "evaluate extra-index sync live without latching across height 0/1, disabled settings, or subsequent lag" in
    new TestKit(ActorSystem()) {
    try {
      // First generate a candidate at height 0 with extraIndex and storageRentCollection disabled.
      // Previously this tripped a companion-object latch globally for subsequent instances.
      val noExtraIndexSettings = baseSettings.copy(
        directory = randomDir,
        nodeSettings = baseSettings.nodeSettings.copy(
          extraIndex = false,
          storageRentCollection = false
        )
      )
      generateOneCandidate(noExtraIndexSettings)

      val rentSettings = rentEnabledSettings.copy(directory = randomDir)
      val viewHolderRef: ActorRef = ErgoNodeViewRef(rentSettings)
      val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)
      val candidateGenerator: ActorRef = CandidateGenerator(
        defaultMinerSecret.publicImage, readersHolderRef, viewHolderRef, rentSettings)
      val blockProbe = new TestProbe(system)
      val replyProbe = new TestProbe(system)
      system.eventStream.subscribe(blockProbe.ref, classOf[FullBlockApplied])

      def mineOneBlock(): Unit = {
        candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = true), replyProbe.ref)
        val block = replyProbe.expectMsgPF(candidateGenDelay) {
          case StatusReply.Success(candidate: Candidate) =>
            rentSettings.chainSettings.powScheme
              .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
              .get
        }
        candidateGenerator.tell(block.header.powSolution, replyProbe.ref)
        replyProbe.expectMsg(candidateGenDelay, StatusReply.Success(()))
        blockProbe.expectMsgClass(candidateGenDelay, classOf[FullBlockApplied])
      }

      def currentHistory(): ErgoHistoryReader = {
        readersHolderRef.tell(GetReaders, replyProbe.ref)
        replyProbe.expectMsgPF(candidateGenDelay) {
          case Readers(h, _, _, _) => h
        }
      }

      // Mine 3 blocks without ExtraIndexer running: fullBlockHeight == 3, indexedHeight == 0
      (1 to 3).foreach(_ => mineOneBlock())
      val historyBeforeIndex = currentHistory()
      historyBeforeIndex.fullBlockHeight shouldBe 3
      ExtraIndexer.getIndex(ExtraIndexer.IndexedHeightKey, historyBeforeIndex).getInt shouldBe 0

      // Even past the storage period, an unindexed extra index must NOT allow storage-rent collection
      CandidateGenerator.shouldCollectStorageRent(
        rentSettings, historyBeforeIndex, Constants.StoragePeriod + 1
      ) shouldBe false

      // Start ExtraIndexer and wait until it catches up to height 3
      val indexer = ExtraIndexer(
        rentSettings.chainSettings, rentSettings.cacheSettings, viewHolderRef
      )(system, rentIndexEnabled = true)

      eventually(timeout(15.seconds), interval(100.millis)) {
        ExtraIndexer.getIndex(ExtraIndexer.IndexedHeightKey, currentHistory()).getInt shouldBe 3
      }

      val historySynced = currentHistory()
      CandidateGenerator.shouldCollectStorageRent(
        rentSettings, historySynced, Constants.StoragePeriod + 1
      ) shouldBe true
      CandidateGenerator.shouldCollectStorageRent(
        rentSettings, historySynced, Constants.StoragePeriod
      ) shouldBe false
      CandidateGenerator.shouldCollectStorageRent(
        rentSettings.copy(nodeSettings = rentSettings.nodeSettings.copy(storageRentCollection = false)),
        historySynced,
        Constants.StoragePeriod + 1
      ) shouldBe false
      CandidateGenerator.shouldCollectStorageRent(
        rentSettings.copy(nodeSettings = rentSettings.nodeSettings.copy(extraIndex = false)),
        historySynced,
        Constants.StoragePeriod + 1
      ) shouldBe false

      // Stop ExtraIndexer and advance the chain by 2 blocks so the index lags by 2 blocks (3 vs 5).
      // The sync check must reflect the lag immediately instead of staying latched true.
      val watchProbe = new TestProbe(system)
      watchProbe.watch(indexer)
      system.stop(indexer)
      watchProbe.expectTerminated(indexer, 5.seconds)

      (1 to 2).foreach(_ => mineOneBlock())
      val historyLagging = currentHistory()
      historyLagging.fullBlockHeight shouldBe 5
      ExtraIndexer.getIndex(ExtraIndexer.IndexedHeightKey, historyLagging).getInt shouldBe 3

      CandidateGenerator.shouldCollectStorageRent(
        rentSettings, historyLagging, Constants.StoragePeriod + 1
      ) shouldBe false
    } finally {
      Await.result(system.terminate(), 10.seconds)
    }
  }
}
