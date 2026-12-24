package org.ergoplatform.mining

import akka.actor.{Actor, ActorRef, ActorSystem, Props}
import akka.pattern.{StatusReply, ask}
import akka.testkit.{TestKit, TestProbe}
import akka.util.Timeout
import org.bouncycastle.util.BigIntegers
import com.google.common.primitives.Longs
import org.ergoplatform.mining.CandidateGenerator.{Candidate, GenerateCandidate}
import org.ergoplatform.modifiers.ErgoFullBlock
import org.ergoplatform.modifiers.history.BlockTransactions
import org.ergoplatform.modifiers.history.extension.Extension
import org.ergoplatform.modifiers.history.header.{Header, HeaderSerializer}
import org.ergoplatform.modifiers.mempool.{ErgoTransaction, UnconfirmedTransaction, UnsignedErgoTransaction}
import org.ergoplatform.network.ErgoNodeViewSynchronizerMessages.{
  ChangedMempool, FullBlockApplied, LocalBlockApplied, NewBlockMined, RemoteBlockApplied, SemanticallyFailedModification
}
import org.ergoplatform.nodeView.ErgoNodeViewHolder.ReceivableMessages.{EliminateTransactions, LocallyGeneratedTransaction}
import org.ergoplatform.nodeView.ErgoReadersHolder.{GetReaders, Readers}
import org.ergoplatform.nodeView.history.{ErgoHistory, ErgoHistoryReader}
import org.ergoplatform.nodeView.mempool.ErgoMemPool
import org.ergoplatform.nodeView.state.{StateType, UtxoState}
import org.ergoplatform.nodeView.wallet.ErgoWalletReader
import org.ergoplatform.nodeView.{ErgoNodeViewRef, ErgoReadersHolderRef, LocallyGeneratedModifier}
import org.ergoplatform.settings.NetworkType.DevNet60
import org.ergoplatform.settings.{ErgoSettings, ErgoSettingsReader}
import org.ergoplatform.utils.ErgoTestHelpers
import org.ergoplatform.utils.generators.ValidBlocksGenerators.{createUtxoState, validFullBlock, validTransactionsFromBoxHolder}
import org.ergoplatform.utils.generators.ChainGenerator.{applyChain, genHeaderChain}
import org.ergoplatform.utils.{HistoryTestHelpers, RandomWrapper}
import org.ergoplatform.validation.MalformedModifierError
import org.ergoplatform.{ErgoBox, ErgoBoxCandidate, ErgoTreePredef, Input}
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import sigma.ast.ErgoTree
import org.scalatest.matchers.should.Matchers
import scorex.util.encode.Base16
import sigma.data.ProveDlog
import sigma.serialization.ErgoTreeSerializer
import sigmastate.crypto.DLogProtocol.DLogProverInput
import scorex.crypto.authds.{ADDigest, SerializedAdProof}
import scorex.crypto.authds.merkle.MerkleProof
import scorex.crypto.hash.{Blake2b256, Digest32}
import scorex.util.serialization.VLQByteBufferReader
import io.circe.Json
import io.circe.syntax._
import java.nio.ByteBuffer

import java.util.concurrent.atomic.AtomicInteger

import scala.collection.concurrent.TrieMap
import scala.concurrent.duration._
import scala.util.{Failure, Try}

class CandidateGeneratorSpec extends AnyFlatSpec with Matchers with ErgoTestHelpers with Eventually {
  import org.ergoplatform.utils.ErgoNodeTestConstants._
  import org.ergoplatform.utils.ErgoCoreTestConstants._

  implicit private val timeout: Timeout = defaultTimeout

  private val newBlockSignal: Class[FullBlockApplied] = classOf[FullBlockApplied]
  private val newBlockDelay: FiniteDuration        = 30.seconds
  private val candidateGenDelay: FiniteDuration    = 3.seconds
  private val blockValidationDelay: FiniteDuration = 2.seconds

  val defaultSettings: ErgoSettings = {
    val empty = ErgoSettingsReader.read()
    val nodeSettings = empty.nodeSettings.copy(
      mining                       = true,
      stateType                    = StateType.Utxo,
      internalMinerPollingInterval = 1.second,
      offlineGeneration            = true,
      verifyTransactions           = true
    )
    val chainSettings = empty.chainSettings.copy(blockInterval = 1.seconds)
    empty.copy(nodeSettings = nodeSettings, chainSettings = chainSettings)
  }

  private val defaultSettings60 = defaultSettings.copy(networkType = DevNet60, directory = defaultSettings.directory + "60")

  private class CountingFakePowScheme(k: Int, n: Int) extends DefaultFakePowScheme(k, n) {
    val validateCalls = new AtomicInteger(0)
    private val validateCallsByHeaderId = TrieMap.empty[String, AtomicInteger]
    private val rejectedHeaderIds = TrieMap.empty[String, Unit]

    def callsFor(header: Header): Int =
      validateCallsByHeaderId.get(header.id).fold(0)(_.get)

    def reject(header: Header): Unit =
      rejectedHeaderIds.put(header.id, ())

    def allow(header: Header): Unit =
      rejectedHeaderIds.remove(header.id)

    override def validate(header: Header): Try[Unit] = {
      validateCalls.incrementAndGet()
      validateCallsByHeaderId.getOrElseUpdate(header.id, new AtomicInteger(0)).incrementAndGet()
      if (rejectedHeaderIds.contains(header.id)) Failure(new Exception("Rejected by test PoW scheme"))
      else super.validate(header)
    }
  }

  it should "provider candidate to internal miner and verify and apply his solution" in new TestKit(
    ActorSystem()
  ) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val viewHolderRef: ActorRef    = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        defaultSettings
      )
    ErgoMiningThread(defaultSettings, candidateGenerator, defaultMinerSecret.w)

    // after applying solution from miner
    testProbe.expectMsgClass(newBlockDelay, newBlockSignal)
    testProbe.expectMsgClass(newBlockDelay, newBlockSignal)
    system.terminate()
  }

  it should "recover when locally mined block is invalidated by node view holder" in new TestKit(
    ActorSystem()
  ) {
    val replyProbe = new TestProbe(system)
    // fake node view holder: solved block is never applied, so solvedBlock stays set
    val viewHolderProbe = new TestProbe(system)

    // real readers holder over real node view holder, needed for candidate generation
    val realViewHolderRef: ActorRef = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef  = ErgoReadersHolderRef(realViewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderProbe.ref,
        defaultSettings
      )

    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), replyProbe.ref)
    val block = replyProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        defaultSettings.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
    }

    candidateGenerator.tell(block.header.powSolution, replyProbe.ref)
    replyProbe.expectMsg(blockValidationDelay, StatusReply.Success(()))

    // block sections were sent to the (fake) node view holder
    viewHolderProbe.expectMsg(LocallyGeneratedModifier(block.header))
    block.mandatoryBlockSections.foreach { section =>
      viewHolderProbe.expectMsg(LocallyGeneratedModifier(section))
    }

    // mining is stalled: new solutions are rejected while solvedBlock is set
    candidateGenerator.tell(block.header.powSolution, replyProbe.ref)
    replyProbe.expectMsgPF(blockValidationDelay) {
      case r: StatusReply[_] if r.isError =>
    }

    // node view holder invalidates the block (e.g. a transaction became invalid)
    val failedTxId = block.blockTransactions.txs.head.id
    val error =
      new MalformedModifierError("tx failed", failedTxId, ErgoTransaction.modifierTypeId)
    system.eventStream.publish(
      SemanticallyFailedModification(BlockTransactions.modifierTypeId, block.blockTransactions.id, error)
    )

    // mining resumes: a new candidate is generated and new solutions are accepted again
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), replyProbe.ref)
    val newBlock = replyProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        defaultSettings.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
    }
    candidateGenerator.tell(newBlock.header.powSolution, replyProbe.ref)
    replyProbe.expectMsg(blockValidationDelay, StatusReply.Success(()))

    system.terminate()
  }

  it should "recover when locally mined block is invalidated by full block id" in new TestKit(
    ActorSystem()
  ) {
    val replyProbe = new TestProbe(system)
    // fake node view holder: solved block is never applied, so solvedBlock stays set
    val viewHolderProbe = new TestProbe(system)

    // real readers holder over real node view holder, needed for candidate generation
    val realViewHolderRef: ActorRef = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef  = ErgoReadersHolderRef(realViewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderProbe.ref,
        defaultSettings
      )

    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), replyProbe.ref)
    val block = replyProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        defaultSettings.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
    }

    candidateGenerator.tell(block.header.powSolution, replyProbe.ref)
    replyProbe.expectMsg(blockValidationDelay, StatusReply.Success(()))

    // block sections were sent to the (fake) node view holder
    viewHolderProbe.expectMsg(LocallyGeneratedModifier(block.header))
    block.mandatoryBlockSections.foreach { section =>
      viewHolderProbe.expectMsg(LocallyGeneratedModifier(section))
    }

    // mining is stalled: new solutions are rejected while solvedBlock is set
    candidateGenerator.tell(block.header.powSolution, replyProbe.ref)
    replyProbe.expectMsgPF(blockValidationDelay) {
      case r: StatusReply[_] if r.isError =>
    }

    // node view holder invalidates the block using full-block typeId and block id
    val failedTxId = block.blockTransactions.txs.head.id
    val error =
      new MalformedModifierError("tx failed", failedTxId, ErgoTransaction.modifierTypeId)
    system.eventStream.publish(
      SemanticallyFailedModification(ErgoFullBlock.modifierTypeId, block.id, error)
    )

    // mining resumes: a new candidate is generated and new solutions are accepted again
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), replyProbe.ref)
    val newBlock = replyProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        defaultSettings.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
    }
    candidateGenerator.tell(newBlock.header.powSolution, replyProbe.ref)
    replyProbe.expectMsg(blockValidationDelay, StatusReply.Success(()))

    system.terminate()
  }

  it should "let multiple miners compete" in new TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val viewHolderRef: ActorRef    = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        defaultSettings
      )

    val m1 = ErgoMiningThread(defaultSettings, candidateGenerator, defaultMinerSecret.w)
    val m2 = ErgoMiningThread(defaultSettings, candidateGenerator, defaultMinerSecret.w)
    val m3 = ErgoMiningThread(defaultSettings, candidateGenerator, defaultMinerSecret.w)

    // after applying solution from miner
    testProbe.expectMsgClass(newBlockDelay, newBlockSignal)
    testProbe.expectMsgClass(newBlockDelay, newBlockSignal)
    testProbe.expectMsgClass(newBlockDelay, newBlockSignal)

    m1.tell(ErgoMiningThread.GetSolvedBlocksCount, testProbe.ref)

    val m1Count =
      testProbe.expectMsgClass(50.millis, classOf[ErgoMiningThread.SolvedBlocksCount])
    m2.tell(ErgoMiningThread.GetSolvedBlocksCount, testProbe.ref)

    val m2Count =
      testProbe.expectMsgClass(50.millis, classOf[ErgoMiningThread.SolvedBlocksCount])
    m3.tell(ErgoMiningThread.GetSolvedBlocksCount, testProbe.ref)

    val m3Count =
      testProbe.expectMsgClass(50.millis, classOf[ErgoMiningThread.SolvedBlocksCount])

    List(m1Count, m2Count, m3Count).map(_.count).sum should be >= 3
    system.terminate()
  }

  it should "cache candidate until newly mined block is applied" in new TestKit(
    ActorSystem()
  ) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val viewHolderRef: ActorRef    = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        defaultSettings
      )

    expectNoMessage(1.second)
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)

    val block = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        defaultSettings.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
    }

    // now block should be cached
    (0 to 20).foreach { _ =>
      candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
      testProbe.expectMsgClass(5.millis, classOf[StatusReply[_]])
    }

    candidateGenerator.tell(block.header.powSolution, testProbe.ref)
    // we fish either for ack or SSM as the order is non-deterministic
    testProbe.fishForMessage(blockValidationDelay) {
      case StatusReply.Success(()) =>
        testProbe.expectMsgPF(candidateGenDelay) {
          case FullBlockApplied(header) if header.id != block.header.parentId =>
        }
        true
      case FullBlockApplied(header) if header.id != block.header.parentId =>
        testProbe.expectMsg(StatusReply.Success(()))
        true
    }

    system.terminate()
  }

  it should "validate current candidate solution only once" in new TestKit(
    ActorSystem()
  ) {
    val testProbe = new TestProbe(system)
    val viewHolderProbe = new TestProbe(system)

    val countingPowScheme = new CountingFakePowScheme(
      defaultSettings.chainSettings.powScheme.k,
      defaultSettings.chainSettings.powScheme.n
    )
    val settingsWithCountingPow = defaultSettings.copy(
      chainSettings = defaultSettings.chainSettings.copy(powScheme = countingPowScheme)
    )

    val viewHolderRef: ActorRef    = ErgoNodeViewRef(settingsWithCountingPow)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderProbe.ref,
        settingsWithCountingPow
      )

    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)

    val block = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        settingsWithCountingPow.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
    }

    countingPowScheme.validateCalls.set(0)
    candidateGenerator.tell(block.header.powSolution, testProbe.ref)
    testProbe.expectMsg(blockValidationDelay, StatusReply.success(()))

    countingPowScheme.validateCalls.get() shouldBe 1
    system.terminate()
  }

  it should "reject malformed nonce lengths without restarting or discarding the candidate" in new TestKit(
    ActorSystem()
  ) {
    val replyProbe = new TestProbe(system)
    val viewHolderProbe = new TestProbe(system)
    val announcementProbe = new TestProbe(system)
    system.eventStream.subscribe(announcementProbe.ref, classOf[NewBlockMined])

    val testSettings = defaultSettings.copy(
      directory = s"${defaultSettings.directory}-malformed-nonce-${System.nanoTime()}"
    )
    val realViewHolder = ErgoNodeViewRef(testSettings)
    val readers = ErgoReadersHolderRef(realViewHolder)
    val generator = CandidateGenerator(
      defaultMinerSecret.publicImage,
      readers,
      viewHolderProbe.ref,
      testSettings
    )

    try {
      generator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), replyProbe.ref)
      val candidate = replyProbe.expectMsgPF(candidateGenDelay) {
        case StatusReply.Success(c: Candidate) => c
      }
      val validBlock = testSettings.chainSettings.powScheme
        .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
        .get

      Seq(0, 1, 9).foreach { nonceLength =>
        val malformedSolution = validBlock.header.powSolution.copy(
          n = Array.fill[Byte](nonceLength)(1)
        )
        generator.tell(malformedSolution, replyProbe.ref)
        replyProbe.expectMsgPF(blockValidationDelay) {
          case StatusReply.Error(error) =>
            error.getMessage should include("nonce")
            error.getMessage should include("8")
        }
        viewHolderProbe.expectNoMessage(100.millis)
        announcementProbe.expectNoMessage(100.millis)

        generator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), replyProbe.ref)
        val cachedCandidate = replyProbe.expectMsgPF(candidateGenDelay) {
          case StatusReply.Success(c: Candidate) => c
        }
        cachedCandidate should be theSameInstanceAs candidate
      }

      generator.tell(validBlock.header.powSolution, replyProbe.ref)
      replyProbe.expectMsg(blockValidationDelay, StatusReply.success(()))
      announcementProbe.expectMsg(NewBlockMined(validBlock.header, validBlock.blockSections))
      viewHolderProbe.expectMsg(LocallyGeneratedModifier(validBlock.header))
      validBlock.mandatoryBlockSections.foreach { section =>
        viewHolderProbe.expectMsg(LocallyGeneratedModifier(section))
      }
    } finally {
      TestKit.shutdownActorSystem(system)
    }
  }

  it should "reject an invalid first solution without restarting or discarding the candidate" in new TestKit(
    ActorSystem()
  ) {
    val replyProbe = new TestProbe(system)
    val viewHolderProbe = new TestProbe(system)
    val announcementProbe = new TestProbe(system)
    system.eventStream.subscribe(announcementProbe.ref, classOf[NewBlockMined])
    val powScheme = new CountingFakePowScheme(
      defaultSettings.chainSettings.powScheme.k,
      defaultSettings.chainSettings.powScheme.n
    )
    val testSettings = defaultSettings.copy(
      chainSettings = defaultSettings.chainSettings.copy(powScheme = powScheme),
      directory = s"${defaultSettings.directory}-invalid-first-${System.nanoTime()}"
    )
    val realViewHolder = ErgoNodeViewRef(testSettings)
    val readers = ErgoReadersHolderRef(realViewHolder)
    val generator = CandidateGenerator(
      defaultMinerSecret.publicImage, readers, viewHolderProbe.ref, testSettings
    )
    try {
      generator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), replyProbe.ref)
      val candidate = replyProbe.expectMsgPF(candidateGenDelay) {
        case StatusReply.Success(c: Candidate) => c
      }
      val block = powScheme.proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000).get
      powScheme.reject(block.header)
      val callsBefore = powScheme.callsFor(block.header)

      generator.tell(block.header.powSolution, replyProbe.ref)
      replyProbe.expectMsgPF(blockValidationDelay) {
        case StatusReply.Error(error) =>
          error.getMessage should include("no previous candidate available")
          error.getMessage should include("Rejected by test PoW scheme")
          error.getCause should not be null
          error.getCause.getMessage shouldBe "Rejected by test PoW scheme"
      }
      powScheme.callsFor(block.header) - callsBefore shouldBe 1
      viewHolderProbe.expectNoMessage(100.millis)
      announcementProbe.expectNoMessage(100.millis)

      generator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), replyProbe.ref)
      val cached = replyProbe.expectMsgPF(candidateGenDelay) {
        case StatusReply.Success(c: Candidate) => c
      }
      cached should be theSameInstanceAs candidate

      powScheme.allow(block.header)
      generator.tell(block.header.powSolution, replyProbe.ref)
      replyProbe.expectMsg(blockValidationDelay, StatusReply.success(()))
      powScheme.callsFor(block.header) - callsBefore shouldBe 2
      announcementProbe.expectMsg(NewBlockMined(block.header, block.blockSections))
      viewHolderProbe.expectMsg(LocallyGeneratedModifier(block.header))
      block.mandatoryBlockSections.foreach { section =>
        viewHolderProbe.expectMsg(LocallyGeneratedModifier(section))
      }
    } finally {
      TestKit.shutdownActorSystem(system)
    }
  }

  it should "reject both invalid candidates after validating each once" in new TestKit(
    ActorSystem()
  ) {
    val testProbe = new TestProbe(system)
    val viewHolderProbe = new TestProbe(system)
    val announcementProbe = new TestProbe(system)
    system.eventStream.subscribe(announcementProbe.ref, classOf[NewBlockMined])

    val countingPowScheme = new CountingFakePowScheme(
      defaultSettings.chainSettings.powScheme.k,
      defaultSettings.chainSettings.powScheme.n
    )
    val settingsWithCountingPow = defaultSettings.copy(
      chainSettings = defaultSettings.chainSettings.copy(powScheme = countingPowScheme)
    )

    val viewHolderRef: ActorRef    = ErgoNodeViewRef(settingsWithCountingPow)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderProbe.ref,
        settingsWithCountingPow
      )

    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)

    val previousBlock = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        settingsWithCountingPow.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
    }

    expectNoMessage(10.millis)
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = true), testProbe.ref)

    val currentCandidate = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) => candidate
    }
    val currentBlockWithPreviousSolution =
      CandidateGenerator.completeBlock(currentCandidate.candidateBlock, previousBlock.header.powSolution)
    currentBlockWithPreviousSolution.header.id shouldNot be(previousBlock.header.id)
    countingPowScheme.reject(currentBlockWithPreviousSolution.header)
    countingPowScheme.reject(previousBlock.header)

    val currentHeaderCallsBefore = countingPowScheme.callsFor(currentBlockWithPreviousSolution.header)
    val previousHeaderCallsBefore = countingPowScheme.callsFor(previousBlock.header)

    candidateGenerator.tell(previousBlock.header.powSolution, testProbe.ref)
    testProbe.expectMsgPF(blockValidationDelay) {
      case StatusReply.Error(error) =>
        error.getMessage shouldBe "Invalid block mined: Rejected by test PoW scheme"
    }
    viewHolderProbe.expectNoMessage(100.millis)
    announcementProbe.expectNoMessage(100.millis)
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val regenerated = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) => candidate
    }
    (regenerated eq currentCandidate) shouldBe false

    countingPowScheme.callsFor(currentBlockWithPreviousSolution.header) - currentHeaderCallsBefore shouldBe 1
    countingPowScheme.callsFor(previousBlock.header) - previousHeaderCallsBefore shouldBe 1
    system.terminate()
  }

  it should "regenerate candidate periodically" in new TestKit(
    ActorSystem()
  ) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val settingsWithShortRegeneration: ErgoSettings =
      ErgoSettingsReader.read()
        .copy(
          nodeSettings = defaultSettings.nodeSettings
            .copy(blockCandidateGenerationInterval = 1.millis),
          chainSettings =
            ErgoSettingsReader.read().chainSettings.copy(blockInterval = 1.seconds)
        )

    val viewHolderRef: ActorRef =
      ErgoNodeViewRef(settingsWithShortRegeneration)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        settingsWithShortRegeneration
      )

    val readers: Readers = await((readersHolderRef ? GetReaders).mapTo[Readers])

    // generate block to use reward as our tx input
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        val block = settingsWithShortRegeneration.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
        candidateGenerator.tell(block.header.powSolution, testProbe.ref)
        // we fish either for ack or SSM as the order is non-deterministic
        testProbe.fishForMessage(blockValidationDelay) {
          case StatusReply.Success(()) =>
            testProbe.expectMsgPF(candidateGenDelay) {
              case FullBlockApplied(header) if header.id != block.header.parentId =>
            }
            true
          case FullBlockApplied(header) if header.id != block.header.parentId =>
            testProbe.expectMsg(StatusReply.Success(()))
            true
        }
    }

    // build new transaction that uses miner's reward as input
    val prop: ProveDlog =
      DLogProverInput(BigIntegers.fromUnsignedByteArray("test".getBytes())).publicImage
    val newlyMinedBlock    = readers.h.bestFullBlockOpt.get
    val rewardBox: ErgoBox = newlyMinedBlock.transactions.last.outputs.last
    rewardBox.propositionBytes shouldBe ErgoTreePredef
      .rewardOutputScript(emission.settings.minerRewardDelay, defaultMinerPk)
      .bytes
    val input = Input(rewardBox.id, emptyProverResult)

    val outputs = IndexedSeq(
      new ErgoBoxCandidate(rewardBox.value, ErgoTree.fromSigmaBoolean(prop), readers.s.stateContext.currentHeight)
    )
    val unsignedTx = new UnsignedErgoTransaction(IndexedSeq(input), IndexedSeq(), outputs)

    val tx = ErgoTransaction(
      defaultProver
        .sign(unsignedTx, IndexedSeq(rewardBox), IndexedSeq(), readers.s.stateContext)
        .get
    )

    // candidate should be regenerated immediately after a mempool change
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        // this triggers mempool change that triggers candidate regeneration
        viewHolderRef ! LocallyGeneratedTransaction(UnconfirmedTransaction(tx, None))
        expectNoMessage(candidateGenDelay)
        candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
        testProbe.expectMsgPF(candidateGenDelay) {
          case StatusReply.Success(regeneratedCandidate: Candidate) =>
            // regeneratedCandidate now contains new transaction
            regeneratedCandidate.candidateBlock shouldNot be(
              candidate.candidateBlock
            )
        }
    }
    system.terminate()
  }

  it should "accept solution for previous candidate after regeneration" in new TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val settingsWithShortRegeneration: ErgoSettings =
      ErgoSettingsReader.read()
        .copy(
          nodeSettings = defaultSettings.nodeSettings
            .copy(blockCandidateGenerationInterval = 1.millis),
          chainSettings =
            ErgoSettingsReader.read().chainSettings.copy(blockInterval = 1.seconds)
        )

    val viewHolderRef: ActorRef =
      ErgoNodeViewRef(settingsWithShortRegeneration)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        settingsWithShortRegeneration
      )

    val readers: Readers = await((readersHolderRef ? GetReaders).mapTo[Readers])

    val powScheme = settingsWithShortRegeneration.chainSettings.powScheme

    // generate block to use reward as our tx input
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        val block = powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
        candidateGenerator.tell(block.header.powSolution, testProbe.ref)
        // we fish either for ack or SSM as the order is non-deterministic
        testProbe.fishForMessage(blockValidationDelay) {
          case StatusReply.Success(()) =>
            testProbe.expectMsgPF(candidateGenDelay) {
              case FullBlockApplied(header) if header.id != block.header.parentId =>
            }
            true
          case FullBlockApplied(header) if header.id != block.header.parentId =>
            testProbe.expectMsg(StatusReply.Success(()))
            true
        }
    }

    // build new transaction that uses miner's reward as input
    val prop: ProveDlog =
      DLogProverInput(BigIntegers.fromUnsignedByteArray("test".getBytes())).publicImage
    val newlyMinedBlock    = readers.h.bestFullBlockOpt.get
    val rewardBox: ErgoBox = newlyMinedBlock.transactions.last.outputs.last
    rewardBox.propositionBytes shouldBe ErgoTreePredef
      .rewardOutputScript(emission.settings.minerRewardDelay, defaultMinerPk)
      .bytes
    val input = Input(rewardBox.id, emptyProverResult)

    val outputs = IndexedSeq(
      new ErgoBoxCandidate(rewardBox.value, ErgoTree.fromSigmaBoolean(prop), readers.s.stateContext.currentHeight)
    )
    val unsignedTx = new UnsignedErgoTransaction(IndexedSeq(input), IndexedSeq(), outputs)

    val tx = ErgoTransaction(
      defaultProver
        .sign(unsignedTx, IndexedSeq(rewardBox), IndexedSeq(), readers.s.stateContext)
        .get
    )

    // candidate should be regenerated immediately after a mempool change
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>

        // solve a block

        val block = powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get

        // this triggers mempool change that triggers candidate regeneration
        viewHolderRef ! LocallyGeneratedTransaction(UnconfirmedTransaction(tx, None))
        expectNoMessage(candidateGenDelay)
        candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
        testProbe.expectMsgPF(candidateGenDelay) {
          case StatusReply.Success(regeneratedCandidate: Candidate) =>
            // regeneratedCandidate now contains new transaction
            regeneratedCandidate.candidateBlock shouldNot be(
              candidate.candidateBlock
            )
        }

        // we are submitting solution for previous candidate
        candidateGenerator.tell(block.header.powSolution, testProbe.ref)
        // we fish either for ack or SSM as the order is non-deterministic
        testProbe.fishForMessage(blockValidationDelay) {
          case StatusReply.Success(()) =>
            testProbe.expectMsgPF(candidateGenDelay) {
              case FullBlockApplied(header) if header.id != block.header.parentId =>
            }
            true
          case FullBlockApplied(header) if header.id != block.header.parentId =>
            testProbe.expectMsg(StatusReply.Success(()))
            true
        }
    }
    system.terminate()
  }

  it should "pool transactions should be removed from pool when block is mined" in new TestKit(
    ActorSystem()
  ) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)
    val viewHolderRef: ActorRef    = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        defaultSettings
      )

    val readers: Readers = await((readersHolderRef ? GetReaders).mapTo[Readers])

    val history: ErgoHistoryReader = readers.h
    val startBlock: Option[Header] = history.bestHeaderOpt

    // generate block to use reward as our tx input
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        val block = defaultSettings.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
        // let's pretend we are mining at least a bit so it is realistic
        expectNoMessage(200.millis)
        candidateGenerator.tell(block.header.powSolution, testProbe.ref)

        // we fish either for ack or SSM as the order is non-deterministic
        testProbe.fishForMessage(blockValidationDelay) {
          case StatusReply.Success(()) =>
            testProbe.expectMsgPF(candidateGenDelay) {
              case FullBlockApplied(header) if header.id != block.header.parentId =>
            }
            true
          case FullBlockApplied(header) if header.id != block.header.parentId =>
            testProbe.expectMsg(StatusReply.Success(()))
            true
        }
    }

    // build new transaction that uses miner's reward as input
    val prop: ProveDlog =
      DLogProverInput(BigIntegers.fromUnsignedByteArray("test".getBytes())).publicImage
    val newlyMinedBlock    = readers.h.bestFullBlockOpt.get
    val rewardBox: ErgoBox = newlyMinedBlock.transactions.last.outputs.last
    rewardBox.propositionBytes shouldBe ErgoTreePredef
      .rewardOutputScript(emission.settings.minerRewardDelay, defaultMinerPk)
      .bytes
    val input = Input(rewardBox.id, emptyProverResult)

    val outputs = IndexedSeq(
      new ErgoBoxCandidate(rewardBox.value, ErgoTree.fromSigmaBoolean(prop), readers.s.stateContext.currentHeight)
    )
    val unsignedTx = new UnsignedErgoTransaction(IndexedSeq(input), IndexedSeq(), outputs)

    val tx = ErgoTransaction(
      defaultProver
        .sign(unsignedTx, IndexedSeq(rewardBox), IndexedSeq(), readers.s.stateContext)
        .get
    )

    testProbe.expectNoMessage(200.millis)
    // mine a block with that transaction
    candidateGenerator.tell(GenerateCandidate(Seq(tx), reply = true, forced = false), testProbe.ref)
    testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        val block = defaultSettings.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
        testProbe.expectNoMessage(200.millis)
        candidateGenerator.tell(block.header.powSolution, testProbe.ref)

        // we fish either for ack or SSM as the order is non-deterministic
        testProbe.fishForMessage(blockValidationDelay) {
          case StatusReply.Success(()) =>
            testProbe.expectMsgPF(candidateGenDelay) {
              case FullBlockApplied(header) if header.id != block.header.parentId =>
            }
            true
          case FullBlockApplied(header) if header.id != block.header.parentId =>
            testProbe.expectMsg(StatusReply.Success(()))
            true
        }
    }

    // new transaction should be cleared from pool after applying new block
    await((readersHolderRef ? GetReaders).mapTo[Readers]).m.size shouldBe 0

    // validate total amount of transactions created
    val blocks: IndexedSeq[ErgoFullBlock] = readers.h
      .chainToHeader(startBlock, readers.h.bestHeaderOpt.get)
      ._2
      .headers
      .flatMap(readers.h.getFullBlock)
      .filter(_.blockTransactions.transactions.map(_.id).contains(tx.id))
    val txs: Seq[ErgoTransaction] = blocks.flatMap(_.blockTransactions.transactions)
    txs should have length 2 // 1 reward and one regular tx, no fee collection tx
    system.terminate()
  }

  it should "6.0 pool transactions should be added to 6.0 block" in new TestKit(
    ActorSystem()
  ) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)
    val viewHolderRef: ActorRef    = ErgoNodeViewRef(defaultSettings60)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        defaultSettings60
      )

    val readers: Readers = await((readersHolderRef ? GetReaders).mapTo[Readers])

    val history: ErgoHistoryReader = readers.h
    val startBlock: Option[Header] = history.bestHeaderOpt

    // generate block to use reward as our tx input
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        val block = defaultSettings.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
        // let's pretend we are mining at least a bit so it is realistic
        expectNoMessage(200.millis)
        candidateGenerator.tell(block.header.powSolution, testProbe.ref)

        // we fish either for ack or SSM as the order is non-deterministic
        testProbe.fishForMessage(blockValidationDelay) {
          case StatusReply.Success(()) =>
            testProbe.expectMsgPF(candidateGenDelay) {
              case FullBlockApplied(header) if header.id != block.header.parentId =>
            }
            true
          case FullBlockApplied(header) if header.id != block.header.parentId =>
            testProbe.expectMsg(StatusReply.Success(()))
            true
        }
    }

    // build new transaction that uses miner's reward as input
    val newlyMinedBlock    = readers.h.bestFullBlockOpt.get

    val rewardBox: ErgoBox = newlyMinedBlock.transactions.last.outputs.last
    rewardBox.propositionBytes shouldBe ErgoTreePredef
      .rewardOutputScript(emission.settings.minerRewardDelay, defaultMinerPk)
      .bytes
    val input = Input(rewardBox.id, emptyProverResult)


    // sigmaProp(Global.serialize(2).size > 0)
    val bs = "1b110204040400d191b1dc6a03dd0173007301"
    val tree = ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(Base16.decode(bs).get)

    val outputs = IndexedSeq(
      new ErgoBoxCandidate(rewardBox.value, tree, readers.s.stateContext.currentHeight)
    )
    val unsignedTx = new UnsignedErgoTransaction(IndexedSeq(input), IndexedSeq(), outputs)

    val tx = ErgoTransaction(
      defaultProver
        .sign(unsignedTx, IndexedSeq(rewardBox), IndexedSeq(), readers.s.stateContext)
        .get
    )

    val spendingBox = tx.outputs.head
    val o2 = new ErgoBoxCandidate(spendingBox.value, tree, spendingBox.creationHeight, spendingBox.additionalTokens, spendingBox.additionalRegisters)
    val tx2 = tx.copy(
      inputs = IndexedSeq(new Input(spendingBox.id, emptyProverResult)),
      outputCandidates = IndexedSeq(o2))

    testProbe.expectNoMessage(200.millis)
    // mine a block with that transaction
    candidateGenerator.tell(GenerateCandidate(Seq(tx, tx2), reply = true, forced = false), testProbe.ref)
    testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        val block = defaultSettings.chainSettings.powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
        testProbe.expectNoMessage(200.millis)
        candidateGenerator.tell(block.header.powSolution, testProbe.ref)

        // we fish either for ack or SSM as the order is non-deterministic
        testProbe.fishForMessage(blockValidationDelay) {
          case StatusReply.Success(()) =>
            testProbe.expectMsgPF(candidateGenDelay) {
              case FullBlockApplied(header) if header.id != block.header.parentId =>
            }
            true
          case FullBlockApplied(header) if header.id != block.header.parentId =>
            testProbe.expectMsg(StatusReply.Success(()))
            true
        }
    }

    // new transactions should be cleared from pool after applying new block
    await((readersHolderRef ? GetReaders).mapTo[Readers]).m.size shouldBe 0

    // validate total amount of transactions created
    val blocks: IndexedSeq[ErgoFullBlock] = readers.h
      .chainToHeader(startBlock, readers.h.bestHeaderOpt.get)
      ._2
      .headers
      .flatMap(readers.h.getFullBlock)
      .filter(_.blockTransactions.transactions.map(_.id).contains(tx.id))

    val txs: Seq[ErgoTransaction] = blocks.flatMap(_.blockTransactions.transactions)

    txs should have length 3 // 1 rewards and two regular txs, no fee collection

    system.terminate()
  }

  it should "use custom miner public key when provided via optPk" in new TestKit(ActorSystem()) {
    import sigmastate.crypto.DLogProtocol.DLogProverInput
    import org.bouncycastle.util.BigIntegers

    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val viewHolderRef: ActorRef = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        defaultSettings
      )

    // Generate custom key pair
    val customKey = DLogProverInput(BigIntegers.fromUnsignedByteArray("custom_test_key".getBytes()))
    val customPk = customKey.publicImage

    // Request candidate with custom public key
    candidateGenerator.tell(
      GenerateCandidate(Seq.empty, reply = true, forced = false, optPk = Some(customPk)),
      testProbe.ref
    )

    val candidate = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // Verify candidate was generated successfully
    candidate should not be null
    candidate.candidateBlock should not be null
    candidate.externalVersion.pk shouldBe customPk
    
    system.terminate()
  }

  it should "use the candidate key for a v2 solution without pk" in new TestKit(
    ActorSystem()
  ) {
    val replyProbe = new TestProbe(system)
    val viewHolderProbe = new TestProbe(system)
    val realViewHolderRef: ActorRef = ErgoNodeViewRef(defaultSettings60)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(realViewHolderRef)
    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderProbe.ref,
        defaultSettings60
      )

    val customMiner =
      DLogProverInput(BigIntegers.fromUnsignedByteArray("external_v2_miner".getBytes()))
    val customPk = customMiner.publicImage
    customPk should not be defaultMinerSecret.publicImage

    candidateGenerator.tell(
      GenerateCandidate(Seq.empty, reply = true, forced = false, optPk = Some(customPk)),
      replyProbe.ref
    )
    val candidate = replyProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }
    candidate.externalVersion.pk shouldBe customPk

    val minedBlock = defaultSettings60.chainSettings.powScheme
      .proveCandidate(candidate.candidateBlock, customMiner.w, 0, 1000)
      .get
    val solutionWithoutPk =
      minedBlock.header.powSolution.copy(pk = AutolykosSolution.pkForV2)
    candidateGenerator.tell(solutionWithoutPk, replyProbe.ref)

    replyProbe.expectMsg(blockValidationDelay, StatusReply.Success(()))
    val submittedHeader = viewHolderProbe.expectMsgPF(blockValidationDelay) {
      case LocallyGeneratedModifier(header: Header) => header
    }
    submittedHeader.powSolution.pk shouldBe customPk.value

    system.terminate()
  }

  it should "use the previous candidate key for a v2 solution without pk" in new TestKit(
    ActorSystem()
  ) {
    val replyProbe = new TestProbe(system)
    val viewHolderProbe = new TestProbe(system)
    val acceptedHeaderId = new java.util.concurrent.atomic.AtomicReference[Option[String]](None)
    val basePow = defaultSettings60.chainSettings.powScheme
    val gatedPow = new DefaultFakePowScheme(basePow.k, basePow.n) {
      override def validate(header: Header): Try[Unit] =
        if (acceptedHeaderId.get().forall(_ == header.id.toString)) scala.util.Success(())
        else Failure(new IllegalArgumentException("Not the previous candidate header"))
    }
    val settings = defaultSettings60.copy(
      chainSettings = defaultSettings60.chainSettings.copy(powScheme = gatedPow)
    )
    val realViewHolderRef: ActorRef = ErgoNodeViewRef(settings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(realViewHolderRef)
    val candidateGenerator: ActorRef = CandidateGenerator(
      defaultMinerSecret.publicImage,
      readersHolderRef,
      viewHolderProbe.ref,
      settings
    )

    val previousMiner =
      DLogProverInput(BigIntegers.fromUnsignedByteArray("external_previous_v2_miner".getBytes()))
    val previousPk = previousMiner.publicImage
    previousPk should not be defaultMinerSecret.publicImage

    candidateGenerator.tell(
      GenerateCandidate(Seq.empty, reply = true, forced = false, optPk = Some(previousPk)),
      replyProbe.ref
    )
    val previous = replyProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }
    previous.externalVersion.pk shouldBe previousPk

    candidateGenerator.tell(
      GenerateCandidate(Seq.empty, reply = true, forced = false),
      replyProbe.ref
    )
    val current = replyProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }
    current.externalVersion.pk shouldBe defaultMinerSecret.publicImage

    val minedPrevious = gatedPow.proveCandidate(previous.candidateBlock, previousMiner.w, 0, 1000).get
    val solutionWithoutPk = minedPrevious.header.powSolution.copy(pk = AutolykosSolution.pkForV2)
    val expectedPrevious = CandidateGenerator.completeBlock(
      previous.candidateBlock,
      minedPrevious.header.powSolution
    )
    val currentAttempt = CandidateGenerator.completeBlock(
      current.candidateBlock,
      solutionWithoutPk.copy(pk = current.externalVersion.pk.value)
    )
    currentAttempt.id should not be expectedPrevious.id
    acceptedHeaderId.set(Some(expectedPrevious.id.toString))
    candidateGenerator.tell(solutionWithoutPk, replyProbe.ref)

    replyProbe.expectMsg(blockValidationDelay, StatusReply.Success(()))
    val submittedHeader = viewHolderProbe.expectMsgPF(blockValidationDelay) {
      case LocallyGeneratedModifier(header: Header) => header
    }
    submittedHeader.id shouldBe expectedPrevious.header.id
    submittedHeader.powSolution.pk shouldBe previousPk.value

    system.terminate()
  }

  it should "use default minerPk when optPk is None" in new TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val viewHolderRef: ActorRef = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        defaultSettings
      )

    candidateGenerator.tell(
      GenerateCandidate(Seq.empty, reply = true, forced = false, optPk = None),
      testProbe.ref
    )

    val candidate = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // Candidate should be generated successfully with default minerPk
    candidate should not be null
    candidate.candidateBlock should not be null
    candidate.externalVersion.pk shouldBe defaultMinerSecret.publicImage

    system.terminate()
  }

  it should "generate different candidates for different optPk values" in new TestKit(ActorSystem()) {
    import sigmastate.crypto.DLogProtocol.DLogProverInput
    import org.bouncycastle.util.BigIntegers

    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val viewHolderRef: ActorRef = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        defaultSettings
      )

    // Generate custom key pair
    val customKey = DLogProverInput(BigIntegers.fromUnsignedByteArray("another_test_key".getBytes()))
    val customPk = customKey.publicImage

    // Get candidate with default pk
    candidateGenerator.tell(
      GenerateCandidate(Seq.empty, reply = true, forced = false, optPk = None),
      testProbe.ref
    )
    val candidate1 = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // Get candidate with custom pk
    candidateGenerator.tell(
      GenerateCandidate(Seq.empty, reply = true, forced = false, optPk = Some(customPk)),
      testProbe.ref
    )
    val candidate2 = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // Both candidates should be generated successfully
    candidate1 should not be null
    candidate2 should not be null
    candidate1.externalVersion.pk shouldBe defaultMinerSecret.publicImage
    candidate2.externalVersion.pk shouldBe customPk
    candidate1.externalVersion.pk should not be candidate2.externalVersion.pk

    system.terminate()
  }

  it should "handle optPk with empty transactions" in new TestKit(ActorSystem()) {
    import sigmastate.crypto.DLogProtocol.DLogProverInput
    import org.bouncycastle.util.BigIntegers

    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val viewHolderRef: ActorRef = ErgoNodeViewRef(defaultSettings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        defaultSettings
      )

    // Generate custom key pair
    val customKey = DLogProverInput(BigIntegers.fromUnsignedByteArray("tx_test_key".getBytes()))
    val customPk = customKey.publicImage

    // Request candidate with custom pk and empty transactions
    candidateGenerator.tell(
      GenerateCandidate(Seq.empty, reply = true, forced = false, optPk = Some(customPk)),
      testProbe.ref
    )

    val candidate = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // Candidate should be generated successfully
    candidate should not be null
    candidate.txsToInclude shouldBe empty

    system.terminate()
  }

  it should "ignore cached candidate when forced = true" in new TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val testDir = s"${defaultSettings.directory}-ignore-cache-${System.currentTimeMillis()}"
    // Long interval: a mempool change after the block application must not regenerate
    // the candidate behind the test's back, only forced = true does.
    val settingsWithLongRegeneration: ErgoSettings =
      ErgoSettingsReader.read()
        .copy(
          nodeSettings = defaultSettings.nodeSettings
            .copy(blockCandidateGenerationInterval = 1.hour),
          chainSettings =
            ErgoSettingsReader.read().chainSettings.copy(blockInterval = 1.seconds),
          directory = testDir
        )

    val viewHolderRef: ActorRef = ErgoNodeViewRef(settingsWithLongRegeneration)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        settingsWithLongRegeneration
      )

    val powScheme = settingsWithLongRegeneration.chainSettings.powScheme

    // First mine a block to establish chain (needed for avg mining time calculation)
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val initCandidate = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }
    val initBlock = powScheme
      .proveCandidate(initCandidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
      .get
    candidateGenerator.tell(initBlock.header.powSolution, testProbe.ref)
    // Wait for both the direct mining ACK and the async local block application
    var ackSeen = false
    var appliedSeen = false
    testProbe.fishForMessage(blockValidationDelay) {
      case StatusReply.Success(()) =>
        ackSeen = true
        ackSeen && appliedSeen
      case FullBlockApplied(header) if header.id == initBlock.header.id =>
        appliedSeen = true
        ackSeen && appliedSeen
      case _ => false
    }

    // The generator drops its cached candidate when it gets the applied block. Wait for a
    // candidate built on that block, so the cache does not change in the checks below.
    val candidate1 = eventually(timeout(candidateGenDelay), interval(100.millis)) {
      candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
      val candidate = testProbe.expectMsgPF(candidateGenDelay) {
        case StatusReply.Success(c: Candidate) => c
      }
      candidate.candidateBlock.parentOpt.map(_.id) shouldBe Some(initBlock.header.id)
      candidate
    }

    // Request with forced = false should return cached candidate immediately
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val candidate2 = testProbe.expectMsgPF(100.millis) {
      case StatusReply.Success(c: Candidate) => c
    }
    // Should be the exact same cached candidate
    candidate2.candidateBlock.timestamp shouldBe candidate1.candidateBlock.timestamp

    // Request with forced = true should bypass cache and regenerate
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = true), testProbe.ref)
    val candidate3 = testProbe.fishForMessage(candidateGenDelay) {
      case StatusReply.Success(_: Candidate) => true
      case _: FullBlockApplied => false
    } match {
      case StatusReply.Success(c: Candidate) => c
    }

    // candidate3 should have timestamp >= candidate1 (regenerated, possibly same or newer)
    candidate3.candidateBlock.timestamp should be >= candidate1.candidateBlock.timestamp

    system.terminate()
  }

  it should "preserve previous candidate when forced regeneration occurs" in new TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val testDir = s"${defaultSettings.directory}-preserve-candidate-${System.currentTimeMillis()}"
    val settingsWithShortRegeneration: ErgoSettings =
      ErgoSettingsReader.read()
        .copy(
          nodeSettings = defaultSettings.nodeSettings
            .copy(blockCandidateGenerationInterval = 1.millis),
          chainSettings =
            ErgoSettingsReader.read().chainSettings.copy(blockInterval = 1.seconds),
          directory = testDir
        )

    val viewHolderRef: ActorRef = ErgoNodeViewRef(settingsWithShortRegeneration)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        settingsWithShortRegeneration
      )

    val powScheme = settingsWithShortRegeneration.chainSettings.powScheme

    // First mine a block to establish chain (needed for avg mining time calculation)
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val initCandidate = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }
    val initBlock = powScheme
      .proveCandidate(initCandidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
      .get
    candidateGenerator.tell(initBlock.header.powSolution, testProbe.ref)
    // Wait for both the direct mining ACK and the async local block application
    var ackSeen = false
    var appliedSeen = false
    testProbe.fishForMessage(blockValidationDelay) {
      case StatusReply.Success(()) =>
        ackSeen = true
        ackSeen && appliedSeen
      case FullBlockApplied(header) if header.id == initBlock.header.id =>
        appliedSeen = true
        ackSeen && appliedSeen
      case _ => false
    }

    // Get first candidate after chain is established
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val candidate1 = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // Force regeneration - this should preserve candidate1 as cachedPreviousCandidate
    val candidate2 = eventually(timeout(candidateGenDelay), interval(100.millis)) {
      candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = true), testProbe.ref)
      testProbe.expectMsgPF(500.millis) {
        case StatusReply.Success(c: Candidate) => c
      }
    }

    // candidate2 should be different from candidate1 (regenerated)
    candidate2.candidateBlock.timestamp should be >= candidate1.candidateBlock.timestamp

    // Solve a block using candidate1 (the "previous" candidate)
    val solvedBlock = powScheme
      .proveCandidate(candidate1.candidateBlock, defaultMinerSecret.w, 0, 1000)
      .get

    // Submit solution - should succeed because candidate1 should be in cachedPreviousCandidate
    candidateGenerator.tell(solvedBlock.header.powSolution, testProbe.ref)

    // CandidateGenerator should accept the solution against cachedPreviousCandidate.
    testProbe.expectMsgPF(blockValidationDelay) {
      case StatusReply.Success(()) =>
    }

    system.terminate()
  }

  it should "handle multiple consecutive forced regenerations correctly" in new TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    // Use unique directory to avoid state conflicts
    val testDir = s"${defaultSettings.directory}-multi-forced-${System.currentTimeMillis()}"
    val settingsWithShortRegeneration: ErgoSettings =
      ErgoSettingsReader.read()
        .copy(
          nodeSettings = defaultSettings.nodeSettings
            .copy(blockCandidateGenerationInterval = 1.millis),
          chainSettings =
            ErgoSettingsReader.read().chainSettings.copy(blockInterval = 1.seconds),
          directory = testDir
        )

    val viewHolderRef: ActorRef = ErgoNodeViewRef(settingsWithShortRegeneration)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        settingsWithShortRegeneration
      )

    val powScheme = settingsWithShortRegeneration.chainSettings.powScheme

    // First mine a block to establish chain
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val initCandidate = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }
    val initBlock = powScheme
      .proveCandidate(initCandidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
      .get
    candidateGenerator.tell(initBlock.header.powSolution, testProbe.ref)
    // Wait for both StatusReply and FullBlockApplied messages
    testProbe.fishForMessage(blockValidationDelay) {
      case StatusReply.Success(()) => true
      case _: FullBlockApplied => true
      case _ => false
    }
    // Try to consume the second message if it exists
    try {
      testProbe.expectMsgClass(1.second, classOf[Any])
    } catch {
      case _: AssertionError => // No more messages, that's fine
    }

    // Now get candidate after chain is established
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val candidate1 = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // Force regenerate first time
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = true), testProbe.ref)
    val candidate2 = testProbe.fishForMessage(candidateGenDelay) {
      case StatusReply.Success(_: Candidate) => true
      case _: FullBlockApplied => false
    } match {
      case StatusReply.Success(c: Candidate) => c
    }

    // Force regenerate second time
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = true), testProbe.ref)
    val candidate3 = testProbe.fishForMessage(candidateGenDelay) {
      case StatusReply.Success(_: Candidate) => true
      case _: FullBlockApplied => false
    } match {
      case StatusReply.Success(c: Candidate) => c
    }

    // All candidates should have increasing or equal timestamps
    candidate2.candidateBlock.timestamp should be >= candidate1.candidateBlock.timestamp
    candidate3.candidateBlock.timestamp should be >= candidate2.candidateBlock.timestamp

    // Solve block with candidate2 (should be in cachedPreviousCandidate after candidate3 generation)
    val solvedBlock = powScheme
      .proveCandidate(candidate2.candidateBlock, defaultMinerSecret.w, 0, 1000)
      .get

    candidateGenerator.tell(solvedBlock.header.powSolution, testProbe.ref)

    // Should successfully apply the block
    testProbe.fishForMessage(blockValidationDelay) {
      case StatusReply.Success(()) => true
      case _: FullBlockApplied => true
      case _ => false
    }

    system.terminate()
  }

  it should "return cached candidate immediately when forced = false" in new TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val testDir = s"${defaultSettings.directory}-cache-test-${System.currentTimeMillis()}"
    val testSettings = defaultSettings.copy(directory = testDir)

    val viewHolderRef: ActorRef = ErgoNodeViewRef(testSettings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        testSettings
      )

    // Get first candidate
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val candidate1 = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // Multiple requests with forced = false should return cached candidate immediately
    val start = System.currentTimeMillis()
    (1 to 10).foreach { i =>
      candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
      val candidate = testProbe.expectMsgPF(100.millis) {
        case StatusReply.Success(c: Candidate) => c
      }
      candidate.candidateBlock.timestamp shouldBe candidate1.candidateBlock.timestamp
    }
    val elapsed = System.currentTimeMillis() - start

    // Should be very fast since all are cached (no regeneration)
    elapsed should be < 500L

    system.terminate()
  }

  it should "accept solution for previous candidate after forced regeneration triggered by mempool" in new TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val testDir = s"${defaultSettings.directory}-mempool-forced-${System.currentTimeMillis()}"
    val settingsWithShortRegeneration: ErgoSettings =
      ErgoSettingsReader.read()
        .copy(
          nodeSettings = defaultSettings.nodeSettings
            .copy(blockCandidateGenerationInterval = 100.millis),
          chainSettings =
            ErgoSettingsReader.read().chainSettings.copy(blockInterval = 1.seconds),
          directory = testDir
        )

    val viewHolderRef: ActorRef = ErgoNodeViewRef(settingsWithShortRegeneration)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        settingsWithShortRegeneration
      )

    val readers: Readers = await((readersHolderRef ? GetReaders).mapTo[Readers])
    val powScheme = settingsWithShortRegeneration.chainSettings.powScheme

    // generate block to use reward as our tx input
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(candidate: Candidate) =>
        val block = powScheme
          .proveCandidate(candidate.candidateBlock, defaultMinerSecret.w, 0, 1000)
          .get
        candidateGenerator.tell(block.header.powSolution, testProbe.ref)
        testProbe.fishForMessage(blockValidationDelay) {
          case StatusReply.Success(()) =>
            testProbe.expectMsgPF(candidateGenDelay) {
              case FullBlockApplied(header) if header.id != block.header.parentId =>
            }
            true
          case FullBlockApplied(header) if header.id != block.header.parentId =>
            testProbe.expectMsg(StatusReply.Success(()))
            true
        }
    }

    // Get candidate and solve it
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val candidateToSolve = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    val solvedBlock = powScheme
      .proveCandidate(candidateToSolve.candidateBlock, defaultMinerSecret.w, 0, 1000)
      .get

    // Build new transaction to trigger mempool change
    val prop: ProveDlog =
      DLogProverInput(BigIntegers.fromUnsignedByteArray("forced-mempool-test".getBytes())).publicImage
    val newlyMinedBlock = readers.h.bestFullBlockOpt.get
    val rewardBox: ErgoBox = newlyMinedBlock.transactions.last.outputs.last
    val input = Input(rewardBox.id, emptyProverResult)

    val outputs = IndexedSeq(
      new ErgoBoxCandidate(rewardBox.value, ErgoTree.fromSigmaBoolean(prop), readers.s.stateContext.currentHeight)
    )
    val unsignedTx = new UnsignedErgoTransaction(IndexedSeq(input), IndexedSeq(), outputs)
    val tx = ErgoTransaction(
      defaultProver
        .sign(unsignedTx, IndexedSeq(rewardBox), IndexedSeq(), readers.s.stateContext)
        .get
    )

    // Submit transaction to mempool
    viewHolderRef ! LocallyGeneratedTransaction(UnconfirmedTransaction(tx, None))

    // Wait for candidate to expire and trigger forced regeneration
    testProbe.expectNoMessage(200.millis)

    // Request candidate - should be force regenerated due to expiration
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), testProbe.ref)
    val regeneratedCandidate = testProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // Should be different from the one we're about to solve
    regeneratedCandidate.candidateBlock.transactions.size should be >= candidateToSolve.candidateBlock.transactions.size

    // Submit solution for the old candidate (should still work via cachedPreviousCandidate)
    candidateGenerator.tell(solvedBlock.header.powSolution, testProbe.ref)

    // Should successfully apply the block
    testProbe.fishForMessage(blockValidationDelay) {
      case StatusReply.Success(()) => true
      case FullBlockApplied(header) if header.id != solvedBlock.header.parentId => true
      case _ => false
    }

    system.terminate()
  }

  private class FixedReadersHolder(readers: Readers) extends Actor {
    override def receive: Receive = {
      case GetReaders => sender() ! readers
    }
  }

  private def walletStub(implicit system: ActorSystem): ErgoWalletReader = new ErgoWalletReader {
    val walletActor: ActorRef = system.deadLetters
  }

  private def testSettings(directory: String): ErgoSettings = {
    defaultSettings.copy(
      directory = directory,
      nodeSettings = defaultSettings.nodeSettings.copy(
        blockCandidateGenerationInterval = 1.second
      )
    )
  }

  private def historyWithBestFullBlock(blocks: Seq[ErgoFullBlock]): ErgoHistory = {
    val h0 = HistoryTestHelpers.generateHistory(
      verifyTransactions = true,
      stateType = StateType.Utxo,
      PoPoWBootstrap = false,
      blocksToKeep = 100
    )
    val h1 = applyChain(h0, blocks)
    val extraHeaders = genHeaderChain(2, h1, diffBitsOpt = None, useRealTs = false)
    extraHeaders.headers.drop(h1.headersHeight).foldLeft(h1) { case (h, header) =>
      h.append(header).get._1
    }
  }

  it should "exclude applied transactions from stale mempool and not eliminate them" in new TestKit(
    ActorSystem()
  ) {

    val testDir = s"${defaultSettings.directory}-a1-stale-${System.currentTimeMillis()}"
    val settings = testSettings(testDir)
    val viewHolderProbe = TestProbe()
    val senderProbe = TestProbe()

    val (us0, bh0) = createUtxoState(settings)
    val rnd = new RandomWrapper

    val (txs1, bh1) = validTransactionsFromBoxHolder(bh0, rnd)
    txs1 should not be empty
    val block1 = validFullBlock(None, us0, txs1)
    val us1 = us0.applyModifier(block1, None)(_ => ()).get

    val (txs2, _) = validTransactionsFromBoxHolder(bh1, rnd)
    txs2 should not be empty
    val tx = txs2.head
    val block2 = validFullBlock(Some(block1), us1, txs2)
    val us2 = us1.applyModifier(block2, None)(_ => ()).get

    val history0 = HistoryTestHelpers.generateHistory(
      verifyTransactions = true,
      stateType = StateType.Utxo,
      PoPoWBootstrap = false,
      blocksToKeep = 100
    )
    val history2 = applyChain(history0, Seq(block1, block2))

    val wallet = walletStub
    val emptyMempool = ErgoMemPool.empty(settings)
    val readers = Readers(history2, us2, emptyMempool, wallet)

    val readersHolderRef = system.actorOf(Props(new FixedReadersHolder(readers)))
    val candidateGenerator = CandidateGenerator(
      defaultMinerSecret.publicImage,
      readersHolderRef,
      viewHolderProbe.ref,
      settings
    )

    // let the actor initialize and generate an initial candidate with the empty mempool
    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false), senderProbe.ref)
    senderProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(_: Candidate) => ()
    }

    candidateGenerator ! LocalBlockApplied(block2.header, Seq(tx.id))

    val staleMempool = ErgoMemPool.empty(settings).put(Seq(UnconfirmedTransaction(tx, None)))
    staleMempool.getAllPrioritized.map(_.id) should contain(tx.id)
    candidateGenerator ! ChangedMempool(staleMempool)

    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = true), senderProbe.ref)

    val candidate = senderProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    candidate.candidateBlock.transactions should not be empty
    candidate.candidateBlock.transactions.map(_.id) should not contain tx.id

    val eliminatedIds = viewHolderProbe.receiveWhile(500.millis) {
      case e: EliminateTransactions => e
    }.flatMap(_.ids)
    eliminatedIds should not contain tx.id

    system.terminate()
  }

  it should "discard candidate when history and state are out of sync" in new TestKit(
    ActorSystem()
  ) {

    val testDir = s"${defaultSettings.directory}-b1-sync-${System.currentTimeMillis()}"
    val settings = testSettings(testDir)
    val viewHolderProbe = TestProbe()
    val senderProbe = TestProbe()

    val (us0, bh0) = createUtxoState(settings)
    val rnd = new RandomWrapper
    val (txs1, bh1) = validTransactionsFromBoxHolder(bh0, rnd)
    txs1 should not be empty

    val block1 = validFullBlock(None, us0, txs1)
    val us1 = us0.applyModifier(block1, None)(_ => ()).get
    val history1 = historyWithBestFullBlock(Seq(block1))

    val (txs2, _) = validTransactionsFromBoxHolder(bh1, rnd)
    txs2 should not be empty
    val block2 = validFullBlock(Some(block1), us1, txs2)
    val us2 = us1.applyModifier(block2, None)(_ => ()).get

    val mempool = ErgoMemPool.empty(settings)
    val wallet = walletStub
    val readers = Readers(history1, us2, mempool, wallet)

    val readersHolderRef = system.actorOf(Props(new FixedReadersHolder(readers)))
    val candidateGenerator = CandidateGenerator(
      defaultMinerSecret.publicImage,
      readersHolderRef,
      viewHolderProbe.ref,
      settings
    )

    candidateGenerator.tell(GenerateCandidate(Seq.empty, reply = true, forced = true), senderProbe.ref)
    senderProbe.expectNoMessage(2.seconds)
    viewHolderProbe.expectNoMessage(500.millis)

    system.terminate()
  }

  it should "recover with a filled candidate when proof generation fails once" in new TestKit(
    ActorSystem()
  ) {
    val testDir = s"${defaultSettings.directory}-proof-retry-${System.currentTimeMillis()}"
    val settings = testSettings(testDir)
    val viewHolderProbe = TestProbe()
    val senderProbe = TestProbe()

    val (us0, bh0) = createUtxoState(settings)
    val rnd = new RandomWrapper

    val (txs1, bh1) = validTransactionsFromBoxHolder(bh0, rnd)
    txs1 should not be empty
    val block1 = validFullBlock(None, us0, txs1)
    val us1 = us0.applyModifier(block1, None)(_ => ()).get

    val (txs2, bh2) = validTransactionsFromBoxHolder(bh1, rnd)
    txs2 should not be empty
    val block2 = validFullBlock(Some(block1), us1, txs2)
    val us2 = us1.applyModifier(block2, None)(_ => ()).get
    val history2 = applyChain(
      HistoryTestHelpers.generateHistory(
        verifyTransactions = true,
        stateType = StateType.Utxo,
        PoPoWBootstrap = false,
        blocksToKeep = 100
      ),
      Seq(block1, block2)
    )

    val (txs3, _) = validTransactionsFromBoxHolder(bh2, rnd)
    txs3 should not be empty

    // simulate the race: state is updated between transaction collection and proof generation,
    // so the first proofsForTransactions call fails
    var proofsFailed = false
    val failingOnceState = new UtxoState(us2.persistentProver, us2.version, us2.store, settings) {
      override def proofsForTransactions(txs: Seq[ErgoTransaction]): Try[(SerializedAdProof, ADDigest)] =
        if (!proofsFailed) {
          proofsFailed = true
          Failure(new Exception("Simulating state update during candidate assembly"))
        } else {
          super.proofsForTransactions(txs)
        }
    }

    val readers = Readers(history2, failingOnceState, ErgoMemPool.empty(settings), walletStub)
    val readersHolderRef = system.actorOf(Props(new FixedReadersHolder(readers)))
    val candidateGenerator = CandidateGenerator(
      defaultMinerSecret.publicImage,
      readersHolderRef,
      viewHolderProbe.ref,
      settings
    )

    candidateGenerator.tell(GenerateCandidate(txs3, reply = true, forced = true), senderProbe.ref)
    val candidate = senderProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // proof generation failed on the first attempt, but the retry succeeded with the pool txs
    proofsFailed shouldBe true
    candidate.candidateBlock.transactions.map(_.id) should contain allElementsOf txs3.map(_.id)

    system.terminate()
  }

  it should "fall back to emission-only candidate when proof generation keeps failing" in new TestKit(
    ActorSystem()
  ) {
    val testDir = s"${defaultSettings.directory}-proof-fallback-${System.currentTimeMillis()}"
    val settings = testSettings(testDir)
    val viewHolderProbe = TestProbe()
    val senderProbe = TestProbe()

    val (us0, bh0) = createUtxoState(settings)
    val rnd = new RandomWrapper

    val (txs1, bh1) = validTransactionsFromBoxHolder(bh0, rnd)
    txs1 should not be empty
    val block1 = validFullBlock(None, us0, txs1)
    val us1 = us0.applyModifier(block1, None)(_ => ()).get

    val (txs2, bh2) = validTransactionsFromBoxHolder(bh1, rnd)
    txs2 should not be empty
    val block2 = validFullBlock(Some(block1), us1, txs2)
    val us2 = us1.applyModifier(block2, None)(_ => ()).get
    val history2 = applyChain(
      HistoryTestHelpers.generateHistory(
        verifyTransactions = true,
        stateType = StateType.Utxo,
        PoPoWBootstrap = false,
        blocksToKeep = 100
      ),
      Seq(block1, block2)
    )

    val (txs3, _) = validTransactionsFromBoxHolder(bh2, rnd)
    txs3 should not be empty

    val alwaysFailingState = new UtxoState(us2.persistentProver, us2.version, us2.store, settings) {
      override def proofsForTransactions(txs: Seq[ErgoTransaction]): Try[(SerializedAdProof, ADDigest)] =
        if (txs.lengthCompare(1) > 0) {
          Failure(new Exception("Simulating persistent proof generation failure"))
        } else {
          super.proofsForTransactions(txs)
        }
    }

    val readers = Readers(history2, alwaysFailingState, ErgoMemPool.empty(settings), walletStub)
    val readersHolderRef = system.actorOf(Props(new FixedReadersHolder(readers)))
    val candidateGenerator = CandidateGenerator(
      defaultMinerSecret.publicImage,
      readersHolderRef,
      viewHolderProbe.ref,
      settings
    )

    candidateGenerator.tell(GenerateCandidate(txs3, reply = true, forced = true), senderProbe.ref)
    val candidate = senderProbe.expectMsgPF(candidateGenDelay) {
      case StatusReply.Success(c: Candidate) => c
    }

    // both attempts failed, so only the emission transaction is included
    candidate.candidateBlock.transactions should have length 1

    system.terminate()
  }

  it should "reply with an error and not restart when the state is broken" in new TestKit(
    ActorSystem()
  ) {
    try {
      val testDir =
        s"${defaultSettings.directory}-bad-state-${System.currentTimeMillis()}"
      val settings           = testSettings(testDir)
      val readersHolderProbe = TestProbe()
      val senderProbe        = TestProbe()

      val (us, _) = createUtxoState(settings)
      // as with a store that misses a node of the AVL tree
      val brokenState =
        new UtxoState(us.persistentProver, us.version, us.store, settings) {
          override def emissionBoxOpt: Option[ErgoBox] =
            throw new NoSuchElementException("Simulating a missing state node")
        }
      val history = HistoryTestHelpers.generateHistory(
        verifyTransactions = true,
        stateType          = StateType.Utxo,
        PoPoWBootstrap     = false,
        blocksToKeep       = 100
      )

      val candidateGenerator = CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderProbe.ref,
        TestProbe().ref,
        settings
      )
      readersHolderProbe.expectMsg(GetReaders)
      val readers = Readers(history, brokenState, ErgoMemPool.empty(settings), walletStub)
      readersHolderProbe.reply(readers)

      val request = GenerateCandidate(Seq.empty, reply = true, forced = true)
      candidateGenerator.tell(request, senderProbe.ref)
      val error = senderProbe.expectMsgPF(candidateGenDelay) {
        case StatusReply.Error(e) => e
      }
      error.getMessage should include("Simulating a missing state node")

      // a restarted generator would ask for the readers again in preStart
      readersHolderProbe.expectNoMessage(500.millis)
    } finally system.terminate()
  }

  /**
    * A candidate generator on a fresh chain of its own for the solved-block cases below.
    */
  private class SolvedBlockFixture(directorySuffix: String,
                                   baseSettings: ErgoSettings = defaultSettings)
    extends TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val settings: ErgoSettings = baseSettings.copy(
      directory =
        s"${baseSettings.directory}-$directorySuffix-${System.currentTimeMillis()}"
    )
    val viewHolderRef: ActorRef    = ErgoNodeViewRef(settings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    val candidateGenerator: ActorRef =
      CandidateGenerator(
        defaultMinerSecret.publicImage,
        readersHolderRef,
        viewHolderRef,
        settings
      )

    val otherMiner: DLogProverInput =
      DLogProverInput(BigIntegers.fromUnsignedByteArray("another_test_key".getBytes()))
    val otherPk: ProveDlog = otherMiner.publicImage

    def candidate(optPk: Option[ProveDlog]): Candidate = {
      val request =
        GenerateCandidate(Seq.empty, reply = true, forced = false, optPk = optPk)
      candidateGenerator.tell(request, testProbe.ref)
      testProbe.fishForSpecificMessage(newBlockDelay) {
        case StatusReply.Success(c: Candidate) => c
      }
    }

    def solve(c: Candidate, secret: DLogProverInput = defaultMinerSecret): ErgoFullBlock =
      settings.chainSettings.powScheme
        .proveCandidate(c.candidateBlock, secret.w, 0, 1000)
        .get
  }

  it should "apply a v2 solution without pk using the selected candidate key" in
    new SolvedBlockFixture("v2-keyless-apply", defaultSettings60) {
      try {
        val selected = candidate(Some(otherPk))
        selected.externalVersion.pk shouldBe otherPk
        val solved = solve(selected, otherMiner)
        val solutionWithoutPk = solved.header.powSolution.copy(pk = AutolykosSolution.pkForV2)

        var acknowledged = false
        var applied = false
        candidateGenerator.tell(solutionWithoutPk, testProbe.ref)
        testProbe.fishForMessage(newBlockDelay) {
          case StatusReply.Success(()) =>
            acknowledged = true
            acknowledged && applied
          case FullBlockApplied(header) if header.id == solved.id =>
            header.powSolution.pk shouldBe otherPk.value
            applied = true
            acknowledged && applied
          case StatusReply.Error(e) =>
            fail(s"keyless solution rejected: ${e.getMessage}")
          case _ => false
        }
        acknowledged shouldBe true
        applied shouldBe true

        val readersProbe = new TestProbe(system)
        readersProbe.awaitAssert({
          readersProbe.send(readersHolderRef, GetReaders)
          val readers = readersProbe.expectMsgType[Readers](candidateGenDelay)
          readers.h.bestFullBlockIdOpt shouldBe Some(solved.id)
        }, newBlockDelay, 100.millis)
      } finally system.terminate()
    }

  it should "clear the solved block on its FullBlockApplied when the candidate was already regenerated on it" in
    new SolvedBlockFixture("solved-clear") {
      // the first reply means the generator is initialized and subscribed; from here on the block-applied event
      // (LocalBlockApplied, the FullBlockApplied the node view holder publishes for its own block) is delivered to it
      // by hand, to fix the order of events
      val first = candidate(None)
      system.eventStream.unsubscribe(candidateGenerator, classOf[FullBlockApplied])

      val solved = solve(first)
      candidateGenerator.tell(solved.header.powSolution, testProbe.ref)
      testProbe.fishForMessage(newBlockDelay) { case FullBlockApplied(h) => h.id == solved.id; case _ => false }

      // a request the cache does not answer (another miner key, as /mining/candidateWithTxsAndPk sends) is processed
      // after the solved block is applied and before the generator sees the block-applied event for it
      candidate(Some(otherPk)).candidateBlock.parentOpt.map(_.id) shouldBe Some(solved.id)
      candidateGenerator ! LocalBlockApplied(solved.header, solved.blockTransactions.transactions.map(_.id))

      // the next solution on the new block must be accepted
      val nextSolved = solve(candidate(None))
      nextSolved.parentId shouldBe solved.id
      candidateGenerator.tell(nextSolved.header.powSolution, testProbe.ref)
      testProbe.fishForMessage(blockValidationDelay) {
        case StatusReply.Success(()) => true
        case StatusReply.Error(e)    => fail(s"next solution rejected: ${e.getMessage}")
        case _                       => false
      }
      system.terminate()
    }

  it should "keep the solved block when the block-applied event that arrives is for its parent" in
    new SolvedBlockFixture("solved-keep") {
      // fake PoW always finds nonce 0; another solution for the same candidate needs another nonce
      def solveAt(c: Candidate, nonce: Long): ErgoFullBlock = {
        val s = solve(c, otherMiner).header.powSolution
        CandidateGenerator.completeBlock(c.candidateBlock, s.copy(n = Longs.toByteArray(nonce)))
      }

      // the parent is not mined by this generator (a block from a peer): it goes to the node view directly
      val first = candidate(None)
      system.eventStream.unsubscribe(candidateGenerator, classOf[FullBlockApplied])
      val parent = solve(first)
      viewHolderRef ! LocallyGeneratedModifier(parent.header)
      parent.mandatoryBlockSections.foreach(viewHolderRef ! LocallyGeneratedModifier(_))
      testProbe.fishForMessage(newBlockDelay) { case FullBlockApplied(h) => h.id == parent.id; case _ => false }

      // a candidate on the new block is generated, and solved, before the generator sees that block's applied event
      val onParent = candidate(Some(otherPk))
      onParent.candidateBlock.parentOpt.map(_.id) shouldBe Some(parent.id)
      val solved = solve(onParent, otherMiner)
      solved.header.powSolution.pk shouldBe otherPk.value
      candidateGenerator.tell(solved.header.powSolution, testProbe.ref)
      testProbe.fishForMessage(blockValidationDelay) {
        case StatusReply.Success(()) => true
        case StatusReply.Error(e)    => fail(s"solution rejected: ${e.getMessage}")
        case _                       => false
      }

      // the parent's applied event arrives now: the solved block's parent is the applied block, so it stays solved
      candidateGenerator ! RemoteBlockApplied(parent.header, parent.blockTransactions.transactions.map(_.id))
      val second = solveAt(onParent, 1)
      second.id should not be solved.id
      candidateGenerator.tell(second.header.powSolution, testProbe.ref)
      testProbe.fishForMessage(blockValidationDelay) {
        case StatusReply.Error(e)    => e.getMessage should include(s"Block already solved : Some(${solved.id})"); true
        case StatusReply.Success(()) => fail("a second solution at the solved block's height was accepted")
        case _                       => false
      }
      system.terminate()
    }

  it should "start and serve a candidate when the chain has a single block" in new TestKit(ActorSystem()) {
    val testProbe = new TestProbe(system)
    system.eventStream.subscribe(testProbe.ref, newBlockSignal)

    val settings: ErgoSettings =
      defaultSettings.copy(directory = s"${defaultSettings.directory}-single-block-${System.currentTimeMillis()}")
    val viewHolderRef: ActorRef    = ErgoNodeViewRef(settings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)

    def candidateFrom(generator: ActorRef): Candidate = {
      generator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false, optPk = None), testProbe.ref)
      testProbe.fishForSpecificMessage(newBlockDelay) {
        case StatusReply.Success(c: Candidate) => c
      }
    }

    // mine the first block
    val first = CandidateGenerator(defaultMinerSecret.publicImage, readersHolderRef, viewHolderRef, settings)
    val genesis = settings.chainSettings.powScheme
      .proveCandidate(candidateFrom(first).candidateBlock, defaultMinerSecret.w, 0, 1000).get
    first.tell(genesis.header.powSolution, testProbe.ref)
    testProbe.fishForMessage(newBlockDelay) { case FullBlockApplied(h) => h.id == genesis.id; case _ => false }
    // the first generator is fully stopped before the next one starts, so only one reads the node view at a time
    val deathWatch = TestProbe()
    deathWatch.watch(first)
    system.stop(first)
    deathWatch.expectTerminated(first, newBlockDelay)

    // a generator started now (as on a node restart) initializes from a history holding one header
    val restarted = CandidateGenerator(defaultMinerSecret.publicImage, readersHolderRef, viewHolderRef, settings)
    candidateFrom(restarted).candidateBlock.parentOpt.map(_.id) shouldBe Some(genesis.id)
    system.terminate()
  }

  private type Field = (Array[Byte], Array[Byte])

  private def key(i: Int): Array[Byte] = Array(Extension.SidechainsDataPrefix, i.toByte)

  // n fields with keys in descending order, so a sorted list would differ, and values of 64 bytes down
  private def fields(n: Int): Seq[Field] = (0 until n).map(i => key(n - 1 - i) -> Array.fill(64 - i)((0x40 + i).toByte))

  private val field33: Field = key(0) -> Array.fill(33)(0x33: Byte)
  private val twoFields: Seq[Field] = fields(2)

  // fields the node must ignore: key of 1 and 3 bytes, value of 65 bytes, keys not starting with 0x04
  private val leftOutFields: Seq[Field] = Seq(
    Array[Byte](0x04) -> Array.fill(33)(1: Byte),
    Array[Byte](0x04, 0x00, 0x00) -> Array.fill(33)(1: Byte),
    key(0) -> Array.fill(65)(1: Byte)
  ) ++ Seq[Byte](0x00, 0x01, 0x02, 0x03, 0x05, 0x10).map(prefix => Array[Byte](prefix, 0x00) -> Array.fill(33)(1: Byte))

  // lists the node must not write, not even in part: an unusable field alone or after good ones, a key twice
  // (with the same or another value), more than 16 fields
  private val leftOutLists: Seq[Seq[Field]] =
    leftOutFields.map(Seq(_)) ++ leftOutFields.map(twoFields :+ _) ++ Seq(
      Seq(field33, key(1) -> Array.fill(2)(1: Byte), key(0) -> Array.fill(33)(0x34: Byte)),
      Seq(field33, field33._1.clone() -> field33._2.clone()),
      fields(17)
    )

  private def bytesOf(fs: Seq[Field]): Seq[(Seq[Byte], Seq[Byte])] = fs.map { case (k, v) => (k.toSeq, v.toSeq) }

  private def startGenerator(settings: ErgoSettings)
                            (implicit system: ActorSystem): (ActorRef, TestProbe, TestProbe, ActorRef) = {
    val blockProbe = TestProbe()
    system.eventStream.subscribe(blockProbe.ref, newBlockSignal)
    val viewHolderRef: ActorRef = ErgoNodeViewRef(settings)
    val readersHolderRef: ActorRef = ErgoReadersHolderRef(viewHolderRef)
    val generator = CandidateGenerator(defaultMinerSecret.publicImage, readersHolderRef, viewHolderRef, settings)
    (generator, TestProbe(), blockProbe, readersHolderRef)
  }

  private def requestCandidate(generator: ActorRef,
                               probe: TestProbe,
                               fs: Seq[Field],
                               forced: Boolean = true,
                               optPk: Option[ProveDlog] = None): Candidate = {
    generator.tell(GenerateCandidate(Seq.empty, reply = true, forced = forced, optPk, fs), probe.ref)
    probe.expectMsgPF(candidateGenDelay) { case StatusReply.Success(c: Candidate) => c }
  }

  // the generator may not have seen the parent applied yet
  private def requestCandidateOn(parent: Header,
                                 generator: ActorRef,
                                 probe: TestProbe,
                                 fs: Seq[Field]): Candidate =
    eventually(timeout(10.seconds), interval(100.millis)) {
      val candidate = requestCandidate(generator, probe, fs)
      candidate.candidateBlock.parentOpt.map(_.id) shouldBe Some(parent.id)
      candidate
    }

  private def mineAndApply(candidate: Candidate,
                           generator: ActorRef,
                           replyProbe: TestProbe,
                           blockProbe: TestProbe,
                           settings: ErgoSettings,
                           secret: DLogProverInput = defaultMinerSecret): ErgoFullBlock = {
    val block = settings.chainSettings.powScheme
      .proveCandidate(candidate.candidateBlock, secret.w, 0, 1000)
      .get
    generator.tell(block.header.powSolution, replyProbe.ref)
    replyProbe.expectMsg(blockValidationDelay, StatusReply.Success(()))
    blockProbe.fishForMessage(newBlockDelay) {
      case FullBlockApplied(header) => header.id == block.id
      case _ => false
    }
    block
  }

  private def fieldsOf(candidate: Candidate): Seq[(Seq[Byte], Seq[Byte])] =
    bytesOf(candidate.candidateBlock.extension.fields)

  // the side byte of level j is bit j of the leaf index
  private def leafIndex(proof: MerkleProof[Digest32]): Int =
    proof.levels.zipWithIndex.map { case ((_, side), j) => if (side == MerkleProof.RightSide) 1 << j else 0 }.sum

  private def extensionProofsOf(candidate: Candidate): Seq[MerkleProof[Digest32]] =
    candidate.externalVersion.proofsForMandatoryTransactions.map(_.extensionProofs).getOrElse(Seq.empty)

  private def checkNoField(candidate: Candidate, withoutField: Candidate): Unit = {
    fieldsOf(candidate) shouldBe fieldsOf(withoutField)
    candidate.extensionFields shouldBe empty
    candidate.externalVersion.proofsForMandatoryTransactions shouldBe None
    candidate.externalVersion.asJson.hcursor.downField("proof").succeeded shouldBe false
  }

  // one proof per field, in the order of the fields, field i is leaf i, every proof valid against the extension
  // root of the header the miner hashes
  private def checkFieldProofs(candidate: Candidate, fs: Seq[Field]): Unit = {
    val proof = candidate.externalVersion.proofsForMandatoryTransactions.get
    val extensionProofs = proof.extensionProofs
    extensionProofs.map(_.leafData.toSeq) shouldBe fs.map(Extension.kvToLeaf(_).toSeq)
    extensionProofs.map(leafIndex) shouldBe fs.indices
    fieldsOf(candidate).take(fs.size) shouldBe bytesOf(fs)
    proof.check() shouldBe true

    val json = candidate.externalVersion.asJson.hcursor.downField("proof")
    val preimage = Base16.decode(json.downField("msgPreimage").as[String].right.get).get
    Blake2b256(preimage) shouldBe candidate.externalVersion.msg
    val header = HeaderSerializer.parseWithoutPow(new VLQByteBufferReader(ByteBuffer.wrap(preimage)))
    extensionProofs.foreach(_.valid(header.extensionRoot) shouldBe true)

    json.downField("extensionProof").succeeded shouldBe false
    val encoded = json.downField("extensionProofs").as[Seq[Json]].right.get
    encoded.map(_.hcursor.downField("leaf").as[String].right.get) shouldBe
      fs.map(f => Base16.encode(Extension.kvToLeaf(f)))
    encoded.map(_.hcursor.downField("levels").as[Seq[String]].right.get) shouldBe
      extensionProofs.map(_.levels.map { case (digest, side) => Base16.encode(side +: digest) })
  }

  private def checkFieldsWritten(candidate: Candidate, fs: Seq[Field], withoutField: Candidate): Unit = {
    fieldsOf(candidate) shouldBe bytesOf(fs) ++ fieldsOf(withoutField)
    bytesOf(candidate.extensionFields) shouldBe bytesOf(fs)
    candidate.externalVersion.proofsForMandatoryTransactions.get.txProofs shouldBe empty
    candidate.externalVersion.asJson.hcursor.downField("proof").downField("txProofs").as[Seq[Json]] shouldBe
      Right(Seq.empty)
    checkFieldProofs(candidate, fs)
  }

  // a transaction spending the genesis reward
  private def spendGenesisReward(genesis: ErgoFullBlock, readersHolderRef: ActorRef): ErgoTransaction = {
    val readers: Readers = await((readersHolderRef ? GetReaders).mapTo[Readers])
    val rewardBox: ErgoBox = genesis.transactions.last.outputs.last
    val prop: ProveDlog = DLogProverInput(BigIntegers.fromUnsignedByteArray("test".getBytes())).publicImage
    val outputs = IndexedSeq(
      new ErgoBoxCandidate(rewardBox.value, ErgoTree.fromSigmaBoolean(prop), readers.s.stateContext.currentHeight)
    )
    val unsignedTx = new UnsignedErgoTransaction(IndexedSeq(Input(rewardBox.id, emptyProverResult)), IndexedSeq(), outputs)
    ErgoTransaction(defaultProver.sign(unsignedTx, IndexedSeq(rewardBox), IndexedSeq(), readers.s.stateContext).get)
  }

  it should "write requested extension fields first, in their order, and prove them" in new TestKit(ActorSystem()) {
    val settings: ErgoSettings =
      defaultSettings.copy(directory = s"${defaultSettings.directory}-ext-fields-${System.currentTimeMillis()}")
    val (generator, replyProbe, blockProbe, readersHolderRef) = startGenerator(settings)

    // no parent
    val genesisWithoutField = requestCandidate(generator, replyProbe, Seq.empty)
    checkNoField(genesisWithoutField, genesisWithoutField)
    checkFieldsWritten(requestCandidate(generator, replyProbe, twoFields), twoFields, genesisWithoutField)

    val genesis = mineAndApply(requestCandidate(generator, replyProbe, Seq.empty), generator, replyProbe, blockProbe,
      settings)

    // ordinary block
    val withoutField = requestCandidateOn(genesis.header, generator, replyProbe, Seq.empty)
    checkNoField(withoutField, withoutField)
    Seq(Seq(field33), fields(1), twoFields, fields(16)).foreach { fs =>
      val candidate = requestCandidate(generator, replyProbe, fs)
      checkFieldsWritten(candidate, fs, withoutField)
      extensionProofsOf(candidate).foreach(_.levels should not be empty)
    }
    leftOutLists.foreach { fs =>
      checkNoField(requestCandidate(generator, replyProbe, fs), withoutField)
    }

    // cache: with empty txs, a request is served a cached candidate only with the same fields in the same order
    checkNoField(requestCandidate(generator, replyProbe, Seq.empty, forced = false), withoutField)
    val cached = requestCandidate(generator, replyProbe, twoFields, forced = false)
    checkFieldsWritten(cached, twoFields, withoutField)
    requestCandidate(generator, replyProbe, twoFields.map { case (k, v) => k.clone() -> v.clone() }, forced = false) should
      be theSameInstanceAs cached
    checkFieldsWritten(requestCandidate(generator, replyProbe, twoFields.reverse, forced = false), twoFields.reverse,
      withoutField)
    checkFieldsWritten(requestCandidate(generator, replyProbe, twoFields.take(1), forced = false), twoFields.take(1),
      withoutField)
    checkNoField(requestCandidate(generator, replyProbe, Seq.empty, forced = false), withoutField)

    // a block with 16 fields is accepted
    val sixteen = fields(16)
    val withFields = requestCandidate(generator, replyProbe, sixteen)
    val block = mineAndApply(withFields, generator, replyProbe, blockProbe, settings)
    bytesOf(block.extension.fields) shouldBe fieldsOf(withFields)
    bytesOf(block.extension.fields.take(16)) shouldBe bytesOf(sixteen)
    extensionProofsOf(withFields).foreach(_.valid(block.header.extensionRoot) shouldBe true)
    await((readersHolderRef ? GetReaders).mapTo[Readers]).h.bestFullBlockOpt.map(_.id) shouldBe Some(block.id)

    // one mandatory transaction together with several fields
    requestCandidateOn(block.header, generator, replyProbe, Seq.empty)
    val tx = spendGenesisReward(genesis, readersHolderRef)
    val three = fields(3)

    // the transaction without fields: a proof of the transaction only, without the extensionProofs key
    generator.tell(GenerateCandidate(Seq(tx), reply = true, forced = true), replyProbe.ref)
    val withTxOnly = replyProbe.expectMsgPF(candidateGenDelay) { case StatusReply.Success(c: Candidate) => c }
    withTxOnly.externalVersion.proofsForMandatoryTransactions.get.txProofs.map(_.txId) shouldBe Seq(tx.id)
    withTxOnly.externalVersion.proofsForMandatoryTransactions.get.extensionProofs shouldBe empty
    val txOnlyJson = withTxOnly.externalVersion.asJson.hcursor.downField("proof")
    txOnlyJson.keys.map(_.toList) shouldBe Some(List("msgPreimage", "txProofs"))

    generator.tell(GenerateCandidate(Seq(tx), reply = true, forced = true, extensionFields = three), replyProbe.ref)
    val withTxAndFields = replyProbe.expectMsgPF(candidateGenDelay) { case StatusReply.Success(c: Candidate) => c }
    val txAndFieldsProof = withTxAndFields.externalVersion.proofsForMandatoryTransactions.get
    txAndFieldsProof.txProofs.map(_.txId) shouldBe Seq(tx.id)
    checkFieldProofs(withTxAndFields, three)
    val generatorPk = defaultMinerSecret.publicImage
    CandidateGenerator.cachedFor(Some(withTxAndFields), Seq(tx), generatorPk, three) shouldBe true
    CandidateGenerator.cachedFor(Some(withTxAndFields), Seq.empty, generatorPk, three) shouldBe true
    CandidateGenerator.cachedFor(Some(withTxAndFields), Seq(tx), generatorPk, three.reverse) shouldBe false
    CandidateGenerator.cachedFor(Some(withTxAndFields), Seq(tx), generatorPk, three.take(2)) shouldBe false
    CandidateGenerator.cachedFor(Some(withTxAndFields), Seq(tx), generatorPk,
      three.updated(1, three(1)._1 -> Array.fill(3)(0: Byte))) shouldBe false
    CandidateGenerator.cachedFor(Some(withTxAndFields), Seq(tx), generatorPk, Seq.empty) shouldBe false

    val blockWithTx = mineAndApply(withTxAndFields, generator, replyProbe, blockProbe, settings)
    blockWithTx.transactions.map(_.id) should contain(tx.id)
    bytesOf(blockWithTx.extension.fields.take(3)) shouldBe bytesOf(three)
    txAndFieldsProof.extensionProofs.foreach(_.valid(blockWithTx.header.extensionRoot) shouldBe true)

    // a block with a field of empty value is accepted
    val withEmptyValue = twoFields :+ (key(7) -> Array.emptyByteArray)
    val withoutFieldOnTx = requestCandidateOn(blockWithTx.header, generator, replyProbe, Seq.empty)
    val emptyValueCandidate = requestCandidate(generator, replyProbe, withEmptyValue)
    checkFieldsWritten(emptyValueCandidate, withEmptyValue, withoutFieldOnTx)
    val emptyValueBlock = mineAndApply(emptyValueCandidate, generator, replyProbe, blockProbe, settings)
    bytesOf(emptyValueBlock.extension.fields) shouldBe fieldsOf(emptyValueCandidate)
    extensionProofsOf(emptyValueCandidate).foreach(_.valid(emptyValueBlock.header.extensionRoot) shouldBe true)
    await((readersHolderRef ? GetReaders).mapTo[Readers]).h.bestFullBlockOpt.map(_.id) shouldBe
      Some(emptyValueBlock.id)

    system.terminate()
  }

  it should "write requested extension fields first in an epoch start block" in new TestKit(ActorSystem()) {
    val chainSettings = defaultSettings.chainSettings
    val settings: ErgoSettings = defaultSettings.copy(
      directory = s"${defaultSettings.directory}-ext-epoch-${System.currentTimeMillis()}",
      chainSettings = chainSettings.copy(voting = chainSettings.voting.copy(votingLength = 2))
    )
    val (generator, replyProbe, blockProbe, readersHolderRef) = startGenerator(settings)

    val genesis = mineAndApply(requestCandidate(generator, replyProbe, Seq.empty), generator, replyProbe, blockProbe,
      settings)

    // height 2 starts a voting epoch, so parameters are written as well
    val withoutField = requestCandidateOn(genesis.header, generator, replyProbe, Seq.empty)
    fieldsOf(withoutField).exists(_._1.head == Extension.SystemParametersPrefix) shouldBe true
    leftOutLists.foreach { fs =>
      checkNoField(requestCandidate(generator, replyProbe, fs), withoutField)
    }
    Seq(fields(1), twoFields).foreach { fs =>
      checkFieldsWritten(requestCandidate(generator, replyProbe, fs), fs, withoutField)
    }

    // the node's own fields come after the caller's
    val sixteen = fields(16)
    val withFields = requestCandidate(generator, replyProbe, sixteen)
    checkFieldsWritten(withFields, sixteen, withoutField)
    fieldsOf(withFields).take(16).forall(_._1.head == Extension.SidechainsDataPrefix) shouldBe true
    fieldsOf(withFields).drop(16).exists(_._1.head == Extension.SystemParametersPrefix) shouldBe true

    val block = mineAndApply(withFields, generator, replyProbe, blockProbe, settings)
    bytesOf(block.extension.fields) shouldBe fieldsOf(withFields)
    extensionProofsOf(withFields).foreach(_.valid(block.header.extensionRoot) shouldBe true)
    await((readersHolderRef ? GetReaders).mapTo[Readers]).h.bestFullBlockOpt.map(_.id) shouldBe Some(block.id)

    system.terminate()
  }

  it should "match a cached candidate only with the same written extension fields in the same order" in {
    val pk = defaultMinerSecret.publicImage
    def candidateWith(fs: Seq[Field]): Candidate =
      Candidate(null, WorkMessage(Array.emptyByteArray, BigInt(0), None, pk, None), Seq.empty,
        CandidateGenerator.writableExtensionFields(fs))
    def cloned(fs: Seq[Field]): Seq[Field] = fs.map { case (k, v) => k.clone() -> v.clone() }
    val three = fields(3)
    val withFields = Some(candidateWith(three))
    val withOne = Some(candidateWith(Seq(field33)))
    val withoutField = Some(candidateWith(Seq.empty))

    CandidateGenerator.cachedFor(withFields, Seq.empty, pk, cloned(three)) shouldBe true
    CandidateGenerator.cachedFor(withFields, Seq.empty, pk, three.reverse) shouldBe false
    CandidateGenerator.cachedFor(withFields, Seq.empty, pk, Seq(three(0), three(2), three(1))) shouldBe false
    CandidateGenerator.cachedFor(withFields, Seq.empty, pk, three.take(2)) shouldBe false
    CandidateGenerator.cachedFor(withFields, Seq.empty, pk, three :+ (key(9) -> Array[Byte](1))) shouldBe false
    CandidateGenerator.cachedFor(withFields, Seq.empty, pk,
      three.updated(1, three(1)._1 -> Array.fill(3)(0: Byte))) shouldBe false
    CandidateGenerator.cachedFor(withFields, Seq.empty, pk, Seq.empty) shouldBe false
    CandidateGenerator.cachedFor(withOne, Seq.empty, pk, cloned(Seq(field33))) shouldBe true
    CandidateGenerator.cachedFor(withOne, Seq.empty, pk, Seq(key(0) -> Array.fill(33)(0x34: Byte))) shouldBe false
    CandidateGenerator.cachedFor(withoutField, Seq.empty, pk, three) shouldBe false
    CandidateGenerator.cachedFor(withoutField, Seq.empty, pk, Seq.empty) shouldBe true
    leftOutLists.foreach { fs =>
      CandidateGenerator.cachedFor(withoutField, Seq.empty, pk, fs) shouldBe true
      CandidateGenerator.cachedFor(withFields, Seq.empty, pk, fs) shouldBe false
    }
  }

  it should "check extension fields as a list" in {
    def reasonFor(fs: Seq[Field]): String = CandidateGenerator.checkExtensionFields(fs).left.get

    bytesOf(CandidateGenerator.checkExtensionFields(fields(16)).right.get) shouldBe bytesOf(fields(16))
    CandidateGenerator.checkExtensionFields(Seq.empty) shouldBe Right(Seq.empty)
    reasonFor(fields(17)) shouldBe "At most 16 extension fields can be written, got 17"
    reasonFor(Seq(field33, key(1) -> Array.emptyByteArray, field33._1.clone() -> Array.emptyByteArray)) shouldBe
      "Extension field at index 2: key 0400 is given twice"
    reasonFor(twoFields :+ leftOutFields.head) shouldBe "Extension field at index 2: key must be 2 bytes"
    reasonFor(Seq(field33, key(0) -> Array.fill(65)(1: Byte), key(0) -> Array.emptyByteArray)) shouldBe
      "Extension field at index 1: value must be at most 64 bytes"
    leftOutLists.foreach { fs => CandidateGenerator.writableExtensionFields(fs) shouldBe empty }
  }

  private def regenerationSettings(name: String): ErgoSettings = defaultSettings.copy(
    directory = s"${defaultSettings.directory}-ext-regen-$name-${System.currentTimeMillis()}",
    nodeSettings = defaultSettings.nodeSettings.copy(blockCandidateGenerationInterval = 1500.millis)
  )

  // after the node regenerated the candidate by itself, a request with the same key and fields must be served
  // the regenerated candidate from the cache, not a candidate made for the request
  private def requestAfterRegeneration(generator: ActorRef,
                                       probe: TestProbe,
                                       optPk: Option[ProveDlog],
                                       fs: Seq[Field]): Candidate = {
    probe.expectNoMessage(500.millis)
    val requestedAt = System.currentTimeMillis()
    val candidate = requestCandidate(generator, probe, fs, forced = false, optPk)
    candidate.candidateBlock.timestamp should be < requestedAt
    requestCandidate(generator, probe, fs, forced = false, optPk) should be theSameInstanceAs candidate
    candidate.externalVersion.pk shouldBe optPk.getOrElse(defaultMinerSecret.publicImage)
    bytesOf(candidate.extensionFields) shouldBe bytesOf(fs)
    extensionProofsOf(candidate).map(_.leafData.toSeq) shouldBe fs.map(Extension.kvToLeaf(_).toSeq)
    fieldsOf(candidate).take(fs.size) shouldBe bytesOf(fs)
    candidate
  }

  private def checkMempoolRegeneration(name: String,
                                       optPk: Option[ProveDlog],
                                       fs: Seq[Field])
                                      (implicit system: ActorSystem): Unit = {
    val settings = regenerationSettings(name)
    val (generator, replyProbe, _, readersHolderRef) = startGenerator(settings)
    val first = requestCandidate(generator, replyProbe, fs, optPk = optPk)

    // once the candidate is older than the regeneration interval, a mempool change makes the node regenerate it
    replyProbe.expectNoMessage(settings.nodeSettings.blockCandidateGenerationInterval + 200.millis)
    generator ! ChangedMempool(await((readersHolderRef ? GetReaders).mapTo[Readers]).m)

    val regenerated = requestAfterRegeneration(generator, replyProbe, optPk, fs)
    regenerated.candidateBlock.timestamp should be > first.candidateBlock.timestamp
  }

  it should "keep the requested extension fields when regenerating on a mempool change" in new TestKit(ActorSystem()) {
    checkMempoolRegeneration("mempool-fields", None, twoFields)
    system.terminate()
  }

  it should "keep the requested key when regenerating on a mempool change" in new TestKit(ActorSystem()) {
    val miner = DLogProverInput(BigIntegers.fromUnsignedByteArray("regeneration-key".getBytes()))
    checkMempoolRegeneration("mempool-key", Some(miner.publicImage), Seq.empty)
    system.terminate()
  }

  it should "regenerate as before on a mempool change without an external request" in new TestKit(ActorSystem()) {
    checkMempoolRegeneration("mempool-node", None, Seq.empty)
    system.terminate()
  }

  it should "keep the requested key and extension fields when regenerating on a new block" in new TestKit(
    ActorSystem()
  ) {
    val settings = regenerationSettings("block")
    val (generator, replyProbe, blockProbe, _) = startGenerator(settings)
    val miner = DLogProverInput(BigIntegers.fromUnsignedByteArray("regeneration-key".getBytes()))
    val optPk = Some(miner.publicImage)

    val first = requestCandidate(generator, replyProbe, twoFields, optPk = optPk)
    val block = mineAndApply(first, generator, replyProbe, blockProbe, settings, miner)

    val regenerated = requestAfterRegeneration(generator, replyProbe, optPk, twoFields)
    regenerated.candidateBlock.parentOpt.map(_.id) shouldBe Some(block.id)
    system.terminate()
  }

  it should "keep the requested mandatory transaction, key and extension fields when regenerating on a mempool change" in
    new TestKit(ActorSystem()) {
    val settings = regenerationSettings("mempool-txs")
    val (generator, replyProbe, blockProbe, readersHolderRef) = startGenerator(settings)
    val miner = DLogProverInput(BigIntegers.fromUnsignedByteArray("regeneration-key".getBytes()))
    val optPk = Some(miner.publicImage)

    val genesis = mineAndApply(requestCandidate(generator, replyProbe, Seq.empty), generator, replyProbe, blockProbe,
      settings)
    requestCandidateOn(genesis.header, generator, replyProbe, Seq.empty)
    val tx = spendGenesisReward(genesis, readersHolderRef)

    def poll(forced: Boolean): Candidate = {
      generator.tell(GenerateCandidate(Seq(tx), reply = true, forced = forced, optPk, twoFields), replyProbe.ref)
      replyProbe.expectMsgPF(candidateGenDelay) { case StatusReply.Success(c: Candidate) => c }
    }

    val first = poll(forced = true)
    first.txsToInclude.map(_.id) shouldBe Seq(tx.id)

    // once the candidate is older than the regeneration interval, a mempool change makes the node regenerate it
    replyProbe.expectNoMessage(settings.nodeSettings.blockCandidateGenerationInterval + 200.millis)
    generator ! ChangedMempool(await((readersHolderRef ? GetReaders).mapTo[Readers]).m)
    replyProbe.expectNoMessage(500.millis)

    // the next poll with the same transaction, key and fields is served the regenerated candidate from the cache
    val requestedAt = System.currentTimeMillis()
    val regenerated = poll(forced = false)
    regenerated.candidateBlock.timestamp should be < requestedAt
    regenerated.candidateBlock.timestamp should be > first.candidateBlock.timestamp
    poll(forced = false) should be theSameInstanceAs regenerated
    regenerated.txsToInclude.map(_.id) shouldBe Seq(tx.id)
    regenerated.externalVersion.pk shouldBe miner.publicImage
    bytesOf(regenerated.extensionFields) shouldBe bytesOf(twoFields)
    fieldsOf(regenerated).take(2) shouldBe bytesOf(twoFields)
    extensionProofsOf(regenerated).map(_.leafData.toSeq) shouldBe twoFields.map(Extension.kvToLeaf(_).toSeq)
    system.terminate()
  }

  it should "send the same regeneration message as before without a cached candidate" in {
    CandidateGenerator.regenerate(None, forced = true) shouldBe
      GenerateCandidate(Seq.empty, reply = false, forced = true)
    CandidateGenerator.regenerate(None, forced = false) shouldBe
      GenerateCandidate(Seq.empty, reply = false, forced = false)

    val pk = defaultMinerSecret.publicImage
    val cached = Candidate(null, WorkMessage(Array.emptyByteArray, BigInt(0), None, pk, None), Seq.empty, twoFields)
    val regeneration = CandidateGenerator.regenerate(Some(cached), forced = false)
    regeneration.optPk shouldBe Some(pk)
    bytesOf(regeneration.extensionFields) shouldBe bytesOf(twoFields)
  }

}
