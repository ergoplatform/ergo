package org.ergoplatform.mining

import akka.actor.{ActorRef, ActorSystem}
import akka.pattern.StatusReply
import akka.testkit.{TestKit, TestProbe}
import org.bouncycastle.util.BigIntegers
import org.ergoplatform.mining.CandidateGenerator.{Candidate, GenerateCandidate}
import org.ergoplatform.modifiers.ErgoFullBlock
import org.ergoplatform.modifiers.history.header.Header
import org.ergoplatform.network.ErgoNodeViewSynchronizerMessages.FullBlockApplied
import org.ergoplatform.nodeView.state.StateType
import org.ergoplatform.nodeView.{ErgoNodeViewRef, ErgoReadersHolderRef}
import org.ergoplatform.settings.{ErgoSettings, ErgoSettingsReader}
import org.ergoplatform.utils.ErgoTestHelpers
import org.ergoplatform.wallet.utils.TestFileUtils
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import sigma.data.ProveDlog
import sigmastate.crypto.DLogProtocol.DLogProverInput

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration._
import scala.util.{Failure, Success, Try}

/**
  * A solution is matched against the current candidate, then the previous one.
  * The proof-of-work here accepts only chosen header ids, so a test can tell which candidate a solution fits.
  */
class CandidateGeneratorSolutionSpec extends AnyFlatSpec with Matchers with ErgoTestHelpers with TestFileUtils {
  import org.ergoplatform.utils.ErgoCoreTestConstants._

  private val replyDelay: FiniteDuration = 5.seconds
  private val applyDelay: FiniteDuration = 30.seconds

  private val baseSettings: ErgoSettings = {
    val empty = ErgoSettingsReader.read()
    val nodeSettings = empty.nodeSettings.copy(
      mining                       = true,
      stateType                    = StateType.Utxo,
      internalMinerPollingInterval = 1.second,
      offlineGeneration            = true,
      verifyTransactions           = true
    )
    empty.copy(nodeSettings = nodeSettings, chainSettings = empty.chainSettings.copy(blockInterval = 1.seconds))
  }

  private val minerA = DLogProverInput(BigIntegers.fromUnsignedByteArray("solution_spec_miner_a".getBytes()))
  private val minerB = DLogProverInput(BigIntegers.fromUnsignedByteArray("solution_spec_miner_b".getBytes()))

  /** A candidate generator on a fresh chain, its proof-of-work accepts only the header ids in `accepted` */
  private class Fixture(system: ActorSystem) {
    val accepted = new AtomicReference[Set[String]](Set.empty)

    private val basePow = baseSettings.chainSettings.powScheme
    val pow: AutolykosPowScheme = new DefaultFakePowScheme(basePow.k, basePow.n) {
      override def validate(header: Header): Try[Unit] =
        if (accepted.get().contains(header.id.toString)) Success(())
        else Failure(new IllegalArgumentException(s"Header ${header.id} is not accepted"))
    }

    val settings: ErgoSettings = baseSettings.copy(
      directory     = createTempDir.getAbsolutePath,
      chainSettings = baseSettings.chainSettings.copy(powScheme = pow)
    )

    val probe = new TestProbe(system)
    system.eventStream.subscribe(probe.ref, classOf[FullBlockApplied])
    private val viewHolder: ActorRef = ErgoNodeViewRef(settings)(system)
    val generator: ActorRef =
      CandidateGenerator(defaultMinerSecret.publicImage, ErgoReadersHolderRef(viewHolder)(system), viewHolder, settings)(system)

    def candidate(pk: Option[ProveDlog]): Candidate = {
      generator.tell(GenerateCandidate(Seq.empty, reply = true, forced = false, pk), probe.ref)
      probe.fishForSpecificMessage(replyDelay) { case StatusReply.Success(c: Candidate) => c }
    }

    /** The current candidate is for miner B, the previous one for miner A */
    def twoCandidates(): (Candidate, Candidate) = {
      // settles the candidate made at start-up, so the next two fill both slots
      candidate(None)
      val previous = candidate(Some(minerA.publicImage))
      val current  = candidate(Some(minerB.publicImage))
      previous.externalVersion.pk shouldBe minerA.publicImage
      current.externalVersion.pk shouldBe minerB.publicImage
      previous -> current
    }

    /** A fresh solution for the candidate (each one differs) and the block it completes */
    def solve(c: Candidate, miner: DLogProverInput): (AutolykosSolution, ErgoFullBlock) = {
      val solution = pow.proveCandidate(c.candidateBlock, miner.w, 0, 1000).get.header.powSolution
      solution -> CandidateGenerator.completeBlock(c.candidateBlock, solution)
    }

    /** Submits a solution that must be rejected and returns the error text */
    def submitRejected(solution: AutolykosSolution): String = {
      generator.tell(solution, probe.ref)
      probe.fishForSpecificMessage(replyDelay) { case StatusReply.Error(e) => e.getMessage }
    }

    /** Accepts the block, submits its solution, and waits for the reply and the block being applied */
    def submitAccepted(solution: AutolykosSolution, block: ErgoFullBlock): Unit = {
      accepted.set(accepted.get() + block.id.toString)
      generator.tell(solution, probe.ref)
      var replied = false
      var applied = false
      probe.fishForMessage(applyDelay) {
        case StatusReply.Success(()) =>
          replied = true
          applied
        case StatusReply.Error(e) =>
          fail(s"Solution rejected: ${e.getMessage}")
        case FullBlockApplied(header) if header.id == block.id =>
          applied = true
          replied
        case _ => false
      }
    }
  }

  it should "reject a solution that fits no candidate when there is no previous candidate, and keep its candidate" in
    new TestKit(ActorSystem()) {
      val f = new Fixture(system)
      try {
        val current = f.candidate(None)
        val (stray, _) = f.solve(current, defaultMinerSecret)
        f.submitRejected(stray) should include("no previous candidate available")
        // the same actor answers with the same cached candidate, so it was not restarted
        (f.candidate(None) eq current) shouldBe true
      } finally system.terminate()
    }

  it should "accept a solution for the current candidate after a solution that fits no candidate" in
    new TestKit(ActorSystem()) {
      val f = new Fixture(system)
      try {
        val (_, current) = f.twoCandidates()
        val (stray, _) = f.solve(current, minerB)
        f.submitRejected(stray)
        val (solution, block) = f.solve(current, minerB)
        f.submitAccepted(solution, block)
      } finally system.terminate()
    }

  it should "accept a solution for the previous candidate after a solution that fits no candidate" in
    new TestKit(ActorSystem()) {
      val f = new Fixture(system)
      try {
        val (previous, current) = f.twoCandidates()
        val (stray, _) = f.solve(current, minerB)
        f.submitRejected(stray)
        val (solution, block) = f.solve(previous, minerA)
        f.submitAccepted(solution, block)
      } finally system.terminate()
    }

  it should "accept a solution for the previous candidate when the current one differs" in
    new TestKit(ActorSystem()) {
      val f = new Fixture(system)
      try {
        val (previous, current) = f.twoCandidates()
        val (solution, block) = f.solve(previous, minerA)
        CandidateGenerator.completeBlock(current.candidateBlock, solution).id should not be block.id
        f.submitAccepted(solution, block)
      } finally system.terminate()
    }

  it should "keep its candidates after several solutions that fit no candidate, until a new block is applied" in
    new TestKit(ActorSystem()) {
      val f = new Fixture(system)
      try {
        val (_, current) = f.twoCandidates()
        (1 to 3).foreach(_ => f.submitRejected(f.solve(current, minerB)._1))
        (f.candidate(Some(minerB.publicImage)) eq current) shouldBe true
        val (solution, block) = f.solve(current, minerB)
        f.submitAccepted(solution, block)
        // the generator may get the applied block a little after the probe does
        val next = awaitAssert({
          val served = f.candidate(Some(minerB.publicImage))
          served.candidateBlock.parentOpt.map(_.id) shouldBe Some(block.id)
          served
        }, applyDelay)
        val (nextSolution, nextBlock) = f.solve(next, minerB)
        f.submitAccepted(nextSolution, nextBlock)
      } finally system.terminate()
    }

  it should "accept a solution without pk for the previous candidate after several solutions that fit no candidate" in
    new TestKit(ActorSystem()) {
      val f = new Fixture(system)
      try {
        val (previous, current) = f.twoCandidates()
        (1 to 3).foreach { _ =>
          f.submitRejected(f.solve(current, minerB)._1.copy(pk = AutolykosSolution.pkForV2))
        }
        val (solution, block) = f.solve(previous, minerA)
        f.submitAccepted(solution.copy(pk = AutolykosSolution.pkForV2), block)
      } finally system.terminate()
    }
}
