package org.ergoplatform.local

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

import org.ergoplatform.modifiers.history.popow.{PoPowHeader, PoPowParams}
import org.ergoplatform.modifiers.ErgoFullBlock
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec


class NipopowVerifierSpec extends AnyPropSpec with Matchers {
  import org.ergoplatform.utils.ErgoCoreTestConstants._
  import org.ergoplatform.utils.generators.ChainGenerator._


  private val poPowParams = PoPowParams(30, 30, continuous = false).get
  val toPoPoWChain = (c: Seq[ErgoFullBlock]) => c.map(b => PoPowHeader.fromBlock(b).get)

  property("accepted proofs are counted within one verifier round") {
    val chain = genChain(24)
    val proof = nipopowAlgos.prove(toPoPoWChain(chain))(PoPowParams(2, 4, continuous = false).get).get
    val verifier = new NipopowVerifier(Some(chain.head.id))
    verifier.process(proof) shouldBe BetterChain(1)
    verifier.process(proof) shouldBe NoBetterChain(2)
    verifier.reset()
    verifier.bestChain shouldBe empty
    val pool = java.util.concurrent.Executors.newFixedThreadPool(2)
    try {
      val start = new CountDownLatch(1)
      val results = (1 to 8).map { _ =>
        pool.submit(new java.util.concurrent.Callable[Int] {
          override def call(): Int = {
            start.await()
            verifier.process(proof) match {
              case r: CorrectNipopowProofVerificationResult => r.totalProofsProcessed
              case r => throw new IllegalStateException(s"Accepted proof returned $r")
            }
          }
        })
      }
      start.countDown()
      results.map(_.get(30, TimeUnit.SECONDS)).sorted shouldBe (1 to 8)
    } finally pool.shutdownNow()
  }

  property("processes new proofs") {
    val sizes = Seq(1000)
    sizes.foreach { size =>
      val baseChain = genChain(size)
      val branchPoint = baseChain.last
      val shortChain = toPoPoWChain(baseChain)
      val longChain = toPoPoWChain(baseChain ++ genChain(5, branchPoint).tail)
      val longestChain = toPoPoWChain(baseChain ++ genChain(50, branchPoint).tail)

      val shortProof = nipopowAlgos.prove(shortChain)(poPowParams).get
      val longProof = nipopowAlgos.prove(longChain)(poPowParams).get
      val longestProof = nipopowAlgos.prove(longestChain)(poPowParams).get

      val verifier = new NipopowVerifier(Some(baseChain.head.id))
      verifier.bestChain.length shouldBe 0

      verifier.process(shortProof)
      verifier.bestChain.length should be > 0

      verifier.process(longProof)
      verifier.bestChain.last.id shouldBe longProof.headersChain.last.id

      verifier.process(longestProof)
      verifier.bestChain.last.id shouldBe longestProof.headersChain.last.id

      verifier.process(shortProof)
      verifier.bestChain.last.id shouldBe longestProof.headersChain.last.id
    }
  }

  property("rejects proofs with invalid security parameters") {
    val baseChain = genChain(100)
    val params = PoPowParams(5, 5, continuous = false).get
    val proof = nipopowAlgos.prove(toPoPoWChain(baseChain))(params).get

    Seq(
      proof.copy(m = 0),
      proof.copy(k = 0),
      proof.copy(m = Int.MaxValue, k = 1)
    ).foreach { invalidProof =>
      val proofBytes = invalidProof.serializer.toBytes(invalidProof)
      val receivedProof = invalidProof.serializer.parseBytes(proofBytes)
      receivedProof.isValid shouldBe false

      val verifier = new NipopowVerifier(Some(baseChain.head.id))
      verifier.process(receivedProof) shouldBe ValidationError
      verifier.bestChain shouldBe empty
    }
  }

  property("returns when a duplicate invalid proof is processed") {
    val baseChain = genChain(100)
    val params = PoPowParams(5, 5, continuous = false).get
    val invalidProof = nipopowAlgos.prove(toPoPoWChain(baseChain))(params).get.copy(m = 0)
    val proofBytes = invalidProof.serializer.toBytes(invalidProof)
    val receivedProof = invalidProof.serializer.parseBytes(proofBytes)
    val verifier = new NipopowVerifier(Some(baseChain.head.id))

    val firstResult = verifier.process(receivedProof)
    val secondResult = new AtomicReference[NipopowProofVerificationResult]()
    val completed = new CountDownLatch(1)
    val worker = new Thread(new Runnable {
      override def run(): Unit =
        try secondResult.set(verifier.process(receivedProof))
        finally completed.countDown()
    })
    worker.setDaemon(true)
    worker.start()

    completed.await(2, TimeUnit.SECONDS) shouldBe true
    firstResult shouldBe ValidationError
    secondResult.get() shouldBe ValidationError
    verifier.bestChain shouldBe empty
  }
}
