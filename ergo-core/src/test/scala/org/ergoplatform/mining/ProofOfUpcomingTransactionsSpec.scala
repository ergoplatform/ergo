package org.ergoplatform.mining

import io.circe.Json
import io.circe.syntax._
import org.ergoplatform.modifiers.history.extension.{Extension, ExtensionCandidate}
import org.ergoplatform.modifiers.history.header.Header
import org.ergoplatform.settings.Algos
import org.ergoplatform.utils.ErgoCorePropertyTest
import org.ergoplatform.utils.ErgoCoreTestConstants._
import scorex.crypto.authds.SerializedAdProof
import scorex.crypto.authds.merkle.MerkleProof
import scorex.crypto.hash.Digest32

class ProofOfUpcomingTransactionsSpec extends ErgoCorePropertyTest {

  // not sorted by key
  private val callerFields: Seq[(Array[Byte], Array[Byte])] = Seq[Byte](0x03, 0x00, 0x02).map { i =>
    Array[Byte](Extension.SidechainsDataPrefix, i) -> Array.fill(i + 1)(i)
  }

  private val nodeFields: Seq[(Array[Byte], Array[Byte])] = (0 until 5).map { i =>
    Array[Byte](Extension.InterlinksVectorPrefix, i.toByte) -> Array.fill(33)(i.toByte)
  }

  private def candidate(fields: Seq[(Array[Byte], Array[Byte])]): CandidateBlock =
    CandidateBlock(None, Header.HardeningVersion, defaultNBits, EmptyStateRoot,
      SerializedAdProof @@ Array.emptyByteArray, Seq.empty, defaultTimestamp, ExtensionCandidate(fields), defaultVotes)

  // the side byte of level j is bit j of the leaf index
  private def leafIndex(proof: MerkleProof[Digest32]): Int =
    proof.levels.zipWithIndex.map { case ((_, side), j) => if (side == MerkleProof.RightSide) 1 << j else 0 }.sum

  private def leaves(fields: Seq[(Array[Byte], Array[Byte])]): Seq[Seq[Byte]] = fields.map(Extension.kvToLeaf(_).toSeq)

  private val block = candidate(callerFields ++ nodeFields)

  private def proofsFor(keys: Seq[Array[Byte]]): ProofOfUpcomingTransactions =
    powScheme.deriveExternalCandidate(block, defaultMinerPk, Seq.empty, keys).proofsForMandatoryTransactions.get

  property("extension fields are proven in the order of the keys") {
    val proofs = proofsFor(callerFields.map(_._1))
    proofs.txProofs shouldBe empty
    proofs.extensionProofs.map(_.leafData.toSeq) shouldBe leaves(callerFields)
    proofs.extensionProofs.map(leafIndex) shouldBe callerFields.indices
    proofs.extensionProofs.foreach(_.valid(block.extension.digest) shouldBe true)
    proofs.check() shouldBe true

    val reversed = proofsFor(callerFields.map(_._1).reverse)
    reversed.extensionProofs.map(_.leafData.toSeq) shouldBe leaves(callerFields).reverse
    reversed.extensionProofs.map(leafIndex) shouldBe callerFields.indices.reverse
    reversed.check() shouldBe true
  }

  property("without extension keys there is no extension proof") {
    powScheme.deriveExternalCandidate(block, defaultMinerPk).proofsForMandatoryTransactions shouldBe None
    powScheme.deriveExternalCandidate(block, defaultMinerPk, Seq.empty).proofsForMandatoryTransactions shouldBe None
    powScheme.deriveExternalCandidate(block, defaultMinerPk, Seq.empty, Seq.empty)
      .proofsForMandatoryTransactions shouldBe None

    val header = CandidateUtils.deriveUnprovenHeader(block)
    ProofOfUpcomingTransactions(header, Seq.empty).extensionProofs shouldBe empty
    new ProofOfUpcomingTransactions(header, Seq.empty).extensionProofs shouldBe empty
    ProofOfUpcomingTransactions(header, Seq.empty).asJson.hcursor.keys.map(_.toList) shouldBe
      Some(List("msgPreimage", "txProofs"))
  }

  property("check fails if any extension proof is not valid") {
    val proofs = proofsFor(callerFields.map(_._1))
    // the same fields under another root
    val otherExtension = ExtensionCandidate(callerFields ++ nodeFields.reverse)
    otherExtension.digest.toSeq should not be block.extension.digest.toSeq
    val first = otherExtension.proofFor(callerFields.head._1).get
    val last = otherExtension.proofFor(callerFields.last._1).get

    proofs.copy(extensionProofs = first +: proofs.extensionProofs.tail).check() shouldBe false
    proofs.copy(extensionProofs = proofs.extensionProofs.init :+ last).check() shouldBe false
    proofs.copy(extensionProofs = proofs.extensionProofs.init).check() shouldBe true
  }

  property("extension proofs are encoded as a list in their order") {
    val proofs = proofsFor(callerFields.map(_._1))
    val json = proofs.asJson.hcursor
    json.downField("extensionProof").succeeded shouldBe false
    val encoded = json.downField("extensionProofs").as[Seq[Json]].toOption.get
    encoded.map(_.hcursor.downField("leaf").as[String].toOption.get) shouldBe
      callerFields.map(f => Algos.encode(Extension.kvToLeaf(f)))
    encoded.map(_.hcursor.downField("levels").as[Seq[String]].toOption.get) shouldBe
      proofs.extensionProofs.map(_.levels.map { case (digest, side) => Algos.encode(side +: digest) })
  }

}
