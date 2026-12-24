package org.ergoplatform.mining

import cats.syntax.either._
import sigmastate.utils.Helpers._
import io.circe.{Encoder, Json}
import org.ergoplatform.modifiers.history.BlockTransactions
import org.ergoplatform.nodeView.mempool.TransactionMembershipProof
import org.ergoplatform.settings.Algos
import io.circe.syntax._
import org.ergoplatform.modifiers.history.header.{HeaderSerializer, HeaderWithoutPow}
import scorex.crypto.authds.merkle.MerkleProof
import scorex.crypto.hash.Digest32

/**
  * Proof of inclusion of certain transactions and/or extension fields into a block with known and yet unproven header.
  *
  * In particular, can be useful for collateralized pools, see `LiteClientExamples` in tests
  * for details. But there are could be more examples where a miner needs to show that a transaction is included
  * into upcoming block the miner is working on.
  *
  * @param minHeader - (unproven or proven) header
  * @param txProofs  - proofs of membership for transactions (against a transactions Merkle tree digest in the header)
  * @param extensionProofs - proofs of membership for key-value fields written into the extension section on request
  *                        of an external miner, in the order of the fields (against an extension digest in the header)
  */
case class ProofOfUpcomingTransactions(minHeader: HeaderWithoutPow,
                                       txProofs: Seq[TransactionMembershipProof],
                                       extensionProofs: Seq[MerkleProof[Digest32]]) {

  def this(minHeader: HeaderWithoutPow, txProofs: Seq[TransactionMembershipProof]) = this(minHeader, txProofs, Seq.empty)

  /**
    * Checks that all the proofs of membership are valid
    *
    * @return true if all the transactions are valid, false otherwise
    */
  def check(): Boolean = txProofs.forall { tp =>
    BlockTransactions.proofValid(minHeader.transactionsRoot, tp)
  } && extensionProofs.forall(_.valid(minHeader.extensionRoot))
}

object ProofOfUpcomingTransactions {

  def apply(minHeader: HeaderWithoutPow, txProofs: Seq[TransactionMembershipProof]): ProofOfUpcomingTransactions =
    new ProofOfUpcomingTransactions(minHeader, txProofs, Seq.empty)

  import TransactionMembershipProof.{merkleProofEncoder, txMembershipProofEncoder}

  implicit val encoder: Encoder[ProofOfUpcomingTransactions] = Encoder.instance { p: ProofOfUpcomingTransactions =>
    val preimageBytes = HeaderSerializer.bytesWithoutPow(p.minHeader)
    Json.obj(
      "msgPreimage" -> Algos.encode(preimageBytes).asJson,
      "txProofs" -> p.txProofs.asJson
    ).deepMerge(Json.fromFields(
      // left out without fields, so the encoding is unchanged then
      if (p.extensionProofs.isEmpty) Seq.empty else Seq("extensionProofs" -> p.extensionProofs.asJson)
    ))
  }

}
