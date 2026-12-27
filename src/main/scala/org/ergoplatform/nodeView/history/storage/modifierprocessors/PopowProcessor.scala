package org.ergoplatform.nodeView.history.storage.modifierprocessors

import org.ergoplatform.local.{CorrectNipopowProofVerificationResult, NipopowProofVerificationResult, NipopowVerifier}
import org.ergoplatform.modifiers.NetworkObjectTypeId
import org.ergoplatform.modifiers.history.extension.Extension
import org.ergoplatform.modifiers.history.header.Header
import org.ergoplatform.modifiers.history.popow.{NipopowAlgos, NipopowProverWithDbAlgs, NipopowProof, NipopowProofSerializer, PoPowHeader, PoPowParams}
import org.ergoplatform.nodeView.history.ErgoHistoryUtils
import org.ergoplatform.nodeView.history.ErgoHistoryReader
import org.ergoplatform.settings.{ChainSettings, NipopowSettings}
import org.ergoplatform.settings.Constants.HashLength
import scorex.db.ByteArrayWrapper
import scorex.util.{ModifierId, ScorexLogging}

import scala.util.{Failure, Success, Try}

/**
  * Functional component of history storage and processing, which is focused on processing NiPoPoWs and storing
  * corresponding data
  */
trait PopowProcessor extends BasicReaders with ScorexLogging {

  /**
    * @return interface to read objects from history database
    */
  def historyReader: ErgoHistoryReader

  /**
    * @return settings corresponding to ergo { chain { ... }} section of the config
    */
  protected def chainSettings: ChainSettings

  protected def nipopowSettings: NipopowSettings

  private lazy val nipopowAlgos: NipopowAlgos = new NipopowAlgos(chainSettings)

  /**
    * Binary serializer for NiPoPoW proofs
    */
  lazy val nipopowSerializer = new NipopowProofSerializer(nipopowAlgos)

  private lazy val nipopowVerifier =
    new NipopowVerifier(chainSettings.genesisId.orElse(bestHeaderIdAtHeight(ErgoHistoryUtils.GenesisHeight)))

  protected val NipopowSnapshotHeightKey: ByteArrayWrapper = ByteArrayWrapper(Array.fill(HashLength)(50: Byte))

  /**
    * Minimal superchain length ('m' in KMZ17 paper) value used in NiPoPoW proofs for bootstrapping
    */
  val P2PNipopowProofM = ErgoHistoryUtils.P2PNipopowProofM

  /**
    * Suffix length ('k' in KMZ17 paper) value used in NiPoPoW proofs for bootstrapping
    */
  val P2PNipopowProofK = ErgoHistoryUtils.P2PNipopowProofK

  /**
    * Appends headers of a NiPoPoW proof to history, either all of them or none
    *
    * @param headers - headers sorted by height, parent of a header is potentially not available
    */
  protected def processPopowHeaders(headers: Seq[Header]): Try[Unit]

  /**
    * Checks whether it's time to download full chain after header `header`, see `ToDownloadProcessor`
    */
  protected def toDownload(header: Header): Seq[(NetworkObjectTypeId.Value, ModifierId)]

  /**
    * Constructs popow header against given header identifier
    *
    * @param headerId - identifier of the header
    * @return PoPowHeader(header + interlinks + interlinkProof) or
    *         None if header of extension of a corresponding block are not available
    */
  def popowHeader(headerId: ModifierId): Option[PoPowHeader] = {
    typedModifierById[Header](headerId).flatMap(h =>
      typedModifierById[Extension](h.extensionId).flatMap { ext =>
        val interlinks = NipopowAlgos.unpackInterlinks(ext.fields).toOption
        val interlinkProof = NipopowAlgos.proofForInterlinkVector(ext)
        (interlinks, interlinkProof) match {
          case (Some(links), Some(proof)) => Some(PoPowHeader(h, links, proof))
          case _ => None
        }
      }
    )
  }

  /**
    * Constructs popow header (header + interlinks) for best header at given height
    *
    * @param height - height
    * @return PoPowHeader(header + interlinks) or None if header of extension of a corresponding block are not available
    */
  def popowHeader(height: Int): Option[PoPowHeader] = {
    bestHeaderIdAtHeight(height).flatMap(popowHeader)
  }


  /**
    * Constructs PoPoW proof for given m and k according to KMZ17 (FC20 version).
    * See PoPowAlgos.prove for construction details.
    *
    * @param m           - min superchain length
    * @param k           - suffix length
    * @param headerIdOpt - optional header to start suffix from (so to construct proof for the header).
    *                    Please note that k-1 headers will be provided after the header.
    * @return PoPow proof if success, Failure instance otherwise
    */
  def popowProof(m: Int, k: Int, headerIdOpt: Option[ModifierId]): Try[NipopowProof] = {
    PoPowParams(m, k, continuous = true).flatMap { proofParams =>
      NipopowProverWithDbAlgs.prove(historyReader, headerIdOpt = headerIdOpt, chainSettings)(proofParams)
    }
  }

  /**
    * Constructs PoPoW proof for default m and k
    */
  def popowProof(): Try[NipopowProof] = {
    popowProof(P2PNipopowProofM, P2PNipopowProofK, None)
  }

  /**
    * Constructs PoPoW proof for given m and k and then serializing it
    */
  def popowProofBytes(m: Int, k: Int, headerIdOpt: Option[ModifierId]): Try[Array[Byte]] = {
    popowProof(m, k, headerIdOpt).map(p => nipopowSerializer.toBytes(p))
  }

  /**
    * Constructs PoPoW proof for default m and k and then serializing it
    */
  def popowProofBytes(): Try[Array[Byte]] = {
    popowProofBytes(P2PNipopowProofM, P2PNipopowProofK, None)
  }

  /**
    * Extract headers from proof and initialize history with them
    */
  def applyPopowProof(proof: NipopowProof): Unit = {
    nipopowVerifier.process(proof) match {
      case res: CorrectNipopowProofVerificationResult =>
        if (res.totalProofsProcessed >= nipopowSettings.p2pNipopows) {
          val headersToApply = nipopowVerifier.bestChain.sortBy(_.height) // sorting could be an overkill, but anyway
          processPopowHeaders(headersToApply) match {
            case Success(_) =>
              // proof prefix is sparse, so only the best stored header of the proof is used to check whether headers
              // chain is synced and full blocks could be downloaded
              headersToApply.lastOption.foreach(toDownload)
              nipopowVerifier.reset()
              log.info(s"Nipopow proof applied, best header now is ${historyReader.bestHeaderOpt}")
            case Failure(e) =>
              // nothing of the proof is applied, so it is tried again when the next proof comes
              log.error("Headers of NiPoPoW proof can not be stored", e)
          }
        } else {
          log.info(s"Processed ${res.totalProofsProcessed} NiPoPoW proofs, quorum needed: ${nipopowSettings.p2pNipopows}")
        }
      case r: NipopowProofVerificationResult =>
        log.warn(s"NiPoPoW proof is no better or invalid ($r): $proof")
    }
  }

}
