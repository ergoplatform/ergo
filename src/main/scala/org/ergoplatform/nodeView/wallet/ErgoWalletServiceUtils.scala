package org.ergoplatform.nodeView.wallet

import org.ergoplatform._
import org.ergoplatform.sdk.wallet.secrets.{DerivationPath, ExtendedSecretKey}
import org.ergoplatform.wallet.boxes.ErgoBoxSerializer
import scorex.util.encode.Base16
import sigma.VersionContext

import scala.util.Try

/**
  * Additional types and functions used in ErgoWalletService
  */
object ErgoWalletServiceUtils {
  /**
   * Result of "deriveNextKey" operation
   */
  case class DeriveNextKeyResult(result: Try[(DerivationPath, P2PKAddress, ExtendedSecretKey)])

  def stringsToBoxesTry(strings: Seq[String]): Seq[Try[ErgoBox]] = {
    val version = VersionContext.MaxSupportedScriptVersion
    VersionContext.withVersions(version, version) {
      strings.map(in => Base16.decode(in).flatMap(ErgoBoxSerializer.parseBytesTry))
    }
  }

  // A helper which is deserializing Base16-encoded boxes to ErgoBox instances
  def stringsToBoxes(strings: Seq[String]): Seq[ErgoBox] =
    stringsToBoxesTry(strings).map(_.get)

}

