package org.ergoplatform.settings

import org.ergoplatform.utils.ErgoCorePropertyTest
import scorex.util.encode.Base16
import sigma.VersionContext

import scala.util.Try

class ErgoValidationSettingsInitialSpec extends ErgoCorePropertyTest {

  // The current validation settings in the extension of mainnet block 1927168 (key 0x0200): rules 215 and 409
  // disabled, and statuses for rules 1007, 1008 and 1011.
  private val mainnetUpdateBytes = Base16.decode("02d70199030307010311080103120b010310").get

  property("initial validation settings take mainnet's current settings under every activated version") {
    val update = ErgoValidationSettingsUpdateSerializer.parseBytes(mainnetUpdateBytes)
    update.statusUpdates.map { case (ruleId, _) => ruleId } should contain theSameElementsAs Seq(1007, 1008, 1011)
    val failing = (0 to VersionContext.MaxSupportedScriptVersion).filterNot { v =>
      VersionContext.withVersions(v.toByte, v.toByte) {
        val genesis = ErgoValidationSettings.genesis()
        genesis.sigmaSettings.getStatus(1011.toShort).isDefined && Try(genesis.updated(update)).isSuccess
      }
    }
    failing shouldBe empty
  }
}
