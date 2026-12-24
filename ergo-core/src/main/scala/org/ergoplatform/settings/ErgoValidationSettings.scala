package org.ergoplatform.settings

import org.ergoplatform.core.BytesSerializable
import org.ergoplatform.http.api.ApiCodecs
import org.ergoplatform.modifiers.history.extension.{Extension, ExtensionCandidate}
import org.ergoplatform.utils
import org.ergoplatform.serialization.ErgoSerializer
import org.ergoplatform.validation.{InvalidModifier, ModifierValidator, ValidationResult, ValidationSettings}
import scorex.util.serialization.{Reader, Writer}
import sigma.VersionContext
import sigma.validation.SigmaValidationSettings

import scala.util.Try

/**
  * Container for validation rules along with their statuses.
  * Contains delta from the initial validation rules `updateFromInitial` as well as calculated current rules,
  * that might also be computed by applying `updateFromInitial` to `ErgoValidationSettings.initial`
  *
  * @param rules             - map from rule id to it's current status
  * @param sigmaSettings     - validation settings of sigma script
  * @param updateFromInitial - update from initial ErgoValidationSettings
  */
case class ErgoValidationSettings(rules: Map[Short, RuleStatus],
                                  sigmaSettings: SigmaValidationSettings,
                                  updateFromInitial: ErgoValidationSettingsUpdate)
  extends ValidationSettings with BytesSerializable {

  override type M = ErgoValidationSettings

  /**
    * In regards with consensus rules, it is worth to fail fast to avoid spam issues.
    */
  override val isFailFast: Boolean = true

  override def getError(id: Short, invalidMod: InvalidModifier): ValidationResult.Invalid = {
    rules.get(id).map(_.invalidMod(invalidMod)).getOrElse(ModifierValidator.fatal(invalidMod.error, invalidMod.modifierId, invalidMod.modifierTypeId))
  }

  override def isActive(id: Short): Boolean = {
    rules.get(id).forall(_.isActive)
  }

  def updated(u: ErgoValidationSettingsUpdate): ErgoValidationSettings = {
    val newSigmaSettings = u.statusUpdates.foldLeft(sigmaSettings)((s, u) => s.updated(u._1, u._2))
    val newRules = updateRules(rules, u.rulesToDisable)
    val totalUpdate = updateFromInitial ++ u

    ErgoValidationSettings(newRules, newSigmaSettings, totalUpdate)
  }

  /**
    * Disable sequence of rules
    */
  private def updateRules(rules: Map[Short, RuleStatus],
                          toDisable: Seq[Short]): Map[Short, RuleStatus] = if (toDisable.nonEmpty) {
    rules.map { currentRule =>
      if (toDisable.contains(currentRule._1)) {
        currentRule._1 -> currentRule._2.copy(isActive = false)
      } else {
        currentRule
      }
    }
  } else {
    rules
  }

  /**
    * Generates extension candidate with serialized ErgoValidationSettings in it
    */
  def toExtensionCandidate: ExtensionCandidate = {
    if (isInitial) {
      ExtensionCandidate(Seq())
    } else {
      val fields = bytes.sliding(Extension.FieldValueMaxSize, Extension.FieldValueMaxSize).zipWithIndex.map { case (b, i) =>
        Array(Extension.ValidationRulesPrefix, i.toByte) -> b
      }
      ExtensionCandidate(fields.toSeq)
    }
  }

  def isInitial: Boolean = this == ErgoValidationSettings.initial

  override def serializer: ErgoSerializer[ErgoValidationSettings] = ErgoValidationSettingsSerializer

  /**
    * We only cares about `updateFromInitial`, as far as `rules` and `sigmaSettings` may be
    * deterministically computed from it and initial validation settings.
    */
  override def equals(obj: Any): Boolean = obj match {
    case p: ErgoValidationSettings => p.updateFromInitial == updateFromInitial
    case _ => false
  }

  override def hashCode(): Int = java.util.Objects.hash(updateFromInitial)
}

object ErgoValidationSettings {

  /**
    * Initial validation settings.
    * To be used during genesis state creation or to perform static checks that are not allowed
    * to be deactivated via soft-forks.
    */
  val initial: ErgoValidationSettings = genesis()

  /**
    * Builds the initial validation settings: the rule set that the updates in block extensions apply to.
    * `currentSettings` lists different rules under 6.0 (`VersionContext.current.isV6Activated`), so it is read at
    * version 0 here: `initial` is the genesis rule set whatever context initializes the object.
    */
  private[settings] def genesis(): ErgoValidationSettings = new ErgoValidationSettings(ValidationRules.rulesSpec,
    VersionContext.withVersions(0, 0)(org.ergoplatform.validation.ValidationRules.currentSettings),
    ErgoValidationSettingsUpdate.empty)

  /**
    * Extracts ErgoValidationSettings from extension section of the block
    */
  def parseExtension(extension: ExtensionCandidate): Try[ErgoValidationSettings] = Try {
    val values = extension.fields
      .filter(_._1(0) == Extension.ValidationRulesPrefix)
      .sortBy(_._1(1))
      .map(_._2)
    if (values.isEmpty) {
      ErgoValidationSettings.initial
    } else {
      val bytes = utils.concatBytes(values)
      ErgoValidationSettingsSerializer.parseBytes(bytes)
    }
  }

}

object ErgoValidationSettingsSerializer extends ErgoSerializer[ErgoValidationSettings] with ApiCodecs {
  override def serialize(obj: ErgoValidationSettings, w: Writer): Unit = {
    ErgoValidationSettingsUpdateSerializer.serialize(obj.updateFromInitial, w)
  }

  override def parse(r: Reader): ErgoValidationSettings = {
    val updateFromInitial = ErgoValidationSettingsUpdateSerializer.parse(r)
    ErgoValidationSettings.initial.updated(updateFromInitial)
  }

}
