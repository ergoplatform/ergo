package org.ergoplatform.settings

import java.nio.file.{Path, Paths}

import net.ceedubs.ficus.Ficus._
import net.ceedubs.ficus.readers.ValueReader

/**
  * Settings of the routes of EIP-0054.
  *
  * @param serve     whether the node serves NiPoPoW V2 files
  * @param bundleDir directory of these files, by default `nipopow-v2` in `ergo.directory`
  */
case class NipopowV2Settings(serve: Boolean = false, bundleDir: Option[String] = None) {
  def directory(nodeDirectory: String): Path =
    bundleDir.fold(Paths.get(nodeDirectory, "nipopow-v2"))(Paths.get(_))
}

trait NipopowV2SettingsReader {
  implicit val nipopowV2SettingsReader: ValueReader[NipopowV2Settings] = { (cfg, path) =>
    NipopowV2Settings(cfg.as[Boolean](s"$path.serve"), cfg.as[Option[String]](s"$path.bundleDir"))
  }
}
