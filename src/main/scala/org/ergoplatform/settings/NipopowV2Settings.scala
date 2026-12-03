package org.ergoplatform.settings

import java.nio.file.{Path, Paths}

import net.ceedubs.ficus.Ficus._
import net.ceedubs.ficus.readers.ValueReader

/**
  * Opt-in settings for EIP-0054 read-only NiPoPoW V2 static bundle transport
  * (`/nipopow/v2/{info,certificate,tail,l1-archive}`).
  *
  * Disabled by default (`serve = false`). Enabling this feature has zero consensus impact and
  * imposes zero per-request proving overhead: the node only serves operator-supplied, locally
  * pre-verified static snapshot artifacts whose `snapshotTipId` matches this node's canonical
  * header chain.
  */
case class NipopowV2Settings(
  serve: Boolean = false,
  bundleDir: Option[String] = None
) {

  /**
    * Resolve the static bundle directory on disk. When `bundleDir` is omitted/empty, defaults
    * to `<ergo.directory>/nipopow-v2`.
    */
  def resolvedBundleDir(ergoDirectory: String): Path =
    bundleDir.map(_.trim).filter(_.nonEmpty) match {
      case Some(custom) => Paths.get(custom)
      case None         => Paths.get(ergoDirectory, "nipopow-v2")
    }
}

object NipopowV2Settings {
  val disabled: NipopowV2Settings = NipopowV2Settings(serve = false, bundleDir = None)
}

trait NipopowV2SettingsReader {
  implicit val nipopowV2SettingsReader: ValueReader[NipopowV2Settings] = { (cfg, path) =>
    NipopowV2Settings(
      serve = cfg.as[Option[Boolean]](s"$path.serve").getOrElse(false),
      bundleDir = cfg.as[Option[String]](s"$path.bundleDir")
    )
  }
}
