package org.ergoplatform.http.api

import akka.actor.{ActorRef, ActorRefFactory}
import akka.http.scaladsl.model.headers.{EntityTag, RawHeader}
import akka.http.scaladsl.model.{ContentTypes, HttpEntity, HttpResponse}
import akka.http.scaladsl.server.{Directive1, Route, StandardRoute}
import akka.pattern.ask
import akka.stream.scaladsl.FileIO
import io.circe.Json
import io.circe.syntax._
import org.ergoplatform.http.api.ApiError.{BadRequest, NotExists, ServiceUnavailable}
import org.ergoplatform.nodeView.ErgoReadersHolder.GetDataFromHistory
import org.ergoplatform.nodeView.history.ErgoHistoryReader
import org.ergoplatform.settings.{ErgoSettings, RESTApiSettings}
import scorex.core.api.http.ApiResponse

import scala.concurrent.{Future, blocking}
import scala.util.{Failure, Success, Try}

/**
  * Read-only routes of EIP-0054, which serve NiPoPoW V2 certificates and the headers after them as static files.
  * Mounted only if `ergo.node.nipopowV2.serve` is true.
  */
case class NipopowV2ApiRoute(readersHolder: ActorRef, ergoSettings: ErgoSettings)
                            (implicit val context: ActorRefFactory) extends ErgoBaseApiRoute {

  override val settings: RESTApiSettings = ergoSettings.scorexSettings.restApi

  private val store =
    new NipopowV2BundleStore(ergoSettings.nodeSettings.nipopowV2Settings.directory(ergoSettings.directory))

  // Query parameters and their allowed values, needed when `route` is initialized
  private val backend = "backend" -> Set("zisk-stir", "dual")
  private val encoding = "encoding" -> Set("gzip", "raw")
  private val tip = "tip" -> ((s: String) => Try(s.toInt).toOption.exists(height => height > 0 && height.toString == s))

  // Each route has one content type. An `Accept` header that does not include it would otherwise give 500.
  override val route: Route = (pathPrefix("nipopow" / "v2") & (get | head) &
    mapRequest(_.removeHeader("Accept")) & mapResponse(addHeaders)) {
    infoR ~ certificateR ~ tailR ~ l1ArchiveR
  }

  private def infoR: Route = (path("info") & query()) { _ =>
    withBundle { (bundle, history) =>
      ApiResponse(bundle.info.deepMerge(Json.obj("nodeFullHeight" -> history.fullBlockHeight.asJson)))
    }
  }

  private def certificateR: Route = (path("certificate") & query(backend, encoding, tip)) { params =>
    serveFile(params, (if (params.get("backend").contains("dual")) "dualCert" else "ziskStirCert") + suffix(params))
  }

  private def tailR: Route = (path("tail") & query(encoding, tip)) { params =>
    serveFile(params, "tail" + suffix(params))
  }

  private def l1ArchiveR: Route = (path("l1-archive") & query(tip)) { params =>
    serveFile(params, "ziskL1Archive")
  }

  private def suffix(params: Map[String, String]): String = if (params.get("encoding").contains("raw")) "Raw" else "Gz"

  private def serveFile(params: Map[String, String], artifact: String): Route = withBundle { (bundle, _) =>
    bundle.files.get(artifact) match {
      case Some(file) if params.get("tip").forall(_.toInt == bundle.tipHeight) =>
        conditional(EntityTag(file.sha256)) {
          complete(HttpEntity(ContentTypes.`application/octet-stream`, file.bytes, FileIO.fromPath(file.path)))
        }
      case _ =>
        NotExists(s"This node has ${bundle.files.keys.toSeq.sorted.mkString(", ")} for height ${bundle.tipHeight}")
    }
  }

  /** Calls `serve` if the snapshot is on the best chain of this node. Otherwise the answer is 503. */
  private def withBundle(serve: (NipopowV2Bundle, ErgoHistoryReader) => Route): Route = {
    val history = (readersHolder ? GetDataFromHistory[ErgoHistoryReader](r => r)).mapTo[ErgoHistoryReader]
    onComplete(Future(blocking(store.current())).zip(history)) {
      case Success((Some(bundle), reader)) =>
        if (reader.bestHeaderIdAtHeight(bundle.tipHeight).contains(bundle.tipId)) serve(bundle, reader)
        else ServiceUnavailable(s"The snapshot of height ${bundle.tipHeight} is not on the best chain of this node")
      case Success((None, _)) => ServiceUnavailable("No valid NiPoPoW V2 bundle, see the log of the node")
      case Failure(_)         => ServiceUnavailable("The node is not ready")
    }
  }

  /**
    * The query parameters, or 400 if one is unknown, repeated or empty, or has a value that is not allowed. The
    * `parameters` directive ignores unknown and repeated ones, and could select another file than the client wanted.
    */
  private def query(allowed: (String, String => Boolean)*): Directive1[Map[String, String]] =
    extractUri.flatMap { uri =>
      val fields = uri.rawQueryString.fold(0)(_.split("&", -1).length)
      val params = Try(uri.query().toMap).getOrElse(Map.empty[String, String])
      val valid = params.forall { case (name, value) => allowed.toMap.get(name).exists(_(value)) }
      if (valid && params.size == fields) provide(params)
      else StandardRoute(BadRequest("Unknown, repeated or invalid query parameter"))
    }

  /** A renewed bundle can have other bytes for the same height, so a cache must ask before it reuses a file. */
  private def addHeaders(response: HttpResponse): HttpResponse = {
    val caching = if (response.status.isFailure) "no-store" else "public, no-cache, no-transform"
    response
      .addHeader(RawHeader("Cache-Control", caching))
      .addHeader(RawHeader("Access-Control-Expose-Headers", "ETag, Content-Encoding, Content-Length, Cache-Control"))
  }
}
