package org.ergoplatform.http.api

import java.nio.charset.StandardCharsets
import java.util.Locale

import akka.actor.{ActorContext, ActorRef, ActorRefFactory, ActorSystem}
import akka.http.scaladsl.model.headers.{EntityTag, RawHeader}
import akka.http.scaladsl.model.{ContentTypes, HttpEntity, HttpMethods}
import akka.http.scaladsl.server.Route
import akka.pattern.ask
import akka.stream.scaladsl.{FileIO, Source}
import org.ergoplatform.http.api.ApiError.{BadRequest, NotExists, ServiceUnavailable}
import org.ergoplatform.nodeView.ErgoReadersHolder.GetDataFromHistory
import org.ergoplatform.nodeView.history.ErgoHistoryReader
import org.ergoplatform.settings.{ErgoSettings, RESTApiSettings}
import scorex.core.api.http.ApiResponse

import scala.concurrent.{ExecutionContext, Future}
import scala.util.{Failure, Success, Try}

/**
  * Opt-in read-only EIP-0054 REST routes serving static pre-verified NiPoPoW V2 certificates,
  * exact continuation tails, and optional Level-1 prefix proof archives under
  * `/nipopow/v2/{info,certificate,tail,l1-archive}`.
  *
  * Mounted ONLY when `ergo.node.nipopowV2.serve = true`. Every request validates bundle freshness
  * asynchronously on Akka's blocking I/O dispatcher (single-flight coalesced, zero blocking on the
  * default dispatcher) and enforces EIP-0054 §4.5 canonical-chain alignment against
  * `ErgoHistoryReader.bestHeaderIdAtHeight(snapshotTipHeight)` fail-closed before serving.
  */
final case class NipopowV2ApiRoute(
  readersHolder: ActorRef,
  ergoSettings: ErgoSettings,
  freshnessCheckIntervalMs: Long = NipopowV2BundleStore.DefaultFreshnessCheckIntervalMs,
  negativeCacheTtlMs: Long = NipopowV2BundleStore.DefaultNegativeCacheTtlMs
)(implicit val context: ActorRefFactory) extends ErgoBaseApiRoute {

  override val settings: RESTApiSettings = ergoSettings.scorexSettings.restApi

  private val blockingEc: ExecutionContext = context match {
    case sys: ActorSystem =>
      Try(sys.dispatchers.lookup("akka.actor.default-blocking-io-dispatcher")).getOrElse(ec)
    case ctx: ActorContext =>
      Try(ctx.system.dispatchers.lookup("akka.actor.default-blocking-io-dispatcher")).getOrElse(ec)
    case _ =>
      ec
  }

  private val store = new NipopowV2BundleStore(
    bundleDir = ergoSettings.nodeSettings.nipopowV2Settings.resolvedBundleDir(ergoSettings.directory),
    blockingEc = blockingEc,
    freshnessCheckIntervalMs = freshnessCheckIntervalMs,
    negativeCacheTtlMs = negativeCacheTtlMs
  )

  private val exposeCorsHeaders =
    RawHeader("Access-Control-Expose-Headers", "ETag, Content-Length, Cache-Control")

  override val route: Route = pathPrefix("nipopow" / "v2") {
    respondWithHeader(exposeCorsHeaders) {
      getInfoR ~
        getCertificateR ~
        getTailR ~
        getL1ArchiveR
    }
  }

  private def getHistory: Future[ErgoHistoryReader] =
    (readersHolder ? GetDataFromHistory[ErgoHistoryReader](r => r)).mapTo[ErgoHistoryReader]

  /**
    * Load the validated local bundle asynchronously on `blockingEc` AND verify EIP-0054 §4.5
    * canonical chain alignment: `history.bestHeaderIdAtHeight(bundle.snapshotTipHeight)` must
    * equal `bundle.snapshotTipId`. Fails closed with sanitized HTTP 503 on any error or timeout.
    */
  private def withCanonicalBundle(
    f: (ValidatedNipopowV2Bundle, ErgoHistoryReader) => Route
  ): Route = {
    onComplete(store.loadValidatedAsync()) {
      case Failure(_) =>
        ServiceUnavailable(NipopowV2BundleStore.SanitizedUnavailableMessage)
      case Success(Left(sanitizedErr)) =>
        ServiceUnavailable(sanitizedErr)
      case Success(Right(bundle)) =>
        onComplete(getHistory) {
          case Failure(_) =>
            ServiceUnavailable("Node history is not ready yet")
          case Success(history) =>
            history.bestHeaderIdAtHeight(bundle.snapshotTipHeight) match {
              case Some(canonicalId)
                  if canonicalId.toLowerCase(Locale.ROOT) == bundle.snapshotTipId =>
                f(bundle, history)
              case Some(_) =>
                ServiceUnavailable(
                  s"NiPoPoW V2 snapshot tip ${bundle.snapshotTipHeight} does not match this node's canonical header chain"
                )
              case None =>
                ServiceUnavailable(
                  s"NiPoPoW V2 snapshot tip height ${bundle.snapshotTipHeight} is not yet in this node's canonical header chain " +
                  s"(current headersHeight=${history.headersHeight})"
                )
            }
        }
    }
  }

  private def parseOptionalTip(tipParam: Option[String]): Either[String, Option[Int]] =
    tipParam match {
      case None => Right(None)
      case Some(raw) =>
        Try(raw.trim.toInt).toEither
          .left.map(_ => s"Invalid tip height '$raw': expected positive integer")
          .flatMap { h =>
            if (h > 0) Right(Some(h))
            else Left(s"Invalid tip height '$raw': expected positive integer")
          }
    }

  private def serveArtifact(
    bundle: ValidatedNipopowV2Bundle,
    tipOpt: Option[Int],
    artifactOpt: Option[ValidatedNipopowV2Artifact],
    missingMessage: String
  ): Route = {
    tipOpt match {
      case Some(requestedTip) if requestedTip != bundle.snapshotTipHeight =>
        NotExists(
          s"Requested snapshot tip $requestedTip is not cached (serving snapshotTipHeight=${bundle.snapshotTipHeight})"
        )
      case _ =>
        artifactOpt match {
          case None =>
            NotExists(missingMessage)
          case Some(artifact) =>
            val cacheControl =
              if (tipOpt.isDefined) "public, max-age=31536000, immutable"
              else "public, max-age=60"
            respondWithHeader(RawHeader("Cache-Control", cacheControl)) {
              conditional(EntityTag(artifact.sha256)) {
                extractMethod { method =>
                  val entity =
                    if (method == HttpMethods.HEAD) {
                      HttpEntity.Default(ContentTypes.`application/octet-stream`, artifact.bytes, Source.empty)
                    } else {
                      HttpEntity.Default(
                        ContentTypes.`application/octet-stream`,
                        artifact.bytes,
                        FileIO.fromPath(artifact.path)
                      )
                    }
                  complete(entity)
                }
              }
            }
        }
    }
  }

  /**
    * EIP-0054 §4.1: `GET|HEAD /nipopow/v2/info`
    */
  def getInfoR: Route = (path("info") & pathEndOrSingleSlash & (get | head)) {
    withCanonicalBundle { (bundle, history) =>
      respondWithHeader(RawHeader("Cache-Control", "public, max-age=30")) {
        extractMethod { method =>
          val json = bundle.toInfoJson(history.fullBlockHeight)
          if (method == HttpMethods.HEAD) {
            val len = json.spaces2.getBytes(StandardCharsets.UTF_8).length.toLong
            complete(HttpEntity.Default(ContentTypes.`application/json`, len, Source.empty))
          } else {
            ApiResponse(json)
          }
        }
      }
    }
  }

  /**
    * EIP-0054 §4.2: `GET|HEAD /nipopow/v2/certificate?backend=zisk-stir|dual&encoding=gzip|raw[&tip=<height>]`
    */
  def getCertificateR: Route =
    (path("certificate") & pathEndOrSingleSlash & (get | head) &
      parameters("backend".?, "encoding".?, "tip".?)) {
      (backendOpt, encodingOpt, tipParam) =>
        val backendRaw = backendOpt.getOrElse("zisk-stir")
        val encodingRaw = encodingOpt.getOrElse("gzip")
        val backend = backendRaw.trim.toLowerCase(Locale.ROOT)
        val encoding = encodingRaw.trim.toLowerCase(Locale.ROOT)
        if (backend != "zisk-stir" && backend != "dual") {
          BadRequest(s"Unsupported backend '$backendRaw': expected 'zisk-stir' or 'dual'")
        } else if (encoding != "gzip" && encoding != "raw") {
          BadRequest(s"Unsupported encoding '$encodingRaw': expected 'gzip' or 'raw'")
        } else {
          parseOptionalTip(tipParam) match {
            case Left(err) => BadRequest(err)
            case Right(tipOpt) =>
              withCanonicalBundle { (bundle, _) =>
                serveArtifact(
                  bundle = bundle,
                  tipOpt = tipOpt,
                  artifactOpt = bundle.artifactForCertificate(backend, encoding),
                  missingMessage = s"Certificate artifact not available for backend=$backend, encoding=$encoding"
                )
              }
          }
        }
    }

  /**
    * EIP-0054 §4.3: `GET|HEAD /nipopow/v2/tail?encoding=gzip|raw[&tip=<height>]`
    */
  def getTailR: Route =
    (path("tail") & pathEndOrSingleSlash & (get | head) & parameters("encoding".?, "tip".?)) {
      (encodingOpt, tipParam) =>
        val encodingRaw = encodingOpt.getOrElse("gzip")
        val encoding = encodingRaw.trim.toLowerCase(Locale.ROOT)
        if (encoding != "gzip" && encoding != "raw") {
          BadRequest(s"Unsupported encoding '$encodingRaw': expected 'gzip' or 'raw'")
        } else {
          parseOptionalTip(tipParam) match {
            case Left(err) => BadRequest(err)
            case Right(tipOpt) =>
              withCanonicalBundle { (bundle, _) =>
                serveArtifact(
                  bundle = bundle,
                  tipOpt = tipOpt,
                  artifactOpt = bundle.artifactForTail(encoding),
                  missingMessage = s"Tail artifact not available for encoding=$encoding"
                )
              }
          }
        }
    }

  /**
    * EIP-0054 §4.4: `GET|HEAD /nipopow/v2/l1-archive[?tip=<height>]`
    */
  def getL1ArchiveR: Route =
    (path("l1-archive") & pathEndOrSingleSlash & (get | head) & parameters("tip".?)) { tipParam =>
      parseOptionalTip(tipParam) match {
        case Left(err) => BadRequest(err)
        case Right(tipOpt) =>
          withCanonicalBundle { (bundle, _) =>
            serveArtifact(
              bundle = bundle,
              tipOpt = tipOpt,
              artifactOpt = bundle.ziskL1Archive,
              missingMessage = "Optional ZisK L1 archive artifact is not served by this node"
            )
          }
      }
    }
}
