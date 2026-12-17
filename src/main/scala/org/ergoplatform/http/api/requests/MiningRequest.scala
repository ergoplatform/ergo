package org.ergoplatform.http.api.requests

import io.circe.Decoder
import io.circe.Encoder
import io.circe.syntax._
import io.circe.Json
import io.circe.JsonObject
import org.ergoplatform.modifiers.mempool.ErgoTransaction
import org.ergoplatform.settings.Algos

/**
  * Represents a request to generate a candidate with the given transactions and miner public key.
  *
  * @param txs      Transactions to include in the block candidate
  * @param pk       String Hexadecimal representation of public key to use as minerPk
  * @param extension Optional key-value field to write into the candidate's extension section, see
  *                  `CandidateGenerator.checkExtensionField`. If present, it must be an object with base16 `key`
  *                  and `value`, else the request does not decode. A null field is the same as no field.
  */
case class MiningRequest(txs: Seq[ErgoTransaction], pk: String, extension: Option[(Array[Byte], Array[Byte])] = None)

object MiningRequest {
  implicit val miningRequestEncoder: Encoder[MiningRequest] = { request =>
    Json.obj(
      "txs" -> request.txs.asJson,
      "pk" -> Json.fromString(request.pk)
    ).deepMerge(Json.fromFields(request.extension.map { case (k, v) =>
      "extension" -> Json.obj("key" -> Algos.encode(k).asJson, "value" -> Algos.encode(v).asJson)
    }))
  }

  // the reason only, emapTry would put the whole stack trace into the failure message
  private val hexDecoder: Decoder[Array[Byte]] =
    Decoder.decodeString.emap(s => Algos.decode(s).toEither.left.map(_.toString))

  private val extensionDecoder: Decoder[(Array[Byte], Array[Byte])] = { cursor =>
    for {
      // not an object is reported as such, not as a missing key
      _ <- cursor.as[JsonObject]
      key <- cursor.downField("key").as(hexDecoder)
      value <- cursor.downField("value").as(hexDecoder)
    } yield key -> value
  }

  implicit val miningRequestDecoder: Decoder[MiningRequest] = { cursor =>
    for {
      txs <- cursor.downField("txs").as[Seq[ErgoTransaction]]
      pk <- cursor.downField("pk").as[String]
      // absent or null is None, anything else must decode
      extension <- cursor.downField("extension").as(Decoder.decodeOption(extensionDecoder))
    } yield MiningRequest(txs, pk, extension)
  }
}
