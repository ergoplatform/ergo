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
  * @param extensionFields Key-value fields to write into the candidate's extension section in this order, see
  *                        `CandidateGenerator.checkExtensionFields`. In JSON, `extension` is a list of objects with
  *                        base16 `key` and `value`, else the request does not decode. A null or absent list is the
  *                        same as an empty one.
  */
case class MiningRequest(txs: Seq[ErgoTransaction],
                         pk: String,
                         extensionFields: Seq[(Array[Byte], Array[Byte])] = Seq.empty)

object MiningRequest {
  implicit val miningRequestEncoder: Encoder[MiningRequest] = { request =>
    Json.obj(
      "txs" -> request.txs.asJson,
      "pk" -> Json.fromString(request.pk)
    ).deepMerge(Json.fromFields(
      if (request.extensionFields.isEmpty) {
        Seq.empty
      } else {
        Seq("extension" -> Json.fromValues(request.extensionFields.map { case (k, v) =>
          Json.obj("key" -> Algos.encode(k).asJson, "value" -> Algos.encode(v).asJson)
        }))
      }
    ))
  }

  // the reason only, emapTry would put the whole stack trace into the failure message
  private val hexDecoder: Decoder[Array[Byte]] =
    Decoder.decodeString.emap(s => Algos.decode(s).toEither.left.map(_.toString))

  private val extensionFieldDecoder: Decoder[(Array[Byte], Array[Byte])] = { cursor =>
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
      // absent or null is no fields, anything else must be a list, a bad element is reported with its index
      extensionFields <- cursor.downField("extension")
        .as(Decoder.decodeOption(Decoder.decodeSeq(extensionFieldDecoder)))
        .map(_.getOrElse(Seq.empty))
    } yield MiningRequest(txs, pk, extensionFields)
  }
}
