package org.ergoplatform.http.api.requests

import io.circe.Decoder
import io.circe.Encoder
import io.circe.syntax._
import io.circe.Json
import org.ergoplatform.modifiers.mempool.ErgoTransaction
import org.ergoplatform.settings.Algos

/**
  * Represents a request to generate a candidate with the given transactions and miner public key.
  *
  * @param txs      Transactions to include in the block candidate
  * @param pk       String Hexadecimal representation of public key to use as minerPk
  * @param extension Optional key-value field to write into the candidate's extension section. Ignored (the
  *                  candidate is built as without it) if it can not be written, see
  *                  `CandidateGenerator.writableExtensionField`, or if it can not be decoded.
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

  implicit val miningRequestDecoder: Decoder[MiningRequest] = { cursor =>
    def hex(name: String): Option[Array[Byte]] =
      cursor.downField("extension").downField(name).as[String].toOption.flatMap(Algos.decode(_).toOption)
    for {
      txs <- cursor.downField("txs").as[Seq[ErgoTransaction]]
      pk <- cursor.downField("pk").as[String]
    } yield MiningRequest(txs, pk, for { k <- hex("key"); v <- hex("value") } yield k -> v)
  }
}
