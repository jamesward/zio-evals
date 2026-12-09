package com.jamesward.zio_evals

import zio.schema.Schema
import zio.schema.codec.JsonCodec.jsonCodec
import com.jamesward.zio_evals.atif.AtifJson

// Schema-derived JSON encode/decode for the eval domain types (notably
// `EvalTranscript`), so a host can persist a transcript as a JSON string
// without hand-rolling a codec. Uses the same schema-based codec everywhere so
// the on-disk shape is stable and matches the derived `Schema`. Absent optional
// fields are left out rather than written as `null`, as ATIF writers do.
object EvalCodecs:

  def encode[A](a: A)(using schema: Schema[A]): String =
    jsonCodec(AtifJson.config)(schema).encodeJson(a, None).toString

  def decode[A](s: String)(using schema: Schema[A]): Either[String, A] =
    jsonCodec(AtifJson.config)(schema).decodeJson(s)
