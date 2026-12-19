package com.jamesward.zio_evals.atif.v1

import zio.schema.Schema
import zio.schema.codec.JsonCodec
import com.jamesward.zio_evals.atif.AtifJson

// Reads ATIF v1 documents (https://github.com/harbor-framework/harbor/blob/main/rfcs/0001-trajectory-format.md),
// to upgrade them to v2 (`V1Upgrade`). zio-evals writes only v2.
object V1:

  private val decoder: zio.json.JsonDecoder[Trajectory] = JsonCodec.jsonDecoder(AtifJson.config)(Schema[Trajectory])

  // Checks the ATIF v1 rules too: a `Right` is a valid trajectory.
  def decode(json: String): Either[String, Trajectory] =
    decoder.decodeJson(json)
