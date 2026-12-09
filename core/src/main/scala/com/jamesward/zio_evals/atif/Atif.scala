package com.jamesward.zio_evals.atif

import zio.schema.Schema
import zio.schema.codec.JsonCodec

// Reads and writes ATIF documents (https://github.com/harbor-framework/harbor/blob/main/rfcs/0001-trajectory-format.md).
object Atif:

  given codec: zio.json.JsonCodec[Trajectory] = JsonCodec.jsonCodec(AtifJson.config)(Schema[Trajectory])

  def encode(trajectory: Trajectory, indent: Option[Int] = None): String =
    codec.encoder.encodeJson(trajectory, indent).toString

  // Checks the ATIF rules too: a `Right` is a valid trajectory.
  def decode(json: String): Either[String, Trajectory] =
    codec.decoder.decodeJson(json)
