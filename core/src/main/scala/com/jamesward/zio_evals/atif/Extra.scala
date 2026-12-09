package com.jamesward.zio_evals.atif

import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.fieldName
import AtifJson.given

// The `extra` fields zio-evals writes and its inspector reads: what ATIF has no
// field for (when each call, result and message happened, a result's failure,
// each exchange with a model whole). Another producer uses them to be read the
// same way; one with an `extra` of other shapes is shown as it is.
object Extra:

  // An agent or system step's `extra`.
  final case class Step(
      // since the previous step's last event
      @fieldName("duration_ms") durationMs: Option[Long] = None,
      // the message's time, when it isn't the step's first event
      @fieldName("message_timestamp") messageTimestamp: Option[Timestamp] = None,
      // the exchanges with models that made the step, in order
      exchanges: List[Exchange] = Nil,
  ) derives Schema

  // A tool call's `extra`.
  final case class ToolCall(
      // the call's input as the agent wrote it, when it isn't exactly a compact JSON object
      @fieldName("raw_input") rawInput: Option[String] = None,
      timestamp: Option[Timestamp] = None,
  ) derives Schema

  // An observation result's `extra`.
  final case class Result(
      @fieldName("is_error") isError: Option[Boolean] = None,
      // the tool, when no call of the step is the result's
      @fieldName("tool_name") toolName: Option[String] = None,
      timestamp: Option[Timestamp] = None,
      // since its call
      @fieldName("duration_ms") durationMs: Option[Long] = None,
  ) derives Schema

  // A step's `metrics.extra`.
  final case class Metrics(
      @fieldName("cache_creation_input_tokens") cacheCreationTokens: Option[Long] = None,
      // the LLM call's time, when it isn't the step's first event
      timestamp: Option[Timestamp] = None,
  ) derives Schema

  // One exchange with a model (an LLM, a decision model), request and response
  // whole: what a replay of it needs. `kind` is the producer's ("llm",
  // "decision", ...); `timestamp` is when it started.
  final case class Exchange(
      kind: String,
      model: String,
      timestamp: Option[Timestamp] = None,
      @fieldName("duration_ms") durationMs: Option[Long] = None,
      request: Json,
      response: Option[Json] = None,
      error: Option[String] = None,
      @fieldName("input_tokens") inputTokens: Option[Long] = None,
      @fieldName("output_tokens") outputTokens: Option[Long] = None,
  ) derives Schema

  // `a` as an `extra`, or none when it sets nothing.
  def write[A: Schema](a: A): Either[String, Option[Json.Obj]] =
    AtifJson.toObj(a).map(obj => Option.when(obj.fields.nonEmpty)(obj))

  // An `extra` as `A`; no `extra` is `A` with nothing set.
  def read[A](extra: Option[Json.Obj])(using schema: Schema[A]): Either[String, A] =
    AtifJson.fromObj[A](extra.getOrElse(Json.Obj()))
