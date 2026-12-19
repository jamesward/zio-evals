package com.jamesward.zio_evals.atif

import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.fieldName
import AtifJson.given

// The extension payloads zio-evals writes and its inspector reads, under the
// namespace `com.jamesward.zio-evals`: what ATIF has no field for. Another
// producer uses them to be read the same way; other extensions are shown as
// they are.
object Extra:

  val Namespace: Either[String, com.jamesward.zio_evals.atif.Namespace] =
    com.jamesward.zio_evals.atif.Namespace.from("com.jamesward.zio-evals")

  // A step's: each exchange with a model that made it, in order.
  final case class Step(exchanges: List[Exchange] = Nil) derives Schema

  // An action's.
  final case class Action(
      // the call's input as the agent wrote it, when it isn't exactly a compact JSON object
      @fieldName("raw_input") rawInput: Option[String] = None,
      // a result no call of the step made (the action has its output, but wasn't invoked in the step's content)
      uncalled: Option[Boolean] = None,
  ) derives Schema

  // A content part's or a step metrics': when it happened, where that isn't the step's start.
  final case class Timed(timestamp: Option[Timestamp] = None) derives Schema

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

  // `a` as an object's `extensions`, or none when it sets nothing.
  def write[A: Schema](a: A): Either[String, Option[Extensions]] =
    for
      ns  <- Namespace
      obj <- AtifJson.toObj(a)
    yield Option.when(obj.fields.nonEmpty)(Map(ns -> obj))

  // Adds `a` to existing extensions.
  def add[A: Schema](a: A, to: Option[Extensions]): Either[String, Option[Extensions]] =
    write(a).map(ours => ours.fold(to)(o => Some(to.getOrElse(Map.empty) ++ o)))

  // zio-evals' payload in `extensions` as `A`; none is `A` with nothing set.
  def read[A](extensions: Option[Extensions])(using schema: Schema[A]): Either[String, A] =
    Namespace.flatMap(ns => AtifJson.fromObj[A](extensions.flatMap(_.get(ns)).getOrElse(Json.Obj())))
