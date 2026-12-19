package com.jamesward.zio_evals.atif

import scala.compiletime.error
import zio.schema.Schema
import AtifJson.given

// Companions for the opaque types over `String` and numbers whose values ATIF
// constrains (a non-empty identifier, a count that can't be negative). `from`
// checks a runtime value; `apply` takes a literal and checks it when it compiles.
abstract class NonEmptyText[T](what: String)(using toT: String =:= T, fromT: T =:= String):
  def from(value: String): Either[String, T] =
    if value.isEmpty then Left(s"$what must not be empty") else Right(toT(value))

  inline def apply(inline value: String): T =
    inline if value == "" then error("must not be empty") else toT(value)

  extension (t: T) def value: String = fromT(t)

  given Schema[T]        = Schema[String].transformOrFail(from, t => Right(fromT(t)))
  given CanEqual[T, T]   = CanEqual.derived
  given Ordering[T]      = Ordering.by(fromT(_))

abstract class Bounded[N, T](what: String, min: N, max: Option[N] = None)(using
    toT: N =:= T,
    fromT: T =:= N,
    num: Numeric[N],
    schema: Schema[N],
):
  def from(value: N): Either[String, T] =
    if num.lt(value, min) then Left(s"$what must be >= $min, got $value")
    else max.filter(num.gt(value, _)).fold(Right(toT(value)))(m => Left(s"$what must be <= $m, got $value"))

  extension (t: T) def value: N = fromT(t)

  given Schema[T]      = schema.transformOrFail(from, t => Right(fromT(t)))
  given CanEqual[T, T] = CanEqual.derived
  given Ordering[T]    = Ordering.by(fromT(_))(using num)

// A string of at least one character, where ATIF asks for one and has no more specific type.
opaque type NonEmptyString = String
object NonEmptyString extends NonEmptyText[NonEmptyString]("the value")

opaque type SessionId = String
object SessionId extends NonEmptyText[SessionId]("session_id")

opaque type TrajectoryId = String
object TrajectoryId extends NonEmptyText[TrajectoryId]("trajectory_id")

opaque type EventId = String
object EventId extends NonEmptyText[EventId]("event_id")

// Unique within a trajectory: correlates an action's declaration, its updates and its content marker.
opaque type ActionId = String
object ActionId extends NonEmptyText[ActionId]("action_id")

// The provider's inference id: events that share one fold into one step.
opaque type ResponseId = String
object ResponseId extends NonEmptyText[ResponseId]("response_id")

opaque type AgentName = String
object AgentName extends NonEmptyText[AgentName]("an agent name")

opaque type ToolName = String
object ToolName extends NonEmptyText[ToolName]("a tool name")

opaque type SkillName = String
object SkillName extends NonEmptyText[SkillName]("a skill name")

opaque type McpServerName = String
object McpServerName extends NonEmptyText[McpServerName]("an MCP server name")

// The key `Action.environment_name` refers to.
opaque type EnvironmentName = String
object EnvironmentName extends NonEmptyText[EnvironmentName]("an environment name")

// An IANA media type ("image/png").
opaque type MediaType = String
object MediaType extends NonEmptyText[MediaType]("media_type")

// An Agentic Resource Discovery URN (`urn:air:<publisher>:<namespace>:<name>`) or another identifier.
opaque type Identifier = String
object Identifier extends NonEmptyText[Identifier]("an identifier")

// Token counts (int64, >= 0).
opaque type Tokens = Long
object Tokens extends Bounded[Long, Tokens]("a token count", 0L)

// Byte sizes (int64, >= 0).
opaque type Bytes = Long
object Bytes extends Bounded[Long, Bytes]("a byte size", 0L)

// Counts (int32, >= 0): steps, LLM calls, retries, lines.
opaque type Count = Int
object Count extends Bounded[Int, Count]("a count", 0)

// Counts of at least one (int32): redacted spans, media candidates.
opaque type PositiveCount = Int
object PositiveCount extends Bounded[Int, PositiveCount]("a count", 1)

// A 1-based step index within a trajectory.
opaque type StepId = Int
object StepId extends Bounded[Int, StepId]("step_id", 1):
  val First: StepId = 1
  extension (id: StepId) def next: StepId = id + 1

// A 1-based line in a file.
opaque type LineNumber = Int
object LineNumber extends Bounded[Int, LineNumber]("a line number", 1)

// A 1-based position in an events stream (int64).
opaque type EventSeq = Long
object EventSeq extends Bounded[Long, EventSeq]("seq", 1L)

opaque type HttpStatus = Int
object HttpStatus extends Bounded[Int, HttpStatus]("an HTTP status", 100, Some(599))

opaque type Usd = Double
object Usd extends Bounded[Double, Usd]("a cost", 0.0)

opaque type Millis = Double
object Millis extends Bounded[Double, Millis]("a duration in ms", 0.0)

opaque type Seconds = Double
object Seconds extends Bounded[Double, Seconds]("a duration in seconds", 0.0)

opaque type NonNegativeNumber = Double
object NonNegativeNumber extends Bounded[Double, NonNegativeNumber]("the value", 0.0)
