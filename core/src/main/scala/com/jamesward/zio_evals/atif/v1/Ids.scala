package com.jamesward.zio_evals.atif.v1

import java.time.{ Instant, LocalDate, LocalDateTime, OffsetDateTime }
import scala.util.Try
import zio.schema.Schema

// Correlates an observation result (`source_call_id`) with the tool call it answers.
opaque type ToolCallId = String

object ToolCallId:
  def apply(value: String): ToolCallId = value
  extension (id: ToolCallId) def value: String = id
  given Schema[ToolCallId] = Schema[String].transform(apply, _.value)
  given CanEqual[ToolCallId, ToolCallId] = CanEqual.derived

// Identifies one trajectory document; the resolution key for embedded subagents.
opaque type TrajectoryId = String

object TrajectoryId:
  def apply(value: String): TrajectoryId = value
  extension (id: TrajectoryId) def value: String = id
  given Schema[TrajectoryId] = Schema[String].transform(apply, _.value)
  given CanEqual[TrajectoryId, TrajectoryId] = CanEqual.derived

// Identifies an agent run. Run-scoped: several trajectories may share one.
opaque type SessionId = String

object SessionId:
  def apply(value: String): SessionId = value
  extension (id: SessionId) def value: String = id
  given Schema[SessionId] = Schema[String].transform(apply, _.value)
  given CanEqual[SessionId, SessionId] = CanEqual.derived

// An ISO 8601 timestamp, kept as written. Producers write offset times
// ("2025-10-16T14:30:00Z") and local ones ("2025-10-10T06:10:15.158090", as
// OpenHands does); the reference implementation accepts both.
opaque type Timestamp = String

object Timestamp:
  def apply(instant: Instant): Timestamp = instant.toString

  def parse(value: String): Either[String, Timestamp] =
    Try(OffsetDateTime.parse(value))
      .orElse(Try(LocalDateTime.parse(value)))
      .orElse(Try(LocalDate.parse(value)))
      .toEither
      .left.map(_ => s"invalid ISO 8601 timestamp '$value'")
      .map(_ => value)

  extension (t: Timestamp)
    def value: String = t
    // The instant, for a timestamp with an offset; a local time names none.
    def toInstant: Option[Instant] = Try(OffsetDateTime.parse(t).toInstant).toOption

  given Schema[Timestamp] = Schema[String].transformOrFail(parse, t => Right(t.value))
  given CanEqual[Timestamp, Timestamp] = CanEqual.derived
