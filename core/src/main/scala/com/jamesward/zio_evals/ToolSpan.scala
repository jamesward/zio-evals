package com.jamesward.zio_evals

import java.time.{ Duration, Instant }
import zio.json.ast.Json
import com.jamesward.zio_evals.atif.{ Extra, Step, Timestamp, ToolCallId, Trajectory }

// A tool call's time in a trajectory, from the call to its result.
final case class ToolSpan(callId: ToolCallId, name: String, arguments: Json.Obj, start: Instant, end: Instant):
  def duration: Duration = Duration.between(start, end)
  def durationMs: Long = math.max(0L, duration.toMillis)

object ToolSpan:
  given CanEqual[ToolSpan, ToolSpan] = CanEqual.derived

  // The tool calls of a trajectory's agent steps, in the order they started. A
  // call starts at its `extra.timestamp`, else its step's, and ends at its
  // result's `extra.timestamp`, else its start plus the result's
  // `extra.duration_ms`. A call with no result, or no time, has no span. An
  // `extra` that isn't what zio-evals writes is an error.
  def of(trajectory: Trajectory): Either[String, List[ToolSpan]] =
    traverse(trajectory.steps.toList.collect { case step: Step.Agent => step })(spans).map(_.flatten.sortBy(_.start))

  private def spans(step: Step.Agent): Either[String, List[ToolSpan]] =
    val observed = step.observation.toList.flatMap(_.results.toList).flatMap(r => r.sourceCallId.map(_ -> r.extra))
    for
      results <- traverse(observed)((id, extra) => Extra.read[Extra.Result](extra).map(id -> _)).map(_.toMap)
      calls   <- traverse(step.toolCalls)(call => Extra.read[Extra.ToolCall](call.extra).map(call -> _))
    yield calls.flatMap { (call, extra) =>
      for
        start  <- instant(extra.timestamp).orElse(instant(step.timestamp))
        result <- results.get(call.id)
        end    <- instant(result.timestamp).orElse(result.durationMs.map(start.plusMillis))
      yield ToolSpan(call.id, call.functionName, call.arguments, start, end)
    }

  private def instant(at: Option[Timestamp]): Option[Instant] = at.flatMap(_.toInstant)

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
