package com.jamesward.zio_evals

import java.time.{ Duration, Instant }
import zio.json.ast.Json
import com.jamesward.zio_evals.atif.{ ActionId, Extra, StepSource, TrajectoryEntry }

// A tool call's time in a trajectory, from the call to its result.
final case class ToolSpan(callId: ActionId, name: String, arguments: Json.Obj, start: Instant, end: Instant):
  def duration: Duration = Duration.between(start, end)
  def durationMs: Long = math.max(0L, duration.toMillis)

object ToolSpan:
  given CanEqual[ToolSpan, ToolSpan] = CanEqual.derived

  // The actions of a trajectory's agent steps that were called and have a
  // result, in the order they started. An action starts at its `start_time`,
  // else its step's, and ends at its `end_time`. One with no result, or no
  // time, has no span. zio-evals' extension on an action that isn't what it
  // writes is an error.
  def of(trajectory: TrajectoryEntry): Either[String, List[ToolSpan]] =
    val actions = trajectory.steps.filter(_.source == StepSource.Agent).flatMap(step => step.actions.map(step -> _))
    traverse(actions) { (step, action) =>
      Extra.read[Extra.Action](action.extensions).map { ext =>
        for
          _     <- Option.when(!ext.uncalled.contains(true) && action.output.nonEmpty)(())
          start <- action.startTime.orElse(step.startTime).map(_.toInstant)
          end   <- action.endTime.map(_.toInstant)
        yield ToolSpan(action.actionId, action.name.value, action.arguments.getOrElse(Json.Obj()), start, end)
      }
    }.map(_.flatten.sortBy(_.start))

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
