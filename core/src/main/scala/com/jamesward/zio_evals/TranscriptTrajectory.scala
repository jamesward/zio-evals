package com.jamesward.zio_evals

import java.time.{ Duration, Instant }
import zio.NonEmptyChunk
import zio.json.*
import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.fieldName
import com.jamesward.zio_evals.atif.*

// A run's prompt, `TranscriptEvent`s and `Timeline` as ATIF steps, and back.
// The prompt is the user step, at the run's start. Agent events group into
// agent steps in the order an LLM turn produces them (reasoning, message, tool
// calls, the LLM call's usage, the calls' results); an event that would go back
// in that order starts the next step, so reading the steps back gives the same
// events. A `Note` is a system step, an `LlmCall` the step's `metrics`.
//
// Times: a step's `timestamp` is its first event's. What ATIF has no field for
// goes in `extra`: each tool call's and result's `timestamp`, the message's
// (`message_timestamp`) and the LLM call's (in `metrics.extra`) when they aren't
// the step's first event, a result's `duration_ms` since its call, and a step's
// `duration_ms` since the previous step's last event. Also in `extra`: a tool
// result's `is_error`, a result's `tool_name` when no call in its step has that
// name, a tool call's `raw_input` when its input isn't exactly a compact JSON
// object, and an LLM call's `cache_creation_input_tokens`.
object TranscriptTrajectory:

  // What a trajectory written by `steps` holds.
  final case class Recorded(prompt: String, events: List[TranscriptEvent], timeline: Option[Timeline]) derives CanEqual

  // The agent zio-evals records its trajectories as.
  def agent(modelId: Option[String]): Agent =
    Agent(name = "zio-evals", version = ZioEvalsBuildInfo.version, modelName = modelId)

  def trajectory(
      agent: Agent,
      prompt: String,
      events: List[TranscriptEvent],
      usage: RunUsage,
      timeline: Option[Timeline] = None,
  ): Either[String, Trajectory] =
    for
      steps   <- steps(prompt, events, timeline)
      metrics <- finalMetrics(usage, steps.length)
    yield Trajectory(agent, steps, AtifVersion.Current, finalMetrics = Some(metrics))

  def steps(prompt: String, events: List[TranscriptEvent], timeline: Option[Timeline] = None): Either[String, NonEmptyChunk[Step]] =
    val aligned = timeline.filter(_.offsetsMs.length == events.length)
    val clock = Clock(aligned.map(_.startedAt))
    val timed = aligned.fold(events.map(_ -> Option.empty[Long]))(t => events.zip(t.offsetsMs.map(Some(_))))
    val start = aligned.map(_ => 0L)
    group(timed).zipWithIndex
      .foldLeft[Either[String, (Vector[Step], Option[Long])]](Right((Vector.empty, start))) { case (acc, (draft, i)) =>
        acc.flatMap((done, previousEnd) => toStep(i + 2, draft, previousEnd, clock).map(step => (done :+ step, draft.end)))
      }
      .map((rest, _) => NonEmptyChunk(Step.User(stepId = 1, message = Content(prompt), timestamp = clock.at(start)), rest*))

  // The prompt, events and timeline of steps written by `steps`. The timeline
  // is there when every event has a time with an offset.
  def events(steps: NonEmptyChunk[Step]): Either[String, Recorded] =
    steps.head match
      case Step.User(_, message, timestamp, None, _, _, _) =>
        for
          prompt <- text(message)
          timed  <- traverse(steps.tail.toList)(stepEvents).map(_.flatten)
        yield
          val startedAt = timestamp.flatMap(_.toInstant)
          val offsets = startedAt.flatMap(start =>
            allDefined(timed)(_._2.map(at => Duration.between(start, at).toMillis))
          )
          Recorded(prompt, timed.map(_._1), startedAt.zip(offsets).map((start, o) => Timeline(start, o.toVector)))
      case first =>
        Left(s"step ${first.stepId}: expected the first step to be the user's prompt")

  // A backend reports 0 for a metric it doesn't have (see `AgentRunResult`), so
  // a 0 is left out rather than claimed. `cacheCreationTokens` has no ATIF
  // field; the spec puts it in `extra` as `cache_creation_input_tokens`.
  def finalMetrics(usage: RunUsage, steps: Int): Either[String, FinalMetrics] =
    Extra.write(Extra.Metrics(reported(usage.cacheCreationTokens))).map(extra =>
      FinalMetrics(
        totalPromptTokens = reported(usage.inputTokens),
        totalCompletionTokens = reported(usage.outputTokens),
        totalCachedTokens = reported(usage.cacheReadTokens),
        totalCostUsd = reportedCost(usage.costUsd),
        totalSteps = Some(steps),
        extra = extra,
      )
    )

  // The usage `finalMetrics` wrote; what it leaves out was not reported, so 0.
  def usage(metrics: Option[FinalMetrics]): Either[String, RunUsage] =
    metrics.fold(Right(RunUsage.zero)) { m =>
      Extra.read[Extra.Metrics](m.extra).map(extra =>
        RunUsage(
          m.totalPromptTokens.getOrElse(0L),
          m.totalCompletionTokens.getOrElse(0L),
          m.totalCachedTokens.getOrElse(0L),
          extra.cacheCreationTokens.getOrElse(0L),
          m.totalCostUsd.getOrElse(0.0),
        )
      )
    }

  private type At = Option[Long]

  // Event times (ms since the run's start) as ATIF timestamps.
  private final case class Clock(startedAt: Option[Instant]):
    def at(offset: At): Option[Timestamp] = startedAt.zip(offset).map((start, ms) => Timestamp(start.plusMillis(ms)))

  private def reported(n: Long): Option[Long] = Option.when(n != 0)(n)
  private def reportedCost(usd: Double): Option[Double] = Option.when(usd != 0.0)(usd)

  // One step's worth of events, each with its time, before numbering.
  private enum Draft:
    case Note(text: String, at: At)
    case Turn(
        reasoning: Option[(String, At)] = None,
        message: Option[(String, At)] = None,
        calls: Vector[(TranscriptEvent.ToolCall, At)] = Vector.empty,
        llm: Option[(RunUsage, At)] = None,
        results: Vector[(TranscriptEvent.ToolResult, At)] = Vector.empty,
    )

    def times: List[At] = this match
      case Note(_, at) => List(at)
      case turn: Turn =>
        turn.reasoning.map(_._2).toList ++ turn.message.map(_._2) ++ turn.calls.map(_._2) ++ turn.llm.map(_._2) ++
          turn.results.map(_._2)

    def end: At = times.flatten.maxOption

  private def group(events: List[(TranscriptEvent, At)]): Vector[Draft] =
    val (done, open) = events.foldLeft((Vector.empty[Draft], Option.empty[Draft.Turn])) { case ((done, open), (event, at)) =>
      def closed = done ++ open
      event match
        case TranscriptEvent.Thinking(text) =>
          (closed, Some(Draft.Turn(reasoning = Some(text -> at))))
        // An empty message is a step of its own: in a step with other content,
        // an empty message reads as no message.
        case TranscriptEvent.AgentMessage("") =>
          (closed :+ Draft.Turn(message = Some("" -> at)), None)
        case TranscriptEvent.AgentMessage(text) =>
          open match
            case Some(turn) if turn.message.isEmpty && turn.calls.isEmpty && turn.llm.isEmpty && turn.results.isEmpty =>
              (done, Some(turn.copy(message = Some(text -> at))))
            case Some(_) | None => (closed, Some(Draft.Turn(message = Some(text -> at))))
        case call: TranscriptEvent.ToolCall =>
          open match
            case Some(turn) if turn.llm.isEmpty && turn.results.isEmpty => (done, Some(turn.copy(calls = turn.calls :+ (call -> at))))
            case Some(_) | None                                       => (closed, Some(Draft.Turn(calls = Vector(call -> at))))
        case TranscriptEvent.LlmCall(usage) =>
          open match
            case Some(turn) if turn.llm.isEmpty && turn.results.isEmpty => (done, Some(turn.copy(llm = Some(usage -> at))))
            case Some(_) | None                                       => (closed, Some(Draft.Turn(llm = Some(usage -> at))))
        case result: TranscriptEvent.ToolResult =>
          open match
            case Some(turn) => (done, Some(turn.copy(results = turn.results :+ (result -> at))))
            case None       => (done, Some(Draft.Turn(results = Vector(result -> at))))
        case TranscriptEvent.Note(text) =>
          (closed :+ Draft.Note(text, at), None)
    }
    done ++ open

  private def toStep(stepId: Int, draft: Draft, previousEnd: At, clock: Clock): Either[String, Step] =
    val duration = draft.end.zip(previousEnd).map(_ - _)
    val first = clock.at(draft.times.headOption.flatten)
    draft match
      case Draft.Note(text, _) =>
        Extra.write(Extra.Step(duration)).map(extra => Step.System(stepId, Content(text), timestamp = first, extra = extra))
      case turn: Draft.Turn =>
        val calls = turn.calls.zipWithIndex.map { case ((call, at), i) => (ToolCallId(s"call_${stepId}_${i + 1}"), call, at) }
        // the message's and the LLM call's own times, where they aren't the step's
        val messageAt = turn.reasoning.flatMap(_ => turn.message.flatMap(m => clock.at(m._2)))
        val llmFirst = turn.reasoning.isEmpty && turn.message.isEmpty && turn.calls.isEmpty
        for
          toolCalls <- traverse(calls.toList)((id, call, at) => toolCall(id, call, clock.at(at)))
          results   <- traverse(matchResults(calls, turn.results).toList) { case (call, (result, at)) =>
                         observation(call.map(_._1), result, clock.at(at), call.flatMap(_._2).zip(at).map((c, r) => r - c))
                       }
          metrics   <- traverseOption(turn.llm)((usage, at) => stepMetrics(usage, if llmFirst then None else clock.at(at)))
          extra     <- Extra.write(Extra.Step(duration, messageAt))
        yield Step.Agent(
          stepId,
          // a turn without a message has an empty one: ATIF's message is required
          Content(turn.message.fold("")(_._1)),
          timestamp = first,
          reasoningContent = turn.reasoning.map(_._1),
          toolCalls = toolCalls,
          observation = NonEmptyChunk.fromIterableOption(results).map(Observation(_)),
          metrics = metrics,
          llmCallCount = turn.llm.map(_ => 1),
          extra = extra,
        )

  private def stepMetrics(usage: RunUsage, at: Option[Timestamp]): Either[String, Metrics] =
    Extra.write(Extra.Metrics(reported(usage.cacheCreationTokens), at)).map(extra =>
      Metrics(
        promptTokens = reported(usage.inputTokens),
        completionTokens = reported(usage.outputTokens),
        cachedTokens = reported(usage.cacheReadTokens),
        costUsd = reportedCost(usage.costUsd),
        extra = extra,
      )
    )

  private def toolCall(id: ToolCallId, call: TranscriptEvent.ToolCall, at: Option[Timestamp]): Either[String, ToolCall] =
    val (arguments, rawInput) = call.input.fromJson[Json.Obj] match
      case Right(arguments) if arguments.toJson == call.input => (arguments, None)
      case parsed                                            => (parsed.getOrElse(Json.Obj()), Some(call.input))
    Extra.write(Extra.ToolCall(rawInput, at)).map(extra => ToolCall(id, call.name, arguments, extra = extra))

  // Each result answers the first call of its tool name not yet answered.
  private def matchResults(
      calls: Vector[(ToolCallId, TranscriptEvent.ToolCall, At)],
      results: Vector[(TranscriptEvent.ToolResult, At)],
  ): Vector[(Option[(ToolCallId, At)], (TranscriptEvent.ToolResult, At))] =
    results.foldLeft((Vector.empty[(Option[(ToolCallId, At)], (TranscriptEvent.ToolResult, At))], Set.empty[ToolCallId])) {
      case ((matched, answered), timed @ (result, _)) =>
        val call = calls.collectFirst { case (id, c, at) if c.name == result.name && !answered.contains(id) => (id, at) }
        (matched :+ (call -> timed), answered ++ call.map(_._1))
    }._1

  private def observation(
      callId: Option[ToolCallId],
      result: TranscriptEvent.ToolResult,
      at: Option[Timestamp],
      durationMs: Option[Long],
  ): Either[String, ObservationResult] =
    val extra = Extra.Result(Option.when(result.isError)(true), Option.when(callId.isEmpty)(result.name), at, durationMs)
    Extra.write(extra).map(extra => ObservationResult(callId, Some(Content(result.text)), extra = extra))

  private type Timed = (TranscriptEvent, Option[Instant])

  private def stepEvents(step: Step): Either[String, List[Timed]] = step match
    case Step.System(_, message, timestamp, None, _, _, _) =>
      text(message).map(t => List(TranscriptEvent.Note(t) -> timestamp.flatMap(_.toInstant)))
    case agent: Step.Agent => agentEvents(agent)
    case other             => Left(s"step ${other.stepId}: not a step a transcript writes")

  private def agentEvents(step: Step.Agent): Either[String, List[Timed]] =
    val stepAt = step.timestamp.flatMap(_.toInstant)
    def own(at: Option[Timestamp]) = at.flatMap(_.toInstant).orElse(stepAt)
    val names = step.toolCalls.map(call => call.id -> call.functionName).toMap
    val results = step.observation.toList.flatMap(_.results.toList)
    for
      extra   <- Extra.read[Extra.Step](step.extra)
      message <- text(step.message)
      calls   <- traverse(step.toolCalls)(callEvent(_, own))
      llm     <- traverseOption(step.metrics)(llmEvent(_, own))
      outputs <- traverse(results)(resultEvent(names, _, own))
    yield
      val hasOther = step.reasoningContent.nonEmpty || calls.nonEmpty || llm.nonEmpty || outputs.nonEmpty
      step.reasoningContent.map(r => TranscriptEvent.Thinking(r) -> stepAt).toList ++
        Option.when(message.nonEmpty || !hasOther)(TranscriptEvent.AgentMessage(message) -> own(extra.messageTimestamp)).toList ++
        calls ++ llm ++ outputs

  private def callEvent(call: ToolCall, own: Option[Timestamp] => Option[Instant]): Either[String, Timed] =
    Extra.read[Extra.ToolCall](call.extra).map(extra =>
      TranscriptEvent.ToolCall(call.functionName, extra.rawInput.getOrElse(call.arguments.toJson)) -> own(extra.timestamp)
    )

  private def llmEvent(metrics: Metrics, own: Option[Timestamp] => Option[Instant]): Either[String, Timed] =
    Extra.read[Extra.Metrics](metrics.extra).map(extra =>
      val usage = RunUsage(
        metrics.promptTokens.getOrElse(0L),
        metrics.completionTokens.getOrElse(0L),
        metrics.cachedTokens.getOrElse(0L),
        extra.cacheCreationTokens.getOrElse(0L),
        metrics.costUsd.getOrElse(0.0),
      )
      TranscriptEvent.LlmCall(usage) -> own(extra.timestamp)
    )

  private def resultEvent(
      names: Map[ToolCallId, String],
      result: ObservationResult,
      own: Option[Timestamp] => Option[Instant],
  ): Either[String, Timed] =
    for
      extra  <- Extra.read[Extra.Result](result.extra)
      name   <- result.sourceCallId.flatMap(names.get).orElse(extra.toolName)
                  .toRight("an observation result names no tool call and no tool_name")
      output <- result.content.fold(Right(""))(text)
    yield TranscriptEvent.ToolResult(name, output, extra.isError.contains(true)) -> own(extra.timestamp)

  private def text(content: Content): Either[String, String] = content match
    case Content.Text(text) => Right(text)
    case Content.Parts(_)   => Left("multimodal content has no transcript event")

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))

  private def traverseOption[A, B](a: Option[A])(f: A => Either[String, B]): Either[String, Option[B]] =
    a.fold(Right(None))(f(_).map(Some(_)))

  private def allDefined[A, B](as: List[A])(f: A => Option[B]): Option[List[B]] =
    as.foldRight[Option[List[B]]](Some(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
