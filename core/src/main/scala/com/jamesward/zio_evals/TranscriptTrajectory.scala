package com.jamesward.zio_evals

import java.time.{ Duration, Instant }
import zio.json.*
import zio.json.ast.Json
import com.jamesward.zio_evals.atif.*

// A run's prompt, `TranscriptEvent`s and `Timeline` as an ATIF v2 trajectory,
// and back. The prompt is the user step, at the run's start. Agent events
// group into agent steps in the order an LLM turn produces them (reasoning,
// message, tool calls, the LLM call's usage, the calls' results); an event
// that would go back in that order starts the next step, so reading the steps
// back gives the same events. A `Note` is a system step, an `LlmCall` the
// step's `metrics`.
//
// A step's content is its reasoning, its message and a marker for each tool
// call, in that order. Its actions are its calls: each with its result as its
// `output` (`errored` for a failed tool), the call's time as its `start_time`
// and the result's as its `end_time`. They're listed in the order the results
// came (calls with no result last), and a result no call of the step made is
// an action of its own (`Extra.Action.uncalled`). What ATIF has no field for
// is in zio-evals' extensions (`Extra`): a call's `raw_input` when its input
// isn't exactly a compact JSON object, the message's and the LLM call's times
// when they aren't the step's start, and each exchange with a model.
object TranscriptTrajectory:

  // What a trajectory written by `trajectory` holds.
  final case class Recorded(prompt: String, events: List[TranscriptEvent], timeline: Option[Timeline]) derives CanEqual

  // The id of the trajectory a transcript embeds (its document holds only it).
  val EmbeddedId: TrajectoryId = TrajectoryId("transcript")

  // A transcript's trajectory as JSON: its document's records in an array, each an
  // ATIF v2 line. An object is an ATIF v1 trajectory (what `EvalTranscript` version 2
  // held), read by upgrading it.
  def toJson(trajectory: TrajectoryEntry): Either[String, Json] =
    Atif.encode(TrajectoriesDocument(List(trajectory))).linesIterator.toList
      .foldRight[Either[String, List[Json]]](Right(Nil))((line, acc) => line.fromJson[Json].flatMap(j => acc.map(j :: _)))
      .map(records => Json.Arr(zio.Chunk.from(records)))

  def fromJson(json: Json): Either[String, TrajectoryEntry] =
    val document = json match
      case Json.Arr(records) => Atif.decode(records.map(_.toJson).mkString("", "\n", "\n"))
      // zio-evals' v1 trajectories have no ids: the upgrade names it
      case obj: Json.Obj =>
        Atif.readAny(obj.toJson, Some(EmbeddedId)).result.left.map(_.map(_.render).mkString("; ")).flatMap {
          case d: TrajectoriesDocument => Right(d)
          case _: EventsDocument       => Left("an events document, not a trajectory")
        }
      case _                 => Left("a transcript's trajectory is an array of ATIF records")
    document.flatMap(_.trajectories match
      case List(only) => Right(only)
      case other      => Left(s"a transcript's document holds one trajectory, not ${other.size}")
    )

  // The agent zio-evals records its trajectories as.
  def agent(modelId: Option[String]): AgentMetadata =
    AgentMetadata(name = AgentName("zio-evals"), version = Some(ZioEvalsBuildInfo.version),
      model = modelId.map(m => ModelMetadata(name = Some(m))))

  def trajectory(
      id: TrajectoryId,
      agent: AgentMetadata,
      prompt: String,
      events: List[TranscriptEvent],
      usage: RunUsage,
      timeline: Option[Timeline] = None,
  ): Either[String, TrajectoryEntry] =
    for
      steps   <- steps(prompt, events, timeline)
      metrics <- finalMetrics(usage, steps.length)
      count   <- Count.from(steps.length)
    yield
      val times = steps.flatMap(s => s.startTime.toList ++ s.endTime)
      TrajectoryEntry(id, Trajectory(
        ancestorTrajectoryIds = Some(Nil),
        startTime = times.minOption,
        endTime = times.maxOption,
        agent = agent,
        stepCount = Some(count),
        firstStepId = Some(StepId.First),
        finalMetrics = Some(metrics),
      ), steps)

  def steps(prompt: String, events: List[TranscriptEvent], timeline: Option[Timeline] = None): Either[String, List[Step]] =
    val aligned = timeline.filter(_.offsetsMs.length == events.length)
    val clock = Clock(aligned.map(_.startedAt))
    val timed = aligned.fold(events.map(_ -> Option.empty[Long]))(t => events.zip(t.offsetsMs.map(Some(_))))
    val start = clock.at(aligned.map(_ => 0L))
    val user = Step(StepId.First, source = StepSource.User, startTime = start, endTime = start,
      content = List(OutputPart.Text(prompt)))
    traverse(group(timed).zipWithIndex.toList)((draft, i) => StepId.from(i + 2).flatMap(toStep(_, draft, clock)))
      .map(user :: _)

  // The prompt, events and timeline of steps written by `steps`. The timeline
  // is there when every event has a time.
  def events(steps: List[Step]): Either[String, Recorded] =
    steps match
      case first :: rest if first.source == StepSource.User =>
        for
          prompt <- text(first.content)
          timed  <- traverse(rest)(stepEvents).map(_.flatten)
        yield
          val startedAt = first.startTime.map(_.toInstant)
          val offsets = startedAt.flatMap(start => allDefined(timed)(_._2.map(at => Duration.between(start, at).toMillis)))
          Recorded(prompt, timed.map(_._1), startedAt.zip(offsets).map((start, o) => Timeline(start, o.toVector)))
      case first :: _ => Left(s"step ${first.stepId.value}: expected the first step to be the user's prompt")
      case Nil        => Left("a transcript's trajectory has the user's prompt as its first step")

  // A backend reports 0 for a metric it doesn't have (see `AgentRunResult`), so
  // a 0 is left out rather than claimed.
  def finalMetrics(usage: RunUsage, steps: Int): Either[String, FinalMetrics] =
    for
      count <- Count.from(steps)
      cost  <- cost(usage.costUsd)
    yield
      val t = tokens(usage)
      FinalMetrics(
        totalInputTokens = t.input,
        totalOutputTokens = t.output,
        totalCacheReadTokens = t.cacheRead,
        totalCacheWriteTokens = t.cacheWrite,
        totalCostUsd = cost,
        totalSteps = Some(count),
      )

  // The usage `finalMetrics` wrote; what it leaves out was not reported, so 0.
  def usage(metrics: Option[FinalMetrics]): RunUsage =
    metrics.fold(RunUsage.zero)(m =>
      RunUsage(
        m.totalInputTokens.fold(0L)(_.value),
        m.totalOutputTokens.fold(0L)(_.value),
        m.totalCacheReadTokens.fold(0L)(_.value),
        m.totalCacheWriteTokens.fold(0L)(_.value),
        m.totalCostUsd.fold(0.0)(_.value),
      )
    )

  private type At = Option[Long]

  // Event times (ms since the run's start) as ATIF timestamps.
  private final case class Clock(startedAt: Option[Instant]):
    def at(offset: At): Option[Timestamp] = startedAt.zip(offset).map((start, ms) => Timestamp(start.plusMillis(ms)))

  private final case class TokenCounts(
      input: Option[Tokens],
      output: Option[Tokens],
      cacheRead: Option[Tokens],
      cacheWrite: Option[Tokens],
  )

  // ATIF's input tokens include both cache counts (as `RunUsage`'s do); cache
  // counts that don't fit in the input count are left out.
  private def tokens(usage: RunUsage): TokenCounts =
    def reported(n: Long) = Option.when(n > 0)(n).flatMap(Tokens.from(_).toOption)
    val input  = reported(usage.inputTokens)
    val cached = usage.cacheReadTokens.max(0) + usage.cacheCreationTokens.max(0)
    val fits   = input.exists(_.value >= cached)
    TokenCounts(input, reported(usage.outputTokens), reported(usage.cacheReadTokens).filter(_ => fits),
      reported(usage.cacheCreationTokens).filter(_ => fits))

  private def cost(usd: Double): Either[String, Option[Usd]] =
    if usd == 0.0 then Right(None) else Usd.from(usd).map(Some(_))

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
        // An empty message is a step of its own, as it was in ATIF v1 (where an
        // empty message in a step with other content read as no message).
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

  private def toStep(stepId: StepId, draft: Draft, clock: Clock): Either[String, Step] =
    val first = clock.at(draft.times.headOption.flatten)
    val end   = clock.at(draft.end)
    draft match
      case Draft.Note(text, _) =>
        Right(Step(stepId, source = StepSource.System, startTime = first, endTime = end, content = List(OutputPart.Text(text))))
      case turn: Draft.Turn =>
        // the message's and the LLM call's own times, where they aren't the step's start
        val messageAt = turn.reasoning.flatMap(_ => turn.message.flatMap(m => clock.at(m._2)))
        val llmFirst  = turn.reasoning.isEmpty && turn.message.isEmpty && turn.calls.isEmpty
        for
          calls    <- traverse(turn.calls.toList.zipWithIndex) { case ((call, at), i) =>
                        ActionId.from(s"call_${stepId.value}_${i + 1}").map((_, call, at))
                      }
          matched  = matchResults(calls.toVector, turn.results)
          answered <- traverse(matched.toList.zipWithIndex) { case ((call, (result, at)), i) =>
                        call match
                          case Some((id, c, callAt)) => toolCall(id, c, clock.at(callAt)).map(withResult(_, result, clock.at(at)))
                          case None                  => uncalled(stepId, i, result, clock.at(at))
                      }
          unanswered <- traverse(calls.filterNot((id, _, _) => matched.exists(_._1.exists(_._1 == id)))) { (id, c, at) =>
                          toolCall(id, c, clock.at(at))
                        }
          message  <- traverseOption(turn.message)((text, _) =>
                        Extra.write(Extra.Timed(messageAt)).map(ext => OutputPart.Text(text, extensions = ext))
                      )
          metrics  <- traverseOption(turn.llm)((usage, at) => stepMetrics(usage, if llmFirst then None else clock.at(at)))
        yield Step(
          stepId,
          source = StepSource.Agent,
          startTime = first,
          endTime = end,
          content = turn.reasoning.map((r, _) => OutputPart.Reasoning(ReasoningContent(text = Some(r)))).toList ++ message ++
            calls.map((id, _, _) => ActionMarker(id)),
          actions = answered ++ unanswered,
          metrics = metrics,
        )

  private def stepMetrics(usage: RunUsage, at: Option[Timestamp]): Either[String, StepMetrics] =
    for
      ext  <- Extra.write(Extra.Timed(at))
      cost <- cost(usage.costUsd)
    yield
      val t = tokens(usage)
      StepMetrics(inputTokens = t.input, outputTokens = t.output, cacheReadTokens = t.cacheRead,
        cacheWriteTokens = t.cacheWrite, costUsd = cost, extensions = ext)

  private def toolCall(id: ActionId, call: TranscriptEvent.ToolCall, at: Option[Timestamp]): Either[String, Action] =
    val (arguments, rawInput) = call.input.fromJson[Json.Obj] match
      case Right(arguments) if arguments.toJson == call.input => (Some(arguments), None)
      case Right(arguments)                                  => (Some(arguments), Some(call.input))
      case Left(_)                                           => (None, Some(call.input))
    for
      name <- ToolName.from(call.name)
      ext  <- Extra.write(Extra.Action(rawInput = rawInput))
    yield Action(id, name = name, arguments = arguments, startTime = at, extensions = ext)

  private def withResult(action: Action, result: TranscriptEvent.ToolResult, at: Option[Timestamp]): Action =
    action.copy(output = List(OutputPart.Text(result.text)), errored = Option.when(result.isError)(true), endTime = at)

  private def uncalled(stepId: StepId, i: Int, result: TranscriptEvent.ToolResult, at: Option[Timestamp])
      : Either[String, Action] =
    for
      id   <- ActionId.from(s"result_${stepId.value}_${i + 1}")
      name <- ToolName.from(result.name)
      ext  <- Extra.write(Extra.Action(uncalled = Some(true)))
    yield withResult(Action(id, name = name, extensions = ext), result, at)

  // Each result answers the first call of its tool name not yet answered.
  private def matchResults(
      calls: Vector[(ActionId, TranscriptEvent.ToolCall, At)],
      results: Vector[(TranscriptEvent.ToolResult, At)],
  ): Vector[(Option[(ActionId, TranscriptEvent.ToolCall, At)], (TranscriptEvent.ToolResult, At))] =
    results.foldLeft((Vector.empty[(Option[(ActionId, TranscriptEvent.ToolCall, At)], (TranscriptEvent.ToolResult, At))],
      Set.empty[ActionId])) { case ((matched, answered), timed @ (result, _)) =>
      val call = calls.find((id, c, _) => c.name == result.name && !answered.contains(id))
      (matched :+ (call -> timed), answered ++ call.map(_._1))
    }._1

  private type Timed = (TranscriptEvent, Option[Instant])

  private def stepEvents(step: Step): Either[String, List[Timed]] = step.source match
    case StepSource.System => text(step.content).map(t => List(TranscriptEvent.Note(t) -> step.startTime.map(_.toInstant)))
    case StepSource.Agent  => agentEvents(step)
    case StepSource.User   => Left(s"step ${step.stepId.value}: not a step a transcript writes")

  private def agentEvents(step: Step): Either[String, List[Timed]] =
    val stepAt = step.startTime.map(_.toInstant)
    def own(at: Option[Timestamp]) = at.map(_.toInstant).orElse(stepAt)
    for
      parts <- traverse(step.content) {
                 case OutputPart.Reasoning(r, _, _) => Right(List(TranscriptEvent.Thinking(r.text.getOrElse("")) -> stepAt))
                 case OutputPart.Text(text, _, ext) =>
                   Extra.read[Extra.Timed](ext).map(t => List(TranscriptEvent.AgentMessage(text) -> own(t.timestamp)))
                 case ActionMarker(id, _, _) =>
                   step.action(id).toRight(s"step ${step.stepId.value}: no action '${id.value}'").flatMap(callEvent(_, own))
                     .map(List(_))
                 case _: OutputPart.Data | _: OutputPart.Media => Left("multimodal content has no transcript event")
               }
      llm     <- traverseOption(step.metrics)(llmEvent(_, own))
      results <- traverse(step.actions.filter(_.output.nonEmpty))(resultEvent(_, own))
    yield parts.flatten ++ llm ++ results

  private def callEvent(action: Action, own: Option[Timestamp] => Option[Instant]): Either[String, Timed] =
    Extra.read[Extra.Action](action.extensions).map(ext =>
      val input = ext.rawInput.getOrElse(action.arguments.getOrElse(Json.Obj()).toJson)
      TranscriptEvent.ToolCall(action.name.value, input) -> own(action.startTime)
    )

  private def llmEvent(metrics: StepMetrics, own: Option[Timestamp] => Option[Instant]): Either[String, Timed] =
    Extra.read[Extra.Timed](metrics.extensions).map(ext =>
      val usage = RunUsage(
        metrics.inputTokens.fold(0L)(_.value),
        metrics.outputTokens.fold(0L)(_.value),
        metrics.cacheReadTokens.fold(0L)(_.value),
        metrics.cacheWriteTokens.fold(0L)(_.value),
        metrics.costUsd.fold(0.0)(_.value),
      )
      TranscriptEvent.LlmCall(usage) -> own(ext.timestamp)
    )

  private def resultEvent(action: Action, own: Option[Timestamp] => Option[Instant]): Either[String, Timed] =
    text(action.output).map(output =>
      TranscriptEvent.ToolResult(action.name.value, output, action.errored.contains(true)) -> own(action.endTime)
    )

  private def text(parts: List[ContentPart]): Either[String, String] = parts match
    case List(OutputPart.Text(text, _, _)) => Right(text)
    case _                                 => Left("expected one text part")

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))

  private def traverseOption[A, B](a: Option[A])(f: A => Either[String, B]): Either[String, Option[B]] =
    a.fold(Right(None))(f(_).map(Some(_)))

  private def allDefined[A, B](as: List[A])(f: A => Option[B]): Option[List[B]] =
    as.foldRight[Option[List[B]]](Some(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
