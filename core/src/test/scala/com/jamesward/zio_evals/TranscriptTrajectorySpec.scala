package com.jamesward.zio_evals

import java.time.Instant
import zio.json.ast.Json
import zio.test.*
import com.jamesward.zio_evals.atif.*

object TranscriptTrajectorySpec extends ZIOSpecDefault:

  private def roundTrip(events: List[TranscriptEvent], timeline: Option[Timeline] = None) =
    TranscriptTrajectory.steps("the task", events, timeline).flatMap(TranscriptTrajectory.events)

  private def recorded(events: List[TranscriptEvent], timeline: Option[Timeline] = None) =
    Right(TranscriptTrajectory.Recorded("the task", events, timeline))

  private val startedAt = Instant.parse("2026-12-07T10:00:00.123456Z")

  private val event: Gen[Any, TranscriptEvent] =
    val name = Gen.elements("read", "grep")
    val text = Gen.elements("", "a", "{}", """{"q":1}""", """{ "q": 1 }""", "[1]")
    Gen.oneOf(
      text.map(TranscriptEvent.AgentMessage(_)),
      text.map(TranscriptEvent.Thinking(_)),
      (name <*> text).map(TranscriptEvent.ToolCall(_, _)),
      (name <*> text <*> Gen.boolean).map(TranscriptEvent.ToolResult(_, _, _)),
      text.map(TranscriptEvent.Note(_)),
      Gen.elements(RunUsage.zero, RunUsage(inputTokens = 120, outputTokens = 7, cacheReadTokens = 100, cacheCreationTokens = 3))
        .map(TranscriptEvent.LlmCall(_)),
    )

  // events, each later than the one before (or at the same time)
  private val timedEvents: Gen[Any, (List[TranscriptEvent], Timeline)] =
    Gen.listOfBounded(0, 12)(event <*> Gen.long(0, 5000)).map { timed =>
      val offsets = timed.map(_._2).scanLeft(0L)(_ + _).tail
      Timeline.of(startedAt, timed.map(_._1).zip(offsets))
    }

  private def tokens(n: Long) = Tokens.from(n).toOption

  def spec = suite("TranscriptTrajectory")(
    test("groups an LLM turn's events into one agent step per turn") {
      val events = List(
        TranscriptEvent.Thinking("let me check"),
        TranscriptEvent.ToolCall("search", """{"q":"x"}"""),
        TranscriptEvent.ToolCall("fetch", """{"url":"u"}"""),
        TranscriptEvent.ToolResult("fetch", "denied", isError = true),
        TranscriptEvent.ToolResult("search", "hit", isError = false),
        TranscriptEvent.Note("timeout warning"),
        TranscriptEvent.AgentMessage("the answer"),
      )
      val steps = TranscriptTrajectory.steps("find x", events)
      val toolStep = steps.toOption.flatMap(_.lift(1))
      assertTrue(
        steps.map(_.map(s => (s.stepId.value, s.source))) ==
          Right(List(1 -> StepSource.User, 2 -> StepSource.Agent, 3 -> StepSource.System, 4 -> StepSource.Agent)),
        steps.map(_.head.content) == Right(List(OutputPart.Text("find x"))),
        // the reasoning, then a marker for each call, in the order they were made
        toolStep.map(_.content.map {
          case OutputPart.Reasoning(r, _, _) => r.text.getOrElse("")
          case m: ActionMarker               => m.actionId.value
          case other                         => other.toString
        }).contains(List("let me check", "call_2_1", "call_2_2")),
        // the actions in the order their results came, each with its result and whether it failed
        toolStep.map(_.actions.map(a => (a.actionId.value, a.arguments, a.output, a.errored))).contains(List(
          ("call_2_2", Some(Json.Obj("url" -> Json.Str("u"))), List(OutputPart.Text("denied")), Some(true)),
          ("call_2_1", Some(Json.Obj("q" -> Json.Str("x"))), List(OutputPart.Text("hit")), None),
        )),
        steps.map(_.lift(2).map(_.content)) == Right(Some(List(OutputPart.Text("timeout warning")))),
        roundTrip(events) == recorded(events),
      )
    },
    test("reads back the events it wrote") {
      check(Gen.listOfBounded(0, 12)(event)) { events =>
        assertTrue(roundTrip(events) == recorded(events))
      }
    },
    test("reads back the events it wrote with their times") {
      check(timedEvents) { (events, timeline) =>
        assertTrue(roundTrip(events, Some(timeline)) == recorded(events, Some(timeline)))
      }
    },
    test("times the steps and actions, and puts each LLM call's usage in its step's metrics") {
      val (events, timeline) = Timeline.of(startedAt, List(
        TranscriptEvent.Thinking("plan") -> 400L,
        TranscriptEvent.AgentMessage("searching") -> 900L,
        TranscriptEvent.ToolCall("search", """{"q":"x"}""") -> 1000L,
        TranscriptEvent.LlmCall(RunUsage(inputTokens = 500, outputTokens = 40, cacheReadTokens = 300,
          cacheCreationTokens = 50)) -> 1000L,
        TranscriptEvent.ToolResult("search", "hit", isError = false) -> 1750L,
        TranscriptEvent.AgentMessage("found it") -> 2500L,
      ))
      val steps = TranscriptTrajectory.steps("the task", events, Some(timeline)).toOption.toList.flatten
      val agent = steps.lift(1)
      val json = agent.map(s => EvalCodecs.encode(s)).getOrElse("")
      assertTrue(
        steps.map(s => (s.startTime.map(_.value), s.endTime.map(_.value))) == List(
          (Some("2026-12-07T10:00:00.123456Z"), Some("2026-12-07T10:00:00.123456Z")),
          (Some("2026-12-07T10:00:00.523456Z"), Some("2026-12-07T10:00:01.873456Z")),
          (Some("2026-12-07T10:00:02.623456Z"), Some("2026-12-07T10:00:02.623456Z")),
        ),
        agent.flatMap(_.metrics).map(m => (m.inputTokens, m.outputTokens, m.cacheReadTokens, m.cacheWriteTokens)) ==
          Some((tokens(500), tokens(40), tokens(300), tokens(50))),
        agent.flatMap(_.actions.headOption).map(a => (a.startTime.map(_.value), a.endTime.map(_.value))) ==
          Some((Some("2026-12-07T10:00:01.123456Z"), Some("2026-12-07T10:00:01.873456Z"))),
        // the message's own time, as it isn't the step's first event
        json.contains("\"com.jamesward.zio-evals\":{\"timestamp\":\"2026-12-07T10:00:01.023456Z\"}"),
      )
    },
    test("a timeline that doesn't match the events is left out") {
      val events = List(TranscriptEvent.AgentMessage("a"), TranscriptEvent.AgentMessage("b"))
      assertTrue(roundTrip(events, Some(Timeline(startedAt, Vector(1L)))) == recorded(events))
    },
    test("a result no call of its step made is an action of its own, not invoked in the step's content") {
      val events = List(TranscriptEvent.ToolResult("read", "late", isError = false))
      val step = TranscriptTrajectory.steps("the task", events).toOption.flatMap(_.lift(1))
      assertTrue(
        step.map(_.content).contains(Nil),
        step.map(_.actions.map(a => (a.actionId.value, a.name.value))).contains(List("result_2_1" -> "read")),
        roundTrip(events) == recorded(events),
      )
    },
    test("usage is the trajectory's final_metrics, leaving out what was not reported") {
      val usage = RunUsage(inputTokens = 1200, outputTokens = 80, cacheReadTokens = 1000, cacheCreationTokens = 150,
        costUsd = 0.012)
      val unreported = RunUsage(outputTokens = 5)
      def metrics(u: RunUsage) = TranscriptTrajectory.finalMetrics(u, steps = 3)
      assertTrue(
        metrics(usage) == Right(FinalMetrics(tokens(1200), tokens(80), tokens(1000), tokens(150),
          totalCostUsd = Usd.from(0.012).toOption, totalSteps = Count.from(3).toOption)),
        metrics(unreported) == Right(FinalMetrics(totalOutputTokens = tokens(5), totalSteps = Count.from(3).toOption)),
        metrics(usage).map(m => TranscriptTrajectory.usage(Some(m))) == Right(usage),
        metrics(unreported).map(m => TranscriptTrajectory.usage(Some(m))) == Right(unreported),
      )
    },
    test("cache counts that don't fit in the input count are left out (ATIF's inclusive token accounting)") {
      val metrics = TranscriptTrajectory.finalMetrics(RunUsage(inputTokens = 10, cacheReadTokens = 100), steps = 1)
      assertTrue(metrics.map(m => (m.totalInputTokens, m.totalCacheReadTokens)) == Right((tokens(10), None)))
    },
    test("a trajectories document of the run is valid ATIF, and reads back the same") {
      check(timedEvents) { (events, timeline) =>
        val written = TranscriptTrajectory.trajectory(TranscriptTrajectory.EmbeddedId, TranscriptTrajectory.agent(Some("m")),
          "the task", events, RunUsage(inputTokens = 9), Some(timeline))
        val document = written.map(t => TrajectoriesDocument(List(t)))
        assertTrue(
          document.map(d => Atif.read(Atif.encode(d)).result.toOption.collect { case r: TrajectoriesDocument => r }) ==
            document.map(Some(_)),
          document.map(d => Atif.read(Atif.encode(d)).warnings) == Right(Nil),
        )
      }
    },
    test("a transcript's trajectory is its document's records as JSON") {
      val written = TranscriptTrajectory.trajectory(TranscriptTrajectory.EmbeddedId, TranscriptTrajectory.agent(None),
        "the task", List(TranscriptEvent.AgentMessage("hi")), RunUsage.zero)
      val json = written.flatMap(TranscriptTrajectory.toJson)
      assertTrue(
        json.map {
          case Json.Arr(records) => records.size
          case _                 => 0
        } == Right(4), // meta, trajectory and two steps
        json.flatMap(TranscriptTrajectory.fromJson) == written,
      )
    },
  )
