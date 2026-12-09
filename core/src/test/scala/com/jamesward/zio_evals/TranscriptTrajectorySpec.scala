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
      val steps = TranscriptTrajectory.steps("find x", events).map(_.toList)
      val toolStep = steps.toOption.flatMap(_.lift(1)).collect { case a: Step.Agent => a }
      assertTrue(
        steps.map(_.map(_.stepId)) == Right(List(1, 2, 3, 4)),
        steps.map(_.head) == Right(Step.User(1, Content("find x"))),
        toolStep.flatMap(_.reasoningContent).contains("let me check"),
        toolStep.map(_.toolCalls.map(c => (c.id.value, c.arguments))).contains(List(
          "call_2_1" -> Json.Obj("q" -> Json.Str("x")),
          "call_2_2" -> Json.Obj("url" -> Json.Str("u")),
        )),
        toolStep.map(_.observation.toList.flatMap(_.results.toList.flatMap(_.sourceCallId.map(_.value)))).contains(
          List("call_2_2", "call_2_1")
        ),
        steps.map(_.lift(2)) == Right(Some(Step.System(3, Content("timeout warning")))),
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
    test("times the steps and tool calls, and puts each LLM call's usage in its step's metrics") {
      val (events, timeline) = Timeline.of(startedAt, List(
        TranscriptEvent.Thinking("plan") -> 400L,
        TranscriptEvent.AgentMessage("searching") -> 900L,
        TranscriptEvent.ToolCall("search", """{"q":"x"}""") -> 1000L,
        TranscriptEvent.LlmCall(RunUsage(inputTokens = 500, outputTokens = 40, cacheReadTokens = 300)) -> 1000L,
        TranscriptEvent.ToolResult("search", "hit", isError = false) -> 1750L,
        TranscriptEvent.AgentMessage("found it") -> 2500L,
      ))
      val steps = TranscriptTrajectory.steps("the task", events, Some(timeline)).map(_.toList)
      val agent = steps.toOption.toList.flatten.collect { case a: Step.Agent => a }
      val json = steps.toOption.flatMap(_.lift(1)).map(EvalCodecs.encode(_)).getOrElse("")
      assertTrue(
        steps.map(_.map(_.timestamp.map(_.value))) == Right(List(
          Some("2026-12-07T10:00:00.123456Z"), Some("2026-12-07T10:00:00.523456Z"), Some("2026-12-07T10:00:02.623456Z"),
        )),
        agent.headOption.flatMap(_.metrics).map(m => (m.promptTokens, m.completionTokens, m.cachedTokens)) ==
          Some((Some(500L), Some(40L), Some(300L))),
        agent.headOption.flatMap(_.llmCallCount).contains(1),
        json.contains("\"duration_ms\":1750"), // the step: since the prompt, to its last event
        json.contains("\"duration_ms\":750"),  // the tool call: from its call to its result
        json.contains("\"message_timestamp\":\"2026-12-07T10:00:01.023456Z\""),
      )
    },
    test("a timeline that doesn't match the events is left out") {
      val events = List(TranscriptEvent.AgentMessage("a"), TranscriptEvent.AgentMessage("b"))
      assertTrue(roundTrip(events, Some(Timeline(startedAt, Vector(1L)))) == recorded(events))
    },
    test("usage is the trajectory's final_metrics, leaving out what was not reported") {
      val usage = RunUsage(inputTokens = 1200, outputTokens = 80, cacheReadTokens = 1000, cacheCreationTokens = 150, costUsd = 0.012)
      val unreported = RunUsage(outputTokens = 5)
      def metrics(u: RunUsage) = TranscriptTrajectory.finalMetrics(u, steps = 3)
      assertTrue(
        metrics(usage).map(_.copy(extra = None)) == Right(FinalMetrics(Some(1200), Some(80), Some(1000), Some(0.012), Some(3))),
        metrics(unreported) == Right(FinalMetrics(totalCompletionTokens = Some(5), totalSteps = Some(3))),
        metrics(usage).flatMap(m => TranscriptTrajectory.usage(Some(m))) == Right(usage),
        metrics(unreported).flatMap(m => TranscriptTrajectory.usage(Some(m))) == Right(unreported),
      )
    },
    test("a trajectory file of the run is valid ATIF") {
      check(timedEvents) { (events, timeline) =>
        val written = TranscriptTrajectory.trajectory(TranscriptTrajectory.agent(Some("m")), "the task", events, RunUsage.zero, Some(timeline))
        assertTrue(written.map(_.violations) == Right(Nil), written.flatMap(t => Atif.decode(Atif.encode(t))) == written)
      }
    },
  )
