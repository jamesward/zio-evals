package com.jamesward.zio_evals

import zio.json.ast.Json
import zio.test.*
import com.jamesward.zio_evals.atif.{ Extensions, Namespace }

object ToolSpanSpec extends ZIOSpecDefault:
  import TrajectoryFixtures.*

  private val unfinished = TranscriptEvent.ToolCall("bash", """{"command":"sleep 9"}""")

  def spec = suite("ToolSpan")(
    test("each tool call's span runs from the call's time to its result's, in the order they started") {
      val spans = sample.trajectory.flatMap(ToolSpan.of)
      assertTrue(
        spans.map(_.map(s => (s.name, s.start.toEpochMilli - startedAt.toEpochMilli, s.durationMs))) ==
          Right(List(("search", 900L, 600L), ("fetch", 1600L, 100L))),
        spans.map(_.head.arguments.get("q").flatMap(_.asString)) == Right(Some("zio")),
      )
    },
    test("a call with no result, or no times, has no span") {
      val (events, timeline) = Timeline.of(startedAt, List(unfinished -> 100L))
      def spans(timed: Option[Timeline]) =
        TranscriptTrajectory.trajectory(TranscriptTrajectory.EmbeddedId, TranscriptTrajectory.agent(None), "p", events,
          RunUsage.zero, timed).flatMap(ToolSpan.of)
      assertTrue(spans(Some(timeline)) == Right(Nil), sample.copy(timeline = None).trajectory.flatMap(ToolSpan.of) == Right(Nil))
    },
    test("a zio-evals extension it can't read is an error, not a missing span") {
      val bad: Option[Extensions] =
        Namespace.from("com.jamesward.zio-evals").toOption.map(ns => Map(ns -> Json.Obj("uncalled" -> Json.Num(5))))
      val broken = sample.trajectory.map(t =>
        t.copy(steps = t.steps.map(step => step.copy(actions = step.actions.map(_.copy(extensions = bad)))))
      )
      assertTrue(broken.flatMap(ToolSpan.of).isLeft)
    },
  )
