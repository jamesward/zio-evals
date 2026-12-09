package com.jamesward.zio_evals

import java.time.Instant

/** A run's results for the trajectory specs (core's and the inspector's). */
object TrajectoryFixtures:

  val startedAt = Instant.parse("2026-12-07T10:00:00Z")

  // A timed sample: a thinking turn that calls a tool (with its LLM call's usage), then the answer.
  val sample =
    val (events, timeline) = Timeline.of(startedAt, List(
      TranscriptEvent.Note("session s1") -> 0L,
      TranscriptEvent.Thinking("look it up") -> 400L,
      TranscriptEvent.ToolCall("search", """{"q":"zio"}""") -> 900L,
      TranscriptEvent.LlmCall(RunUsage(inputTokens = 500, outputTokens = 40)) -> 900L,
      TranscriptEvent.ToolResult("search", "2.1.27", isError = false) -> 1500L,
      TranscriptEvent.ToolCall("fetch", """{"url":"u"}""") -> 1600L,
      TranscriptEvent.ToolResult("fetch", "denied", isError = true) -> 1700L,
      TranscriptEvent.AgentMessage("ZIO 2.1.27") -> 2400L,
    ))
    TranscriptSample("tools", "m/1", "latest zio?", events, "ZIO 2.1.27", EvalVerdict.Pass, "right", RunUsage(inputTokens = 900),
      Some(timeline))

  val arm = ArmResult(EvalArm.modelOnly("tools"), "m/1", EvalVerdict.Pass, 1.0, 1.0, checksPassed = true, "right",
    ArmMetrics.zero, List(sample))
