package com.jamesward.zio_evals

import zio.test.*

object EvalCodecsSpec extends ZIOSpecDefault:

  def spec = suite("EvalCodecs")(
    test("EvalTranscript round-trips through schema JSON") {
      val t = EvalTranscript.of(List(
        TranscriptSample(
          arm = "toolbook", modelId = "m", prompt = "say hi",
          events = List(TranscriptEvent.AgentMessage("hi"), TranscriptEvent.ToolCall("t", "{}"), TranscriptEvent.Note("done")),
          answer = "ans", verdict = EvalVerdict.Pass, rationale = "ok",
          usage = RunUsage(inputTokens = 10, outputTokens = 2, cacheCreationTokens = 4, costUsd = 0.5),
        ),
      ))
      val json = EvalCodecs.encode(t)
      val back = EvalCodecs.decode[EvalTranscript](json)
      assertTrue(back == Right(t), json.contains("toolbook"),
        json.contains("\"trajectory\":[{\"type\":\"meta\",\"meta\":{\"schema_version\":\"ATIF-v2.0\",\"document_type\":\"trajectories\"}}"),
        json.contains("\"final_metrics\":{\"total_input_tokens\":10,\"total_output_tokens\":2,\"total_cache_write_tokens\":4,\"total_cost_usd\":0.5,\"total_steps\":3}"))
    },
    test("an EvalTranscript of version 2 (an ATIF v1 trajectory a sample) is read by upgrading it") {
      val v2 =
        """{"version":2,"samples":[{"arm":"a","modelId":"m","answer":"x","verdict":"Pass","rationale":"ok",
          |"trajectory":{"schema_version":"ATIF-v1.8","agent":{"name":"zio-evals","version":"0.6.0","model_name":"m"},
          |"steps":[{"step_id":1,"source":"user","message":"say hi"},{"step_id":2,"source":"agent","message":"hi",
          |"tool_calls":[{"tool_call_id":"call_2_1","function_name":"t","arguments":{}}],
          |"observation":{"results":[{"source_call_id":"call_2_1","content":"r"}]}}],
          |"final_metrics":{"total_prompt_tokens":10,"total_steps":2}}}]}""".stripMargin
      val read = EvalCodecs.decode[EvalTranscript](v2).map(_.samples.map(s => (s.prompt, s.events, s.usage)))
      assertTrue(read == Right(List(("say hi",
        List(TranscriptEvent.AgentMessage("hi"), TranscriptEvent.ToolCall("t", "{}"), TranscriptEvent.ToolResult("t", "r", isError = false)),
        RunUsage(inputTokens = 10)))))
    },
    test("WorkspaceAttempt keeps its prompt and events in an ATIF trajectory") {
      val attempt = WorkspaceAttempt(
        attempt = 1, prompt = "build it", answer = "built", error = None, wallMs = 10, usage = WorkspaceTotals.zero,
        verification = Verification.error("compile", "failed"), verifyMs = 5,
        events = List(TranscriptEvent.ToolCall("bash", """{"cmd":"sbt"}"""), TranscriptEvent.ToolResult("bash", "ok", isError = false)),
      )
      val json = EvalCodecs.encode(attempt)
      assertTrue(EvalCodecs.decode[WorkspaceAttempt](json) == Right(attempt), json.contains("\"trajectory\":[{"),
        json.contains("\"final_metrics\":{\"total_steps\":2}"))
    },
    test("EvalArm with a classpath skill round-trips through schema JSON") {
      val arm = EvalArm.withSkills(
        "zen",
        "B",
        AgentSkills.explicit(AgentSkill("zen-of-james", SkillSource.Classpath("META-INF/skills/zen-of-james/SKILL.md"))),
      )
      val back = EvalCodecs.decode[EvalArm](EvalCodecs.encode(arm))
      assertTrue(back == Right(arm))
    },
    test("EvalArm prompt and task overrides round-trip through schema JSON") {
      val arm = EvalArm.modelOnly(
        "variant",
        "Variant",
        systemPrompt = Some("read https://example.test/doc"),
        taskOverride = Some("summarize the document"),
      )
      val back = EvalCodecs.decode[EvalArm](EvalCodecs.encode(arm))
      assertTrue(back == Right(arm), arm.effectiveTask("default") == "summarize the document")
    },
    test("decode of corrupt json is a Left") {
      assertTrue(EvalCodecs.decode[EvalTranscript]("not json").isLeft)
    },
  )
