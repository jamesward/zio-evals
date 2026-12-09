package com.jamesward.zio_evals
package cli

import zio.test.*

object ClaudeStreamJsonSpec extends ZIOSpecDefault:

  private val sample =
    """{"type":"system","subtype":"init","session_id":"abc","model":"claude-sonnet-4-6"}
      |{"type":"assistant","message":{"content":[{"type":"thinking","thinking":"let me check"},{"type":"tool_use","name":"mcp__toolbook__search","input":{"q":"x"}}]}}
      |{"type":"user","message":{"content":[{"type":"tool_result","content":"result text","is_error":false}]}}
      |{"type":"assistant","message":{"content":[{"type":"text","text":"the answer"}]}}
      |{"type":"result","subtype":"success","result":"the answer","num_turns":3,"duration_ms":1200,"is_error":false,"usage":{"input_tokens":5,"cache_read_input_tokens":100,"cache_creation_input_tokens":20,"output_tokens":42},"total_cost_usd":0.01,"session_id":"abc"}""".stripMargin

  def spec = suite("ClaudeStreamJson")(
    test("parses transcript events in order, and the model from the init line") {
      val parsed = ClaudeStreamJson.parse(sample)
      assertTrue(
        parsed.events.length == 4,
        parsed.events.head == TranscriptEvent.Thinking("let me check"),
        parsed.events(1) == TranscriptEvent.ToolCall("mcp__toolbook__search", """{"q":"x"}"""),
        parsed.events(3) == TranscriptEvent.AgentMessage("the answer"),
        parsed.model.contains("claude-sonnet-4-6"),
      )
    },
    test("parses the final result with summed input tokens") {
      val fr = ClaudeStreamJson.parse(sample).finalResult.get
      assertTrue(
        fr.result == "the answer",
        fr.numTurns == 3,
        fr.durationMs == 1200L,
        fr.inputTokens == 125L, // 5 + 100 + 20
        fr.outputTokens == 42L,
        !fr.isError,
        fr.cacheReadTokens == 100L,
        fr.cacheCreationTokens == 20L,
        fr.totalCostUsd == 0.01,
        fr.sessionId.contains("abc"),
      )
    },
    test("each API message ends with its LLM call's usage, results are named for their calls, and read as they arrive, events have their lines' times") {
      val usage = """"usage":{"input_tokens":3,"cache_read_input_tokens":100,"cache_creation_input_tokens":20,"output_tokens":9}"""
      val lines = List(
        s"""{"type":"assistant","message":{"id":"m1","content":[{"type":"thinking","thinking":"hm"}],$usage}}""" -> Some(800L),
        s"""{"type":"assistant","message":{"id":"m1","content":[{"type":"tool_use","id":"t1","name":"grep","input":{}}],$usage}}""" -> Some(900L),
        """{"type":"user","message":{"content":[{"type":"tool_result","tool_use_id":"t1","content":"none","is_error":false}]}}""" -> Some(1200L),
        """{"type":"assistant","message":{"id":"m2","content":[{"type":"text","text":"done"}]}}""" -> Some(1900L),
      )
      val parsed = ClaudeStreamJson.parseLines(lines)
      assertTrue(
        parsed.events == List(
          TranscriptEvent.Thinking("hm"),
          TranscriptEvent.ToolCall("grep", "{}"),
          TranscriptEvent.LlmCall(RunUsage(inputTokens = 123, outputTokens = 9, cacheReadTokens = 100, cacheCreationTokens = 20)),
          TranscriptEvent.ToolResult("grep", "none", isError = false),
          TranscriptEvent.AgentMessage("done"),
        ),
        parsed.offsetsMs.contains(Vector(800L, 900L, 900L, 1200L, 1900L)),
        ClaudeStreamJson.parse(lines.map(_._1).mkString("\n")).offsetsMs.isEmpty,
      )
    },
    test("each LLM call's usage is its result-line iteration's, and a line's own timestamp is its time") {
      val startedAt = java.time.Instant.parse("2026-12-08T05:25:02.500Z")
      val stdout =
        """{"type":"assistant","message":{"id":"m1","content":[{"type":"text","text":"ZIO is…"}],"usage":{"input_tokens":2,"cache_creation_input_tokens":4985,"output_tokens":6}},"timestamp":"2026-12-08T05:25:04.278Z"}
          |{"type":"result","subtype":"success","result":"ZIO is…","usage":{"input_tokens":2,"output_tokens":87,"iterations":[{"input_tokens":2,"cache_creation_input_tokens":4985,"cache_read_input_tokens":0,"output_tokens":87}]}}""".stripMargin
      val parsed = ClaudeStreamJson.parse(stdout, Some(startedAt))
      assertTrue(
        parsed.events == List(
          TranscriptEvent.AgentMessage("ZIO is…"),
          TranscriptEvent.LlmCall(RunUsage(inputTokens = 4987, outputTokens = 87, cacheCreationTokens = 4985)),
        ),
        parsed.offsetsMs.contains(Vector(1778L, 1778L)),
      )
    },
    test("a run's usage is its result line's, or its LLM calls' so far, and its timeline needs its start") {
      val startedAt = java.time.Instant.parse("2026-12-08T05:25:00Z")
      def message(id: String) =
        s"""{"type":"assistant","message":{"id":"$id","content":[{"type":"text","text":"$id"}],"usage":{"input_tokens":3,"cache_read_input_tokens":10,"output_tokens":9}}}"""
      val running = ClaudeStreamJson.parseLines(List(message("m1") -> Some(100L), message("m2") -> Some(200L)), Some(startedAt))
      assertTrue(
        ClaudeStreamJson.parse(sample).usage == RunUsage(125, 42, 100, 20, 0.01),
        running.usage == RunUsage(inputTokens = 26, outputTokens = 18, cacheReadTokens = 20),
        running.timeline.contains(Timeline(startedAt, Vector(100L, 100L, 200L, 200L))),
        ClaudeStreamJson.parseLines(List(message("m1") -> Some(100L))).timeline.isEmpty,
      )
    },
    test("flags an error result subtype") {
      val err = """{"type":"result","subtype":"error_max_turns","result":"nope","is_error":true}"""
      val fr = ClaudeStreamJson.parse(err).finalResult.get
      assertTrue(fr.isError, fr.errorDetail.isDefined)
    },
    test("no result line yields no finalResult") {
      assertTrue(ClaudeStreamJson.parse("""{"type":"system","subtype":"init"}""").finalResult.isEmpty)
    },
  )
