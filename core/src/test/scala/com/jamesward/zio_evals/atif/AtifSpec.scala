package com.jamesward.zio_evals.atif

import zio.NonEmptyChunk
import zio.json.ast.Json
import zio.test.*

object AtifSpec extends ZIOSpecDefault:

  // The RFC's multi-step example (section IV), at v1.8, with a multimodal user
  // step and a subagent added.
  private val golden =
    """{
      |  "schema_version": "ATIF-v1.8",
      |  "session_id": "025B810F-B3A2-4C67-93C0-FE7A142A947A",
      |  "agent": {
      |    "name": "harbor-agent",
      |    "version": "1.0.0",
      |    "model_name": "gemini-2.5-flash",
      |    "tool_definitions": [
      |      {
      |        "type": "function",
      |        "function": {
      |          "name": "financial_search",
      |          "description": "Search for financial data for a given stock ticker",
      |          "parameters": {"type": "object", "properties": {"ticker": {"type": "string"}}, "required": ["ticker"]}
      |        }
      |      }
      |    ]
      |  },
      |  "notes": "Initial test trajectory",
      |  "final_metrics": {"total_prompt_tokens": 1120, "total_completion_tokens": 124, "total_cached_tokens": 200, "total_cost_usd": 0.00078, "total_steps": 3},
      |  "subagent_trajectories": [
      |    {
      |      "schema_version": "ATIF-v1.8",
      |      "trajectory_id": "quote-lookup",
      |      "agent": {"name": "quote-agent", "version": "0.1"},
      |      "steps": [{"step_id": 1, "source": "user", "message": "GOOGL"}]
      |    }
      |  ],
      |  "steps": [
      |    {
      |      "step_id": 1,
      |      "timestamp": "2025-10-11T10:30:00Z",
      |      "source": "user",
      |      "message": [
      |        {"type": "text", "text": "What is the current trading price of Alphabet (GOOGL)?"},
      |        {"type": "audio", "source": {"media_type": "audio/mp3", "path": "audio/q.mp3", "duration_sec": 3.2}}
      |      ]
      |    },
      |    {
      |      "step_id": 2,
      |      "timestamp": "2025-10-11T10:30:02.158090",
      |      "source": "agent",
      |      "model_name": "gemini-2.5-flash",
      |      "reasoning_effort": "medium",
      |      "message": "I will search for the current trading price and volume for GOOGL.",
      |      "reasoning_content": "The request requires two data points.",
      |      "tool_calls": [
      |        {"tool_call_id": "call_price_1", "function_name": "financial_search", "arguments": {"ticker": "GOOGL", "metric": "price"}},
      |        {"tool_call_id": "call_volume_2", "function_name": "financial_search", "arguments": {"ticker": "GOOGL", "metric": "volume"}, "extra": {"retries": 1}}
      |      ],
      |      "observation": {
      |        "results": [
      |          {"source_call_id": "call_price_1", "content": "GOOGL is currently trading at $185.35"},
      |          {"source_call_id": "call_volume_2", "content": "GOOGL volume: 1.5M shares traded."},
      |          {"content": "delegated", "subagent_trajectory_ref": [{"trajectory_id": "quote-lookup", "session_id": "s-1"}]}
      |        ]
      |      },
      |      "metrics": {"prompt_tokens": 520, "completion_tokens": 80, "cached_tokens": 200, "cost_usd": 0.00045, "logprobs": [-0.1, -0.05]},
      |      "llm_call_count": 1
      |    },
      |    {
      |      "step_id": 3,
      |      "source": "agent",
      |      "reasoning_effort": 0.4,
      |      "message": "As of 10:30 AM, GOOGL is trading at $185.35.",
      |      "extra": {"citations": ["call_price_1"]}
      |    }
      |  ]
      |}""".stripMargin

  private val agent = Agent("test-agent", "1.0")

  private def trajectory(step: Step, more: Step*): Trajectory = Trajectory(agent, NonEmptyChunk(step, more*), AtifVersion.Current)

  def spec = suite("ATIF")(
    test("reads the RFC example into the typed model") {
      val decoded = Atif.decode(golden)
      val steps   = decoded.map(_.steps.toList).getOrElse(Nil)
      assertTrue(
        decoded.map(_.schemaVersion) == Right(AtifVersion.V1_8),
        decoded.map(_.agent.toolDefinitions.map(_.function.name)) == Right(List("financial_search")),
        decoded.map(_.hasMultimodalContent) == Right(true),
        decoded.map(_.subagentTrajectories.flatMap(_.trajectoryId)) == Right(List(TrajectoryId("quote-lookup"))),
        steps.collect { case Step.User(_, Content.Parts(parts), _, _, _, _, _) => parts }.flatten.lift(1) ==
          Some(ContentPart.Audio(AudioSource(AudioMediaType.Mpeg, "audio/q.mp3", Some(3.2)))),
        steps.collect { case a: Step.Agent => a.reasoningEffort } ==
          List(Some(ReasoningEffort.Level("medium")), Some(ReasoningEffort.Score(0.4))),
        steps.collect { case a: Step.Agent => a.toolCalls.map(_.id) }.flatten ==
          List(ToolCallId("call_price_1"), ToolCallId("call_volume_2")),
        steps.flatMap(_.observation.toList.flatMap(_.results.toList.flatMap(_.subagentTrajectoryRefs))) ==
          List(SubagentTrajectoryRef(SubagentTarget.Embedded(TrajectoryId("quote-lookup")), Some(SessionId("s-1")))),
      )
    },
    test("writes what it reads, without nulls, the audio type canonical") {
      val decoded = Atif.decode(golden)
      val written = decoded.map(t => Atif.encode(t))
      assertTrue(
        written.flatMap(Atif.decode) == decoded,
        written.exists(json => !json.contains("null") && json.contains("\"audio/mpeg\"") && !json.contains("\"tool_calls\":[]")),
      )
    },
    test("collects every rule a trajectory breaks") {
      val t = trajectory(
        Step.User(stepId = 1, message = Content("hi")),
        Step.Agent(
          stepId = 3,
          message = Content(""),
          reasoningContent = Some("thinking"),
          metrics = Some(Metrics(promptTokens = Some(1))),
          llmCallCount = Some(0),
          toolCalls = List(ToolCall(ToolCallId("a"), "f", Json.Obj())),
          observation = Some(Observation(ObservationResult(sourceCallId = Some(ToolCallId("b"))))),
        ),
      ).copy(subagentTrajectories = List(
        trajectory(Step.User(1, Content("x"))),
        trajectory(Step.User(1, Content("y"))).copy(trajectoryId = Some(TrajectoryId("s"))),
        trajectory(Step.User(2, Content("z"))).copy(trajectoryId = Some(TrajectoryId("s"))),
      ))
      assertTrue(
        t.violations.map(_.path) == List(
          "steps[1].step_id",
          "steps[1].metrics",
          "steps[1].reasoning_content",
          "steps[1].observation.results[0].source_call_id",
          "subagent_trajectories[0].trajectory_id",
          "subagent_trajectories",
          "subagent_trajectories[2].steps[0].step_id",
        ),
        Atif.decode(Atif.encode(t)).left.exists(_.contains("steps[1].step_id: expected 2 (sequential from 1), got 3")),
      )
    },
    test("rejects what the types rule out") {
      def rejects(json: String) = Atif.decode(json).isLeft
      def doc(version: String = "ATIF-v1.8", step: String) =
        s"""{"schema_version": "$version", "agent": {"name": "a", "version": "1"}, "steps": [$step]}"""
      assertTrue(
        !rejects(doc(step = """{"step_id": 1, "source": "user", "message": "hi"}""")),
        rejects(doc(version = "ATIF-v1.6", step = """{"step_id": 1, "source": "user", "message": "hi"}""")),
        rejects("""{"schema_version": "ATIF-v1.8", "agent": {"name": "a", "version": "1"}, "steps": []}"""),
        rejects(doc(step = """{"step_id": 1, "source": "user", "message": "hi", "reasoning_content": "no"}""")),
        rejects(doc(step = """{"step_id": 1, "source": "robot", "message": "hi"}""")),
        rejects(doc(step = """{"step_id": 1, "source": "user", "message": [{"type": "image", "source": {"media_type": "audio/wav", "path": "a.wav"}}]}""")),
        rejects(doc(step = """{"step_id": 1, "source": "user", "message": [{"type": "text", "text": "a", "source": {"media_type": "image/png", "path": "a.png"}}]}""")),
        rejects(doc(step = """{"step_id": 1, "source": "user", "message": "hi", "timestamp": "yesterday"}""")),
        rejects(doc(step = """{"step_id": 1, "source": "system", "message": "x", "observation": {"results": [{"subagent_trajectory_ref": [{"session_id": "s"}]}]}}""")),
        rejects(doc(step = """{"step_id": 1, "source": "agent", "message": "x", "tool_calls": [{"tool_call_id": "a", "function_name": "f", "arguments": []}]}""")),
      )
    },
    test("reads only JSON numbers where ATIF has numbers") {
      def at(step: String, finalMetrics: String = "") =
        Atif.decode(
          s"""{"schema_version": "ATIF-v1.8", "agent": {"name": "a", "version": "1"}, "steps": [$step]$finalMetrics}"""
        )
      def agentStep(fields: String) = s"""{"step_id": 1, "source": "agent", "message": "x", $fields}"""
      val quoted = List(
        """{"step_id": "1", "source": "user", "message": "hi"}""",
        agentStep(""""llm_call_count": "1""""),
        agentStep(""""metrics": {"prompt_tokens": "100"}"""),
        agentStep(""""metrics": {"prompt_tokens": " 10"}"""),
        agentStep(""""metrics": {"cost_usd": "0.001"}"""),
        agentStep(""""metrics": {"logprobs": ["-0.1"]}"""),
        agentStep(""""metrics": {"completion_token_ids": ["7"]}"""),
        """{"step_id": 1, "source": "user", "message": [{"type": "audio", "source": {"media_type": "audio/wav", "path": "a.wav", "duration_sec": "3.2"}}]}""",
      )
      val user = """{"step_id": 1, "source": "user", "message": "hi"}"""
      assertTrue(
        quoted.forall(step => at(step).isLeft),
        at(user, """, "final_metrics": {"total_prompt_tokens": "220"}""").isLeft,
        at(user, """, "final_metrics": {"total_cost_usd": "0.001"}""").isLeft,
        at(user, """, "final_metrics": {"total_steps": true}""").isLeft,
        at("""{"step_id": "1", "source": "user", "message": "hi"}""").left.exists(_.contains("expected an integer, got the string \"1\"")),
        at("""{"step_id": 1.5, "source": "user", "message": "hi"}""").left.exists(_.contains("expected an integer, got 1.5")),
        at("""{"step_id": 1.0, "source": "user", "message": "hi"}""").map(_.steps.head.stepId) == Right(1),
        at(agentStep(""""metrics": {"prompt_tokens": 1e2, "cost_usd": 0.5, "logprobs": [-1, -0.25]}"""))
          .map(_.steps.head match
            case a: Step.Agent => a.metrics.map(m => (m.promptTokens, m.costUsd, m.logprobs))
            case _             => None) == Right(Some((Some(100L), Some(0.5), List(-1.0, -0.25)))),
      )
    },
    test("requires the fields ATIF requires") {
      val user = """[{"step_id": 1, "source": "user", "message": "hi"}]"""
      assertTrue(
        Atif.decode(s"""{"agent": {"name": "a", "version": "1"}, "steps": $user}""").left.exists(_.contains("schema_version")),
        Atif.decode(
          s"""{"schema_version": "ATIF-v1.8", "agent": {"name": "a", "version": "1"}, "steps": $user,
             |"subagent_trajectories": [{"trajectory_id": "s", "agent": {"name": "b", "version": "1"}, "steps": $user}]}""".stripMargin
        ).isLeft,
        Atif.decode(
          """{"schema_version": "ATIF-v1.8", "agent": {"name": "a", "version": "1"}, "steps": [{"step_id": 1, "source": "agent", "message": "x",
            |"tool_calls": [{"tool_call_id": "c", "function_name": "f"}]}]}""".stripMargin
        ).left.exists(_.contains("arguments")),
      )
    },
    test("a subagent ref reads every resolvable form") {
      def ref(fields: String) =
        Atif.decode(
          s"""{"schema_version": "ATIF-v1.8", "agent": {"name": "a", "version": "1"}, "steps": [{"step_id": 1, "source": "system", "message": "x",
             |"observation": {"results": [{"subagent_trajectory_ref": [{$fields}]}]}}]}""".stripMargin
        ).map(_.steps.head.observation.toList.flatMap(_.results.head.subagentTrajectoryRefs).map(_.target))
      assertTrue(
        ref(""""trajectory_path": "sub.json"""") == Right(List(SubagentTarget.External("sub.json"))),
        ref(""""trajectory_id": "t", "trajectory_path": "sub.json"""") ==
          Right(List(SubagentTarget.EmbeddedAndExternal(TrajectoryId("t"), "sub.json"))),
      )
    },
  )
