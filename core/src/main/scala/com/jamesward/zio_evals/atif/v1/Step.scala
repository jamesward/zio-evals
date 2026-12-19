package com.jamesward.zio_evals.atif.v1

import zio.NonEmptyChunk
import zio.json.ast.Json
import zio.schema.{ derived, DeriveSchema, Schema }
import zio.schema.annotation.{ caseName, discriminatorName, fieldName, rejectExtraFields }
import com.jamesward.zio_evals.atif.AtifJson
import com.jamesward.zio_evals.atif.AtifJson.given

// One turn of the trajectory, by who originated it (the wire's `source`). Only
// agent steps carry the LLM fields (model, reasoning, tool calls, metrics), so a
// system or user step can't hold them.
@discriminatorName("source")
enum Step derives CanEqual:
  def stepId: Int
  def timestamp: Option[Timestamp]
  def message: Content
  def observation: Option[Observation]
  def llmCallCount: Option[Int]
  def isCopiedContext: Option[Boolean]
  def extra: Option[Json.Obj]

  @caseName("system") @rejectExtraFields case System(
      @fieldName("step_id") stepId: Int,
      message: Content,
      timestamp: Option[Timestamp] = None,
      observation: Option[Observation] = None,
      @fieldName("llm_call_count") llmCallCount: Option[Int] = None,
      @fieldName("is_copied_context") isCopiedContext: Option[Boolean] = None,
      extra: Option[Json.Obj] = None,
  )

  @caseName("user") @rejectExtraFields case User(
      @fieldName("step_id") stepId: Int,
      message: Content,
      timestamp: Option[Timestamp] = None,
      observation: Option[Observation] = None,
      @fieldName("llm_call_count") llmCallCount: Option[Int] = None,
      @fieldName("is_copied_context") isCopiedContext: Option[Boolean] = None,
      extra: Option[Json.Obj] = None,
  )

  // `llmCallCount = Some(0)` marks a deterministic (non-LLM) dispatch, which
  // must have no `metrics` or `reasoningContent`.
  @caseName("agent") @rejectExtraFields case Agent(
      @fieldName("step_id") stepId: Int,
      message: Content,
      timestamp: Option[Timestamp] = None,
      @fieldName("model_name") modelName: Option[String] = None,
      @fieldName("reasoning_effort") reasoningEffort: Option[ReasoningEffort] = None,
      @fieldName("reasoning_content") reasoningContent: Option[String] = None,
      @fieldName("tool_calls") toolCalls: List[ToolCall] = Nil,
      observation: Option[Observation] = None,
      metrics: Option[Metrics] = None,
      @fieldName("llm_call_count") llmCallCount: Option[Int] = None,
      @fieldName("is_copied_context") isCopiedContext: Option[Boolean] = None,
      extra: Option[Json.Obj] = None,
  )

object Step:
  given Schema[Step] = DeriveSchema.gen[Step]

// A qualitative ("low", "medium") or numeric measure of the effort spent on a step.
enum ReasoningEffort derives CanEqual:
  case Level(level: String)
  case Score(score: Double)

object ReasoningEffort:
  given Schema[ReasoningEffort] = AtifJson.untagged(
    Level(_),
    {
      case Json.Num(n) => Right(Score(n.doubleValue))
      case _           => Left("expected a string or a number")
    },
    {
      case Level(level) => Right(Json.Str(level))
      case Score(score) => Right(Json.Num(score))
    },
  )

@rejectExtraFields
final case class ToolCall(
    @fieldName("tool_call_id") id: ToolCallId,
    @fieldName("function_name") functionName: String,
    // Required on the wire (`{}` when there are none), so no default here.
    arguments: Json.Obj,
    extra: Option[Json.Obj] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class Metrics(
    @fieldName("prompt_tokens") promptTokens: Option[Long] = None,
    @fieldName("completion_tokens") completionTokens: Option[Long] = None,
    @fieldName("cached_tokens") cachedTokens: Option[Long] = None,
    @fieldName("cost_usd") costUsd: Option[Double] = None,
    @fieldName("prompt_token_ids") promptTokenIds: List[Int] = Nil,
    @fieldName("completion_token_ids") completionTokenIds: List[Int] = Nil,
    logprobs: List[Double] = Nil,
    extra: Option[Json.Obj] = None,
) derives Schema, CanEqual

// Non-empty: `results` is required, and an empty list carries nothing (an empty
// list would also be left out on write, as optional empty arrays are).
@rejectExtraFields
final case class Observation(results: NonEmptyChunk[ObservationResult]) derives Schema, CanEqual

object Observation:
  def apply(result: ObservationResult, more: ObservationResult*): Observation =
    Observation(NonEmptyChunk(result, more*))

@rejectExtraFields
final case class ObservationResult(
    @fieldName("source_call_id") sourceCallId: Option[ToolCallId] = None,
    content: Option[Content] = None,
    @fieldName("subagent_trajectory_ref") subagentTrajectoryRefs: List[SubagentTrajectoryRef] = Nil,
    extra: Option[Json.Obj] = None,
) derives Schema, CanEqual

// A reference to a delegated subagent's trajectory, resolvable by the
// `trajectory_id` of a trajectory embedded in the parent's
// `subagentTrajectories`, by an external `trajectory_path`, or both. The
// `session_id` is informational only and never resolves a reference.
final case class SubagentTrajectoryRef(
    target: SubagentTarget,
    sessionId: Option[SessionId] = None,
    extra: Option[Json.Obj] = None,
) derives CanEqual

enum SubagentTarget derives CanEqual:
  case Embedded(id: TrajectoryId)
  case External(path: String)
  case EmbeddedAndExternal(id: TrajectoryId, path: String)

object SubagentTrajectoryRef:
  def embedded(id: TrajectoryId): SubagentTrajectoryRef = SubagentTrajectoryRef(SubagentTarget.Embedded(id))
  def external(path: String): SubagentTrajectoryRef     = SubagentTrajectoryRef(SubagentTarget.External(path))

  @rejectExtraFields
  private final case class Wire(
      @fieldName("trajectory_id") trajectoryId: Option[TrajectoryId] = None,
      @fieldName("trajectory_path") trajectoryPath: Option[String] = None,
      @fieldName("session_id") sessionId: Option[SessionId] = None,
      extra: Option[Json.Obj] = None,
  ) derives Schema

  given Schema[SubagentTrajectoryRef] = Schema[Wire].transformOrFail(
    wire =>
      val target = (wire.trajectoryId, wire.trajectoryPath) match
        case (Some(id), Some(path)) => Right(SubagentTarget.EmbeddedAndExternal(id, path))
        case (Some(id), None)       => Right(SubagentTarget.Embedded(id))
        case (None, Some(path))     => Right(SubagentTarget.External(path))
        case (None, None)           =>
          Left("a subagent trajectory ref must set trajectory_id or trajectory_path (session_id alone does not resolve)")
      target.map(SubagentTrajectoryRef(_, wire.sessionId, wire.extra)),
    ref =>
      val (id, path) = ref.target match
        case SubagentTarget.Embedded(id)                  => (Some(id), None)
        case SubagentTarget.External(path)                => (None, Some(path))
        case SubagentTarget.EmbeddedAndExternal(id, path) => (Some(id), Some(path))
      Right(Wire(id, path, ref.sessionId, ref.extra)),
  )
