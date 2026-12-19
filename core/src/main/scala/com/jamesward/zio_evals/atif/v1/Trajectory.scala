package com.jamesward.zio_evals.atif.v1

import zio.NonEmptyChunk
import zio.json.ast.Json
import zio.schema.{ derived, DeriveSchema, Schema }
import zio.schema.annotation.{ caseName, fieldName, rejectExtraFields }
import com.jamesward.zio_evals.atif.AtifJson
import com.jamesward.zio_evals.atif.AtifJson.given

// An ATIF document: one agent's complete interaction history. Decoding checks
// the spec's cross-field rules (`AtifRules`), so a decoded trajectory is valid.
// Like the reference models, decoding rejects fields ATIF doesn't define (custom
// data goes in `extra`).
@rejectExtraFields
final case class Trajectory(
    agent: Agent,
    steps: NonEmptyChunk[Step],
    // Required on the wire, so no default here: a default would also be the
    // decoder's value for a document that leaves the field out.
    @fieldName("schema_version") schemaVersion: AtifVersion,
    @fieldName("session_id") sessionId: Option[SessionId] = None,
    @fieldName("trajectory_id") trajectoryId: Option[TrajectoryId] = None,
    notes: Option[String] = None,
    @fieldName("final_metrics") finalMetrics: Option[FinalMetrics] = None,
    @fieldName("continued_trajectory_ref") continuedTrajectoryRef: Option[String] = None,
    extra: Option[Json.Obj] = None,
    @fieldName("subagent_trajectories") subagentTrajectories: List[Trajectory] = Nil,
) derives CanEqual:
  def violations: List[AtifViolation] = AtifRules.violations(this)

  def hasMultimodalContent: Boolean =
    def media(content: Option[Content]): Boolean = content.exists:
      case Content.Text(_)     => false
      case Content.Parts(parts) => parts.exists:
          case ContentPart.Text(_)                        => false
          case ContentPart.Image(_) | ContentPart.Audio(_) => true
    steps.exists(step => media(Some(step.message)) || step.observation.exists(_.results.exists(r => media(r.content))))

object Trajectory:
  // Only the root checks the rules (they cover the subagents too), so a decode
  // reports every violation rather than the first subagent's.
  private lazy val unchecked: Schema[Trajectory] =
    given Schema[Trajectory] = Schema.defer(unchecked)
    DeriveSchema.gen[Trajectory]

  given Schema[Trajectory] = Schema.defer(unchecked).transformOrFail(
    trajectory =>
      AtifRules.violations(trajectory) match
        case Nil        => Right(trajectory)
        case violations => Left(violations.map(_.render).mkString("; ")),
    Right(_),
  )

@rejectExtraFields
final case class Agent(
    name: String,
    version: String,
    @fieldName("model_name") modelName: Option[String] = None,
    @fieldName("tool_definitions") toolDefinitions: List[ToolDefinition] = Nil,
    extra: Option[Json.Obj] = None,
) derives Schema, CanEqual

// A tool available to the agent, in OpenAI's function-calling shape.
@rejectExtraFields
final case class ToolDefinition(function: FunctionDefinition, `type`: ToolType = ToolType.Function)
    derives Schema, CanEqual

enum ToolType derives Schema, CanEqual:
  @caseName("function") case Function

@rejectExtraFields
final case class FunctionDefinition(
    name: String,
    description: Option[String] = None,
    parameters: Option[Json.Obj] = None,
    // OpenAI's strict schema adherence
    strict: Option[Boolean] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class FinalMetrics(
    @fieldName("total_prompt_tokens") totalPromptTokens: Option[Long] = None,
    @fieldName("total_completion_tokens") totalCompletionTokens: Option[Long] = None,
    @fieldName("total_cached_tokens") totalCachedTokens: Option[Long] = None,
    @fieldName("total_cost_usd") totalCostUsd: Option[Double] = None,
    @fieldName("total_steps") totalSteps: Option[Int] = None,
    extra: Option[Json.Obj] = None,
) derives Schema, CanEqual
