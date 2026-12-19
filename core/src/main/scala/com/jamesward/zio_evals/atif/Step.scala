package com.jamesward.zio_evals.atif

import zio.json.ast.Json
import zio.schema.{ derived, DeriveSchema, Schema }
import zio.schema.annotation.{ fieldName, rejectExtraFields }
import AtifJson.given

// One tool or environment action of a step: its call, its result, and how it
// went. `actionId` is unique within the trajectory.
@rejectExtraFields
final case class Action(
    @fieldName("action_id") actionId: ActionId,
    @fieldName("event_ids") eventIds: List[EventId] = Nil,
    `type`: Option[ActionType] = None,
    @fieldName("parent_action_id") parentActionId: Option[ActionId] = None,
    executor: Option[ActionExecutor] = None,
    @fieldName("environment_name") environmentName: Option[EnvironmentName] = None,
    @fieldName("task_id") taskId: Option[String] = None,
    @fieldName("task_detached") taskDetached: Option[Boolean] = None,
    errored: Option[Boolean] = None,
    error: Option[ErrorInfo] = None,
    name: ToolName,
    uri: Option[Identifier] = None,
    arguments: Option[Json.Obj] = None,
    approval: Option[ApprovalInfo] = None,
    output: List[OutputPart] = Nil,
    canonical: Option[CanonicalAction] = None,
    model: Option[ModelMetadata] = None,
    metrics: Option[StepMetrics] = None,
    @fieldName("start_time") startTime: Option[Timestamp] = None,
    @fieldName("end_time") endTime: Option[Timestamp] = None,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives CanEqual

object Action:
  private given Schema[OutputPart] = OutputPart.consolidatedSchema
  given Schema[Action]             = DeriveSchema.gen[Action]

// One logical turn: a user message, a system instruction or compaction, or one
// agent LLM call with the actions it invoked. `content` interleaves the
// model's output with markers (`ActionMarker`) where each action was invoked.
@rejectExtraFields
final case class Step(
    @fieldName("step_id") stepId: StepId,
    @fieldName("event_ids") eventIds: List[EventId] = Nil,
    @fieldName("original_trajectory_id") originalTrajectoryId: Option[TrajectoryId] = None,
    @fieldName("original_trajectory_reason") originalTrajectoryReason: Option[LineageReason] = None,
    source: StepSource,
    @fieldName("agent_name") agentName: Option[AgentName] = None,
    @fieldName("start_time") startTime: Option[Timestamp] = None,
    @fieldName("end_time") endTime: Option[Timestamp] = None,
    model: Option[ModelMetadata] = None,
    compaction: Option[CompactionInfo] = None,
    content: List[ContentPart] = Nil,
    actions: List[Action] = Nil,
    citations: List[Citation] = Nil,
    error: Option[ErrorInfo] = None,
    @fieldName("stop_reason") stopReason: Option[StopReason] = None,
    metrics: Option[StepMetrics] = None,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives CanEqual:
  // A native step ran in its own trajectory; a copied one came from an ancestor or a merged candidate.
  def isNative: Boolean = originalTrajectoryId.isEmpty

  def action(id: ActionId): Option[Action] = actions.find(_.actionId == id)

object Step:
  private given Schema[ContentPart] = ContentPart.consolidatedSchema

  // Action ids are unique in the step, and each action marker names one of its actions.
  given Schema[Step] = DeriveSchema.gen[Step].transformOrFail(
    step =>
      val ids = step.actions.map(_.actionId)
      val markers = step.content.collect { case m: ActionMarker => m.actionId }
      ids.diff(ids.distinct).headOption match
        case Some(id) => Left(s"action_id '${id.value}' is repeated in the step")
        case None =>
          markers.find(!ids.contains(_)).map(id => s"no action '${id.value}' in this step").toLeft(step),
    Right(_),
  )
