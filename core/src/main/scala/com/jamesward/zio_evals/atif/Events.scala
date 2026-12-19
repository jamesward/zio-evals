package com.jamesward.zio_evals.atif

import zio.json.ast.Json
import zio.schema.{ derived, DeriveSchema, Schema }
import zio.schema.annotation.{ fieldName, rejectExtraFields }
import AtifJson.given

// Events documents leave out what consolidation derives: content parts may
// omit `type`, and canonical actions their required fields (`CanonicalPatch`).

// An action declaration, or an update to a declared action's output or enrichment.
@rejectExtraFields
final case class ActionEvent(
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
    name: Option[ToolName] = None,
    uri: Option[Identifier] = None,
    arguments: Option[Json.Obj] = None,
    approval: Option[ApprovalInfo] = None,
    output: List[OutputPart] = Nil,
    canonical: Option[CanonicalPatch] = None,
    model: Option[ModelMetadata] = None,
    metrics: Option[StepMetrics] = None,
    @fieldName("start_time") startTime: Option[Timestamp] = None,
    @fieldName("end_time") endTime: Option[Timestamp] = None,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives CanEqual

object ActionEvent:
  private given Schema[OutputPart] = OutputPart.eventSchema
  given Schema[ActionEvent]        = DeriveSchema.gen[ActionEvent]

// A slice of a step: a user or system turn, or part of an agent turn.
@rejectExtraFields
final case class StepEvent(
    @fieldName("step_id") stepId: Option[StepId] = None,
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
    actions: List[ActionEvent] = Nil,
    citations: List[Citation] = Nil,
    error: Option[ErrorInfo] = None,
    @fieldName("stop_reason") stopReason: Option[StopReason] = None,
    metrics: Option[StepMetrics] = None,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives CanEqual

object StepEvent:
  private given Schema[ContentPart] = ContentPart.eventSchema

  given Schema[StepEvent] = DeriveSchema.gen[StepEvent].transformOrFail(
    step =>
      val ids = step.actions.map(_.actionId)
      ids.diff(ids.distinct).headOption.map(id => s"action_id '${id.value}' is repeated in the step").toLeft(step),
    Right(_),
  )

// A jump: the event after it follows `afterEventId` (or the root when it's absent) instead of the stream head.
@rejectExtraFields
final case class EventBranch(
    @fieldName("after_event_id") afterEventId: Option[EventId] = None,
    reason: Option[NonEmptyString] = None,
) derives Schema, CanEqual

// What one event carries.
enum EventPayload derives CanEqual:
  case SessionUpdate(session: SessionPatch)
  case TrajectoryUpdate(trajectory: TrajectoryPatch)
  case StepSlice(step: StepEvent, branch: Option[EventBranch] = None)
  case ActionUpdate(action: ActionEvent)
  // A standalone jump (a rollback) with no payload.
  case Branch(branch: EventBranch)

final case class TrajectoryEvent(
    eventId: EventId,
    timestamp: Timestamp,
    payload: EventPayload,
    seq: Option[EventSeq] = None,
    responseId: Option[ResponseId] = None,
    extensions: Option[Extensions] = None,
) derives CanEqual

object TrajectoryEvent:
  @rejectExtraFields
  private final case class Wire(
      @fieldName("event_id") eventId: EventId,
      branch: Option[EventBranch] = None,
      seq: Option[EventSeq] = None,
      timestamp: Timestamp,
      @fieldName("response_id") responseId: Option[ResponseId] = None,
      session: Option[SessionPatch] = None,
      trajectory: Option[TrajectoryPatch] = None,
      step: Option[StepEvent] = None,
      action: Option[ActionEvent] = None,
      extensions: Option[Extensions] = None,
  ) derives Schema

  given Schema[TrajectoryEvent] = Schema[Wire].transformOrFail(
    w =>
      val payload = (w.session, w.trajectory, w.step, w.action, w.branch) match
        case (Some(s), None, None, None, None)    => Right(EventPayload.SessionUpdate(s))
        case (None, Some(t), None, None, None)    => Right(EventPayload.TrajectoryUpdate(t))
        case (None, None, Some(s), None, b)       => Right(EventPayload.StepSlice(s, b))
        case (None, None, None, Some(a), None)    => Right(EventPayload.ActionUpdate(a))
        case (None, None, None, None, Some(b))    => Right(EventPayload.Branch(b))
        case (None, None, None, None, None)       => Left("an event needs a payload or a branch")
        case (s, t, None, a, Some(_)) if List(s, t, a).count(_.isDefined) == 1 =>
          Left("a branch is paired only with a step")
        case _ => Left("an event carries one payload")
      payload.map(TrajectoryEvent(w.eventId, w.timestamp, _, w.seq, w.responseId, w.extensions)),
    e =>
      val base = Wire(e.eventId, seq = e.seq, timestamp = e.timestamp, responseId = e.responseId, extensions = e.extensions)
      Right(e.payload match
        case EventPayload.SessionUpdate(s)    => base.copy(session = Some(s))
        case EventPayload.TrajectoryUpdate(t) => base.copy(trajectory = Some(t))
        case EventPayload.StepSlice(s, b)     => base.copy(step = Some(s), branch = b)
        case EventPayload.ActionUpdate(a)     => base.copy(action = Some(a))
        case EventPayload.Branch(b)           => base.copy(branch = Some(b))
      ),
  )
