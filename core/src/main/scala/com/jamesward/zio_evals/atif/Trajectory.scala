package com.jamesward.zio_evals.atif

import zio.schema.{ derived, DeriveSchema, Schema }
import zio.schema.annotation.{ fieldName, rejectExtraFields }
import AtifJson.given

// One linear execution path: a root run, a subagent, a fork, a candidate, a
// compaction run or a discarded rewind or retry. Its steps are records of
// their own in the document (`TrajectoryEntry`).
@rejectExtraFields
final case class Trajectory(
    @fieldName("parent_trajectory_id") parentTrajectoryId: Option[TrajectoryId] = None,
    @fieldName("parent_reason") parentReason: Option[LineageReason] = None,
    @fieldName("parent_event_id") parentEventId: Option[EventId] = None,
    @fieldName("parent_action_id") parentActionId: Option[ActionId] = None,
    @fieldName("parent_step_id") parentStepId: Option[StepId] = None,
    // Delta Mode: the parent's unchanged prefix steps are left out.
    @fieldName("parent_steps_excluded") parentStepsExcluded: Option[Boolean] = None,
    // Derived lineage: `Some(Nil)` on a root.
    @fieldName("ancestor_trajectory_ids") ancestorTrajectoryIds: Option[List[TrajectoryId]] = None,
    @fieldName("child_trajectory_ids") childTrajectoryIds: Option[List[TrajectoryId]] = None,
    @fieldName("trajectory_depth") trajectoryDepth: Option[Count] = None,
    version: Option[String] = None,
    title: Option[String] = None,
    principal: Option[Principal] = None,
    status: Option[TrajectoryStatus] = None,
    error: Option[ErrorInfo] = None,
    @fieldName("start_time") startTime: Option[Timestamp] = None,
    @fieldName("end_time") endTime: Option[Timestamp] = None,
    agent: AgentMetadata,
    environments: List[EnvironmentDefinition] = Nil,
    @fieldName("step_count") stepCount: Option[Count] = None,
    @fieldName("first_step_id") firstStepId: Option[StepId] = None,
    @fieldName("final_metrics") finalMetrics: Option[FinalMetrics] = None,
    tags: List[String] = Nil,
    notes: Option[String] = None,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual:
  def isDelta: Boolean = parentStepsExcluded.contains(true)

// A trajectory's rules beyond its schema (checked by `TrajectoriesRules`, where the record's line is known).
private[atif] object Lineage:
  // A root (no parent) is at depth 0 and has no ancestors, when it gives them.
  def root(parent: Option[TrajectoryId], depth: Option[Count], ancestors: Option[List[TrajectoryId]])
      : Either[String, Unit] =
    if parent.isDefined then Right(())
    else if depth.exists(_.value != 0) then Left("a root trajectory has trajectory_depth 0")
    else if ancestors.exists(_.nonEmpty) then Left("a root trajectory has no ancestor_trajectory_ids")
    else Right(())

// A trajectory's entry in `meta.manifest`: a preview of its body record, every field optional.
@rejectExtraFields
final case class ManifestTrajectory(
    @fieldName("parent_trajectory_id") parentTrajectoryId: Option[TrajectoryId] = None,
    @fieldName("parent_reason") parentReason: Option[LineageReason] = None,
    @fieldName("parent_event_id") parentEventId: Option[EventId] = None,
    @fieldName("parent_action_id") parentActionId: Option[ActionId] = None,
    @fieldName("parent_step_id") parentStepId: Option[StepId] = None,
    @fieldName("parent_steps_excluded") parentStepsExcluded: Option[Boolean] = None,
    @fieldName("ancestor_trajectory_ids") ancestorTrajectoryIds: Option[List[TrajectoryId]] = None,
    @fieldName("child_trajectory_ids") childTrajectoryIds: Option[List[TrajectoryId]] = None,
    @fieldName("trajectory_depth") trajectoryDepth: Option[Count] = None,
    version: Option[String] = None,
    title: Option[String] = None,
    principal: Option[Principal] = None,
    status: Option[TrajectoryStatus] = None,
    error: Option[ErrorInfo] = None,
    @fieldName("start_time") startTime: Option[Timestamp] = None,
    @fieldName("end_time") endTime: Option[Timestamp] = None,
    agent: Option[AgentMetadataPatch] = None,
    environments: Option[List[EnvironmentDefinition]] = None,
    @fieldName("step_count") stepCount: Option[Count] = None,
    @fieldName("first_step_id") firstStepId: Option[StepId] = None,
    @fieldName("final_metrics") finalMetrics: Option[FinalMetrics] = None,
    tags: Option[List[String]] = None,
    notes: Option[String] = None,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// A `{ trajectory }` event: fields that merge into the trajectory as the stream goes.
@rejectExtraFields
final case class TrajectoryPatch(
    @fieldName("parent_trajectory_id") parentTrajectoryId: Option[TrajectoryId] = None,
    @fieldName("parent_reason") parentReason: Option[LineageReason] = None,
    @fieldName("parent_event_id") parentEventId: Option[EventId] = None,
    @fieldName("parent_action_id") parentActionId: Option[ActionId] = None,
    @fieldName("parent_steps_excluded") parentStepsExcluded: Option[Boolean] = None,
    version: Option[String] = None,
    title: Option[String] = None,
    principal: Option[Principal] = None,
    status: Option[TrajectoryStatus] = None,
    error: Option[ErrorInfo] = None,
    agent: Option[AgentMetadataPatch] = None,
    environments: List[EnvironmentDefinition] = Nil,
    @fieldName("final_metrics") finalMetrics: Option[FinalMetrics] = None,
    tags: List[String] = Nil,
    notes: Option[String] = None,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives CanEqual

object TrajectoryPatch:
  given Schema[TrajectoryPatch] =
    DeriveSchema.gen[TrajectoryPatch].transformOrFail(p => Environments.check(p.environments).map(_ => p), Right(_))

// Groups related trajectories under one `session_id`.
@rejectExtraFields
final case class Session(
    title: Option[String] = None,
    principal: Option[Principal] = None,
    @fieldName("start_time") startTime: Option[Timestamp] = None,
    @fieldName("end_time") endTime: Option[Timestamp] = None,
    @fieldName("final_metrics") finalMetrics: Option[FinalMetrics] = None,
    tags: Option[List[String]] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class SessionPatch(
    title: Option[String] = None,
    principal: Option[Principal] = None,
    tags: List[String] = Nil,
    @fieldName("final_metrics") finalMetrics: Option[FinalMetrics] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual
