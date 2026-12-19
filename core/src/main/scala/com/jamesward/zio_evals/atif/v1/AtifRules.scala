package com.jamesward.zio_evals.atif.v1

// A broken ATIF rule, at a JSON path in the document (`steps[2].tool_calls`).
final case class AtifViolation(path: String, message: String) derives CanEqual:
  def render: String = s"$path: $message"

// The ATIF rules the types can't express, collected the way the reference
// validator does: every violation, not just the first.
object AtifRules:

  def violations(trajectory: Trajectory): List[AtifViolation] = at("", trajectory)

  private def at(prefix: String, trajectory: Trajectory): List[AtifViolation] =
    val steps = trajectory.steps.toList.zipWithIndex.flatMap((step, i) => stepViolations(s"${prefix}steps[$i]", i + 1, step))
    steps ++ subagentViolations(prefix, trajectory.subagentTrajectories)

  private def stepViolations(path: String, expectedId: Int, step: Step): List[AtifViolation] =
    val callIds = step match
      case agent: Step.Agent           => agent.toolCalls.map(_.id).toSet
      case _: Step.System | _: Step.User => Set.empty[ToolCallId]
    List(
      Option.when(step.stepId != expectedId)(
        AtifViolation(s"$path.step_id", s"expected $expectedId (sequential from 1), got ${step.stepId}")
      ),
      step.llmCallCount.filter(_ < 0).map(n => AtifViolation(s"$path.llm_call_count", s"must be >= 0, got $n")),
    ).flatten ++ deterministicDispatch(path, step) ++
      step.observation.toList.flatMap(_.results.toList.zipWithIndex.flatMap { (result, r) =>
        val resultPath = s"$path.observation.results[$r]"
        result.sourceCallId.filterNot(callIds.contains).map(id =>
          AtifViolation(s"$resultPath.source_call_id", s"'${id.value}' is not a tool_call_id of this step")
        ).toList ++ mediaViolations(s"$resultPath.content", result.content)
      }) ++ mediaViolations(s"$path.message", Some(step.message))

  private def deterministicDispatch(path: String, step: Step): List[AtifViolation] = step match
    case agent: Step.Agent if agent.llmCallCount.contains(0) =>
      List(
        agent.metrics.map(_ => "metrics"),
        agent.reasoningContent.map(_ => "reasoning_content"),
      ).flatten.map(field => AtifViolation(s"$path.$field", "must be absent when llm_call_count is 0"))
    case _: Step.Agent | _: Step.System | _: Step.User => Nil

  private def mediaViolations(path: String, content: Option[Content]): List[AtifViolation] = content match
    case Some(Content.Parts(parts)) =>
      parts.zipWithIndex.collect {
        case (ContentPart.Audio(source), i) if source.durationSec.exists(_ < 0) =>
          AtifViolation(s"$path[$i].source.duration_sec", "must be >= 0")
      }
    case Some(Content.Text(_)) | None => Nil

  private def subagentViolations(prefix: String, subagents: List[Trajectory]): List[AtifViolation] =
    val ids = subagents.flatMap(_.trajectoryId)
    val missingIds = subagents.zipWithIndex.collect { case (sub, i) if sub.trajectoryId.isEmpty =>
      AtifViolation(s"${prefix}subagent_trajectories[$i].trajectory_id", "is required on embedded subagents")
    }
    val duplicates = ids.diff(ids.distinct).distinct.map(id =>
      AtifViolation(s"${prefix}subagent_trajectories", s"trajectory_id '${id.value}' is not unique")
    )
    missingIds ++ duplicates ++ subagents.zipWithIndex.flatMap((sub, i) => at(s"${prefix}subagent_trajectories[$i].", sub))
