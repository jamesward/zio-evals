package com.jamesward.zio_evals.atif

import java.time.{ Instant, LocalDate, LocalDateTime, OffsetDateTime, ZoneOffset }
import scala.util.Try
import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.fieldName
import AtifJson.given

// Upgrades an ATIF v1 trajectory to a v2 trajectories document, by the
// normative mapping (spec/v2.0/references/v1-migration.md). What v2 has no
// field for is kept under the `com.harborframework.v1` extension (`Compat`):
// the v1 `extra`s, the original schema version and ids, and how messages and
// results were written.
//
// One file is upgraded on its own: a `continued_trajectory_ref` is recorded,
// not followed, and an external subagent ref becomes a canonical subagent
// with its path as the `uri`.
object V1Upgrade:

  val CompatNamespace: Either[String, Namespace] = Namespace.from("com.harborframework.v1")

  // The `com.harborframework.v1` extension keys this upgrade writes.
  final case class Compat(
      @fieldName("schema_version") schemaVersion: Option[String] = None,
      @fieldName("omitted_session_id") omittedSessionId: Option[Boolean] = None,
      @fieldName("omitted_trajectory_id") omittedTrajectoryId: Option[Boolean] = None,
      @fieldName("llm_call_count") llmCallCount: Option[Int] = None,
      @fieldName("message_was_string") messageWasString: Option[Boolean] = None,
      @fieldName("continued_trajectory_ref") continuedTrajectoryRef: Option[String] = None,
      @fieldName("subagent_trajectory_ref") subagentTrajectoryRef: List[Json] = Nil,
      extra: Option[Json.Obj] = None,
      @fieldName("tool_call_extra") toolCallExtra: Option[Json.Obj] = None,
      @fieldName("observation_extra") observationExtra: Option[Json.Obj] = None,
      // the v1 tool_call_id, when it was scoped to keep action ids unique
      @fieldName("original_tool_call_id") originalToolCallId: Option[String] = None,
      // an embedded subagent's v1 trajectory_id, when it was scoped to keep trajectory ids unique
      @fieldName("original_trajectory_id") originalTrajectoryId: Option[String] = None,
      // the v1 timestamp, when normalizing it to UTC changed it
      @fieldName("original_timestamp") originalTimestamp: Option[String] = None,
      // a tool definition with fields v2's has no place for (`strict`)
      @fieldName("raw_tool_definition") rawToolDefinition: Option[Json] = None,
      // a result with no source_call_id, as an action of its own
      @fieldName("synthetic_observation") syntheticObservation: Option[Boolean] = None,
      // v1 metrics v2 can't hold (a negative cost or count, a cache count over the input count), by their v1 name
      @fieldName("unpromoted_metrics") unpromotedMetrics: Option[Json.Obj] = None,
  ) derives Schema

  // `trajectoryId` names a root that has neither `trajectory_id` nor `session_id`.
  // `parentTrajectoryId` is the trajectory a continuation file continues, when it's known.
  def upgrade(
      trajectory: v1.Trajectory,
      trajectoryId: Option[TrajectoryId] = None,
      parentTrajectoryId: Option[TrajectoryId] = None,
  ): Either[String, TrajectoriesDocument] =
    for
      rootId <- (trajectory.trajectoryId, trajectory.sessionId) match
        case (Some(id), _)   => TrajectoryId.from(id.value)
        case (None, Some(s)) => TrajectoryId.from(s.value)
        case (None, None) =>
          trajectoryId.toRight("a v1 trajectory with neither trajectory_id nor session_id needs a trajectory_id to upgrade")
      sessionId <- trajectory.sessionId.fold(Right(None))(s => SessionId.from(s.value).map(Some(_)))
      root = Node(trajectory, rootId, None, sessionId, omittedSession = false, Nil, index = None, scopedFrom = None,
        continues = parentTrajectoryId)
      entries <- flatten(root, Set(rootId.value)).map(_._1)
    yield
      val sessions = entries.flatMap(_.sessionId).distinct.map { id =>
        val times = entries.filter(_.sessionId.contains(id)).flatMap(e => e.trajectory.startTime.toList ++ e.trajectory.endTime)
        SessionEntry(id, Session(startTime = times.minOption, endTime = times.maxOption))
      }
      TrajectoriesDocument(entries, sessions)

  // A v1 trajectory in the tree, with its v2 id and lineage.
  private final case class Node(
      source: v1.Trajectory,
      id: TrajectoryId,
      parent: Option[(TrajectoryId, Map[String, (StepId, ActionId)])],
      sessionId: Option[SessionId],
      omittedSession: Boolean,
      ancestors: List[TrajectoryId],
      index: Option[Int],
      scopedFrom: Option[String],
      // the trajectory a continuation file's root continues (outside this document)
      continues: Option[TrajectoryId] = None,
  )

  // The trajectory, then each embedded subagent's (recursively, in order), and the trajectory ids now taken.
  private def flatten(node: Node, used: Set[String]): Either[String, (List[TrajectoryEntry], Set[String])] =
    // Embedded subagents' v2 ids: their v1 trajectory_id, scoped to the parent when another trajectory has it.
    val (childIds, usedAfter) = node.source.subagentTrajectories.foldLeft((List.empty[(v1.Trajectory, String, Option[String])], used)) {
      case ((acc, taken), sub) =>
        val original = sub.trajectoryId.fold(s"${node.id.value}#sub-${acc.size}")(_.value)
        val id = if taken.contains(original) then s"${node.id.value}:$original" else original
        (acc :+ (sub, id, Option.when(id != original)(original)), taken + id)
    }
    val resolve = childIds.flatMap((sub, id, _) => sub.trajectoryId.map(_.value -> id)).toMap
    for
      own <- entry(node, resolve, childIds.map(_._2))
      (entry, spawnedBy) = own
      children <- traverse(childIds.zipWithIndex) { case ((sub, id, original), i) =>
        for
          tid <- TrajectoryId.from(id)
          sid <- sub.sessionId.fold(Right(None))(s => SessionId.from(s.value).map(Some(_)))
        yield Node(sub, tid, Some((node.id, spawnedBy)), sid.orElse(node.sessionId),
          omittedSession = sid.isEmpty, node.ancestors :+ node.id, Some(i), original)
      }
      rest <- children.foldLeft[Either[String, (List[TrajectoryEntry], Set[String])]](Right((Nil, usedAfter))) {
        (acc, child) => acc.flatMap((done, taken) => flatten(child, taken).map((more, t) => (done ++ more, t)))
      }
    yield (entry :: rest._1, rest._2)

  // The trajectory's entry, and which of its actions spawned each embedded subagent (by v2 id).
  private def entry(node: Node, resolve: Map[String, String], children: List[String])
      : Either[String, (TrajectoryEntry, Map[String, (StepId, ActionId)])] =
    val t = node.source
    for
      agent   <- agentMetadata(t.agent)
      envs    <- environments(t.agent.extra)
      steps   <- stepsOf(t, node, resolve)
      metrics <- t.finalMetrics.fold(Right(None))(finalMetrics(_).map(Some(_)))
      compat  <- compatExtensions(Compat(
                   schemaVersion = Some(t.schemaVersion.wire),
                   omittedSessionId = Option.when(node.omittedSession)(true),
                   omittedTrajectoryId = Option.when(t.trajectoryId.isEmpty && node.parent.isEmpty)(true),
                   continuedTrajectoryRef = t.continuedTrajectoryRef,
                   extra = t.extra,
                   originalTrajectoryId = node.scopedFrom,
                 ))
      count   <- Count.from(steps.size)
      depth   <- Count.from(node.ancestors.size)
      childIds <- traverse(children)(TrajectoryId.from)
    yield
      val times = steps.flatMap(s => s.startTime.toList ++ s.endTime)
      val spawned = steps.flatMap(step =>
        step.actions.flatMap(a => subagentIds(a.canonical).map(_ -> (step.stepId, a.actionId)))
      ).toMap
      val spawnedBy = node.parent.flatMap((_, by) => by.get(node.id.value))
      val parentReason = node.parent.map(_ => LineageReason.Subagent)
        .orElse((t.continuedTrajectoryRef.toList ++ node.continues).headOption.map(_ => LineageReason.Continuation))
      // An external parent's lineage isn't known here.
      val external = node.continues.isDefined
      val trajectory = Trajectory(
        parentTrajectoryId = node.parent.map(_._1).orElse(node.continues),
        parentReason = parentReason,
        parentActionId = spawnedBy.map(_._2),
        parentStepId = spawnedBy.map(_._1),
        ancestorTrajectoryIds = Option.when(!external)(node.ancestors),
        childTrajectoryIds = Option.when(childIds.nonEmpty)(childIds),
        trajectoryDepth = Option.when(!external)(depth),
        startTime = times.minOption,
        endTime = times.maxOption,
        agent = agent,
        environments = envs,
        stepCount = Some(count),
        firstStepId = Option.when(steps.nonEmpty)(StepId.First),
        finalMetrics = metrics,
        notes = t.notes,
        extensions = compat,
      )
      (TrajectoryEntry(node.id, trajectory, steps, node.sessionId), spawned)

  private def subagentIds(canonical: Option[CanonicalAction]): List[String] = canonical.toList.flatMap(c =>
    c.target match
      case CanonicalTarget.Semantic(s: CanonicalSubagent, _) => s.trajectoryId.toList
      case CanonicalTarget.Semantic(m: CanonicalMulti, _)    => m.actions.flatMap(a => subagentIds(Some(a)))
      case _                                                 => Nil
  )

  private def agentMetadata(agent: v1.Agent): Either[String, AgentMetadata] =
    val instructions = agent.extra.flatMap(e => string(e, "instructions").orElse(string(e, "system_instructions")))
    for
      name  <- AgentName.from(agent.name)
      tools <- traverse(agent.toolDefinitions)(toolDefinition)
      ext   <- compatExtensions(Compat(extra = agent.extra))
    yield AgentMetadata(name, version = Some(agent.version), model = agent.modelName.map(m => ModelMetadata(name = Some(m))),
      systemInstructions = instructions, tools = tools, extensions = ext)

  private def toolDefinition(tool: v1.ToolDefinition): Either[String, ToolDefinition] =
    val f = tool.function
    for
      name <- ToolName.from(f.name)
      raw  <- AtifJson.toJson(tool)
      ext  <- compatExtensions(Compat(rawToolDefinition = f.strict.map(_ => raw)))
    yield ToolDefinition(name, description = f.description, inputSchema = f.parameters, extensions = ext)

  // `Agent.extra.cwd` and `git` are the default environment.
  private def environments(extra: Option[Json.Obj]): Either[String, List[EnvironmentDefinition]] =
    val cwd = extra.flatMap(string(_, "cwd"))
    val git = extra.flatMap(field(_, "git")).collect { case o: Json.Obj => o }
    val vcs = git.map(g =>
      VcsMetadata(system = Some("git"), repoUri = string(g, "repo_uri").orElse(string(g, "remote")),
        branch = string(g, "branch"), commit = string(g, "commit"),
        dirty = field(g, "dirty").collect { case Json.Bool(b) => b })
    )
    Right(Option.when(cwd.isDefined || vcs.isDefined)(EnvironmentDefinition(cwd = cwd, vcs = vcs)).toList)

  private def stepsOf(t: v1.Trajectory, node: Node, resolve: Map[String, String]): Either[String, List[Step]] =
    t.steps.toList.foldLeft[Either[String, (List[Step], Set[String])]](Right((Nil, Set.empty))) { (acc, step) =>
      acc.flatMap((done, used) => toStep(step, node, resolve, used).map((s, u) => (done :+ s, u)))
    }.map(_._1)

  private def toStep(step: v1.Step, node: Node, resolve: Map[String, String], used: Set[String])
      : Either[String, (Step, Set[String])] =
    val (agentFields, calls) = step match
      case a: v1.Step.Agent => (Some(a), a.toolCalls)
      case _: v1.Step.System | _: v1.Step.User => (None, Nil)
    val results = step.observation.toList.flatMap(_.results.toList)
    for
      stepId  <- StepId.from(step.stepId)
      time    <- step.timestamp.fold(Right(None))(t => timestamp(t.value).map(Some(_)))
      // Action ids are unique in the trajectory: a reused tool_call_id is scoped to its step.
      (ids, usedAfterCalls) = calls.foldLeft((List.empty[String], used)) { case ((ids, taken), call) =>
        val id = unique(s"${step.stepId}:", call.id.value, taken)
        (ids :+ id, taken + id)
      }
      callActions <- traverse(calls.zip(ids)) { (call, id) =>
        // A result answers the first call of the step with its source_call_id.
        val answers = if calls.indexWhere(_.id == call.id) == calls.indexOf(call) then
          results.filter(_.sourceCallId.contains(call.id)) else Nil
        action(id, call, answers, resolve)
      }
      synthetic = results.zipWithIndex.filter(_._1.sourceCallId.forall(id => !calls.exists(_.id == id)))
      (syntheticIds, usedAfter) = synthetic.indices.foldLeft((List.empty[String], usedAfterCalls)) { case ((ids, taken), i) =>
        val id = unique(s"${step.stepId}:", s"${step.stepId}-obs-$i", taken)
        (ids :+ id, taken + id)
      }
      observations <- traverse(synthetic.zip(syntheticIds))((r, id) => syntheticAction(id, r._1, resolve))
      reasoning = agentFields.flatMap(_.reasoningContent).map(r => OutputPart.Reasoning(ReasoningContent(text = Some(r))))
      message <- content(step.message, dropEmpty = calls.nonEmpty)
      markers <- traverse(ids)(ActionId.from).map(_.map(ActionMarker(_)))
      metrics <- agentFields.flatMap(_.metrics).fold(Right(None))(stepMetrics(_).map(Some(_)))
      origin <- step.isCopiedContext.filter(identity).fold(Right(None))(_ =>
        TrajectoryId.from(node.parent.map(_._1).orElse(node.continues).fold("(unknown)")(_.value)).map(Some(_))
      )
      compat <- compatExtensions(Compat(
        llmCallCount = step.llmCallCount,
        messageWasString = Option.when(isText(step.message))(true),
        extra = step.extra,
        originalTimestamp = step.timestamp.map(_.value).filterNot(original => time.exists(_.value == original)),
      ))
      stepModel = agentFields.flatMap(a => model(a.modelName, a.reasoningEffort))
      compaction <- compactionOf(step, results, resolve)
    yield
      val s = Step(
        stepId,
        originalTrajectoryId = origin,
        originalTrajectoryReason = origin.map(_ => if node.parent.isDefined then LineageReason.Subagent else LineageReason.Continuation),
        source = step match
          case _: v1.Step.System => StepSource.System
          case _: v1.Step.User   => StepSource.User
          case _: v1.Step.Agent  => StepSource.Agent,
        startTime = time,
        endTime = time,
        model = stepModel,
        compaction = compaction,
        content = reasoning.toList ++ message ++ markers,
        actions = callActions ++ (if compaction.isDefined then Nil else observations),
        metrics = metrics,
        extensions = compat,
      )
      (s, usedAfter)

  private def unique(prefix: String, id: String, taken: Set[String]): String =
    Iterator.iterate(id)(prefix + _).find(!taken.contains(_)).getOrElse(id)

  private def model(name: Option[String], effort: Option[v1.ReasoningEffort]): Option[ModelMetadata] =
    val level = effort.collect { case v1.ReasoningEffort.Level(l) => l }
    val budget = effort.collect { case v1.ReasoningEffort.Score(s) => s }.flatMap(NonNegativeNumber.from(_).toOption)
    Option.when(name.isDefined || level.isDefined || budget.isDefined)(
      ModelMetadata(name = name, reasoningEffort = level, reasoningBudget = budget)
    )

  // A v1 context-management system step is a compaction step; its refs name the compaction trajectory.
  private def compactionOf(step: v1.Step, results: List[v1.ObservationResult], resolve: Map[String, String])
      : Either[String, Option[CompactionInfo]] =
    val management = step.extra.flatMap(field(_, "context_management")).collect { case o: Json.Obj => o }
    step match
      case _: v1.Step.System if management.isDefined =>
        val cm = management.getOrElse(Json.Obj())
        val refs = results.flatMap(_.subagentTrajectoryRefs)
        val summary = results.flatMap(_.content).headOption.map(_.asText).orElse(Some(step.message.asText)).filter(_.nonEmpty)
        for
          trigger  <- string(cm, "type").fold(Right(None))(CompactionTrigger.from(_).map(Some(_)))
          boundary <- string(cm, "boundary").fold(Right(None))(CompactionBoundary.from(_).map(Some(_)))
        yield Some(CompactionInfo(
          trigger = trigger,
          boundary = boundary,
          summary = summary,
          tokensBefore = long(cm, "tokens_before").flatMap(Tokens.from(_).toOption),
          tokensAfter = long(cm, "tokens_after").flatMap(Tokens.from(_).toOption),
          compactionTrajectoryId = refs.headOption.flatMap(r => targetId(r.target)).map(id => resolve.getOrElse(id, id)),
        ))
      case _ => Right(None)

  private def targetId(target: v1.SubagentTarget): Option[String] = target match
    case v1.SubagentTarget.Embedded(id)               => Some(id.value)
    case v1.SubagentTarget.EmbeddedAndExternal(id, _) => Some(id.value)
    case v1.SubagentTarget.External(_)                => None

  private def action(id: String, call: v1.ToolCall, results: List[v1.ObservationResult], resolve: Map[String, String])
      : Either[String, Action] =
    for
      actionId <- ActionId.from(id)
      name     <- ToolName.from(call.functionName)
      output   <- traverse(results)(r => r.content.fold(Right(Nil))(content(_, dropEmpty = false))).map(_.flatten)
      canon    <- canonical(results.flatMap(_.subagentTrajectoryRefs), resolve)
      refs     <- traverse(results.flatMap(_.subagentTrajectoryRefs))(AtifJson.toJson(_))
      compat   <- compatExtensions(Compat(
                    subagentTrajectoryRef = refs,
                    toolCallExtra = call.extra,
                    observationExtra = results.flatMap(_.extra).headOption,
                    originalToolCallId = Option.when(id != call.id.value)(call.id.value),
                  ))
    yield Action(actionId, name = name, arguments = Some(call.arguments), output = output, canonical = canon,
      extensions = compat)

  // A result with no source_call_id (or one no call of the step has) is an internal action of its own.
  private def syntheticAction(id: String, result: v1.ObservationResult, resolve: Map[String, String]): Either[String, Action] =
    for
      actionId <- ActionId.from(id)
      output   <- result.content.fold(Right(Nil))(content(_, dropEmpty = false))
      canon    <- canonical(result.subagentTrajectoryRefs, resolve)
      refs     <- traverse(result.subagentTrajectoryRefs)(AtifJson.toJson(_))
      compat   <- compatExtensions(Compat(subagentTrajectoryRef = refs, observationExtra = result.extra,
                    syntheticObservation = Some(true),
                    originalToolCallId = result.sourceCallId.map(_.value)))
    yield Action(actionId, `type` = Some(ActionType.Internal), name = ToolName("observation"), output = output,
      canonical = canon, extensions = compat)

  // One subagent ref is `canonical.subagent`; several are `canonical.multi`.
  private def canonical(refs: List[v1.SubagentTrajectoryRef], resolve: Map[String, String])
      : Either[String, Option[CanonicalAction]] =
    def subagent(ref: v1.SubagentTrajectoryRef): CanonicalSubagent =
      val (id, path) = ref.target match
        case v1.SubagentTarget.Embedded(id)                  => (Some(id.value), None)
        case v1.SubagentTarget.External(path)                => (None, Some(path))
        case v1.SubagentTarget.EmbeddedAndExternal(id, path) => (Some(id.value), Some(path))
      val agentName = ref.extra.flatMap(e => string(e, "agent_name").orElse(string(e, "subagent_type")))
      CanonicalSubagent(trajectoryId = id.map(i => resolve.getOrElse(i, i)), uri = path, agentName = agentName)
    Right(refs match
      case Nil        => None
      case List(only) => Some(CanonicalAction(CanonicalTarget.Semantic(subagent(only))))
      case several =>
        Some(CanonicalAction(CanonicalTarget.Semantic(
          CanonicalMulti(several.map(r => CanonicalAction(CanonicalTarget.Semantic(subagent(r)))))
        )))
    )

  private def isText(content: v1.Content): Boolean = content match
    case v1.Content.Text(_)  => true
    case v1.Content.Parts(_) => false

  // A string message is a text part (none when it's empty and the step has tool calls).
  private def content(c: v1.Content, dropEmpty: Boolean): Either[String, List[OutputPart]] = c match
    case v1.Content.Text("") if dropEmpty => Right(Nil)
    case v1.Content.Text(text)            => Right(List(OutputPart.Text(text)))
    case v1.Content.Parts(parts) =>
      traverse(parts) {
        case v1.ContentPart.Text(text) => Right(OutputPart.Text(text))
        case v1.ContentPart.Image(source) =>
          media(MediaKind.Image, wire(source.mediaType), source.path, None)
        case v1.ContentPart.Audio(source) =>
          media(MediaKind.Audio, wire(source.mediaType), source.path, source.durationSec)
      }

  private def media(kind: MediaKind, mediaType: Either[String, String], path: String, duration: Option[Double])
      : Either[String, OutputPart] =
    for
      mt  <- mediaType.flatMap(MediaType.from)
      uri <- NonEmptyString.from(path)
      d   <- duration.fold(Right(None))(Seconds.from(_).map(Some(_)))
    yield OutputPart.Media(kind, MediaSource(BlobLocation.Uri(uri), mt, durationSec = d))

  private def wire[A](a: A)(using Schema[A]): Either[String, String] =
    AtifJson.toJson(a).flatMap {
      case Json.Str(s) => Right(s)
      case other       => Left(s"expected a string, got $other")
    }

  // v1 times are ISO 8601, with or without an offset (or a date only); v2's are UTC. A time without an offset is UTC.
  private def timestamp(value: String): Either[String, Timestamp] =
    Try(OffsetDateTime.parse(value).toInstant)
      .orElse(Try(LocalDateTime.parse(value).toInstant(ZoneOffset.UTC)))
      .orElse(Try(LocalDate.parse(value).atStartOfDay(ZoneOffset.UTC).toInstant))
      .toEither.left.map(_ => s"invalid ISO 8601 timestamp '$value'")
      .map(Timestamp(_))

  private final case class TokenFields(input: Option[Tokens], output: Option[Tokens], cacheRead: Option[Tokens],
      cacheWrite: Option[Tokens], reasoning: Option[Tokens])

  // The v1 values (by v1 name) of the token counts: each that v2 can hold is promoted, and a cache or
  // reasoning count only where the inclusive totals have room for it. The rest are returned by name.
  private def inclusive(input: (String, Option[Long]), output: (String, Option[Long]), cacheRead: (String, Option[Long]),
      cacheWrite: (String, Option[Long]), reasoning: (String, Option[Long])): (TokenFields, List[(String, Json)]) =
    def tokens(n: Option[Long]) = n.flatMap(Tokens.from(_).toOption)
    val in    = tokens(input._2)
    val out   = tokens(output._2)
    val read  = tokens(cacheRead._2).filter(r => in.exists(_.value >= r.value))
    val write = tokens(cacheWrite._2).filter(w => in.exists(_.value >= read.fold(0L)(_.value) + w.value))
    val think = tokens(reasoning._2).filter(r => out.exists(_.value >= r.value))
    val dropped = List(input -> in, output -> out, cacheRead -> read, cacheWrite -> write, reasoning -> think).collect {
      case ((name, Some(v)), None) => name -> Json.Num(v)
    }
    (TokenFields(in, out, read, write, think), dropped)

  // A v1 cost v2 can hold (not negative), or the v1 value kept by name.
  private def cost(name: String, usd: Option[Double]): (Option[Usd], List[(String, Json)]) =
    usd.fold((None, Nil))(u => Usd.from(u).fold(_ => (None, List(name -> Json.Num(u))), c => (Some(c), Nil)))

  private def unpromoted(values: List[(String, Json)]): Option[Json.Obj] =
    Option.when(values.nonEmpty)(Json.Obj(values*))

  private def stepMetrics(m: v1.Metrics): Either[String, StepMetrics] =
    val extra = m.extra.getOrElse(Json.Obj())
    // an alias in `extra` that isn't promoted stays there
    val (t, dropped) = inclusive("prompt_tokens" -> m.promptTokens, "completion_tokens" -> m.completionTokens,
      "cached_tokens" -> m.cachedTokens,
      "" -> alias(extra, "cache_write_tokens", "cache_write_input_tokens", "cache_creation_input_tokens", "cache_creation_tokens"),
      "" -> alias(extra, "reasoning_tokens", "reasoning_output_tokens", "thoughts_tokens", "thoughts"))
    val (usd, costDropped) = cost("cost_usd", m.costUsd)
    for
      source <- string(extra, "cost_source").filter(_.nonEmpty).fold(Right(None))(CostSource.from(_).map(Some(_)))
      compat <- compatExtensions(Compat(extra = m.extra,
                  unpromotedMetrics = unpromoted(dropped.filter(_._1.nonEmpty) ++ costDropped)))
    yield StepMetrics(
      inputTokens = t.input, outputTokens = t.output, cacheReadTokens = t.cacheRead, cacheWriteTokens = t.cacheWrite,
      reasoningTokens = t.reasoning, costUsd = usd, costSource = source,
      promptTokenIds = m.promptTokenIds.map(_.toLong), completionTokenIds = m.completionTokenIds.map(_.toLong),
      logprobs = m.logprobs, extensions = compat,
    )

  private def finalMetrics(m: v1.FinalMetrics): Either[String, FinalMetrics] =
    val extra = m.extra.getOrElse(Json.Obj())
    val (t, dropped) = inclusive("total_prompt_tokens" -> m.totalPromptTokens,
      "total_completion_tokens" -> m.totalCompletionTokens, "total_cached_tokens" -> m.totalCachedTokens,
      "" -> alias(extra, "total_cache_write_tokens", "total_cache_write_input_tokens", "total_cache_creation_input_tokens",
        "total_cache_creation_tokens"),
      "" -> alias(extra, "total_reasoning_tokens", "total_reasoning_output_tokens", "total_thoughts_tokens", "total_thoughts"))
    val (usd, costDropped) = cost("total_cost_usd", m.totalCostUsd)
    val steps = m.totalSteps.flatMap(Count.from(_).toOption)
    val stepsDropped = m.totalSteps.filter(_ => steps.isEmpty).map(n => "total_steps" -> Json.Num(n)).toList
    for
      source <- string(extra, "cost_source").filter(_.nonEmpty).fold(Right(None))(CostSource.from(_).map(Some(_)))
      compat <- compatExtensions(Compat(extra = m.extra,
                  unpromotedMetrics = unpromoted(dropped.filter(_._1.nonEmpty) ++ costDropped ++ stepsDropped)))
    yield FinalMetrics(
      totalInputTokens = t.input, totalOutputTokens = t.output, totalCacheReadTokens = t.cacheRead,
      totalCacheWriteTokens = t.cacheWrite, totalReasoningTokens = t.reasoning, totalCostUsd = usd, costSource = source,
      totalSteps = steps,
      totalDurationMs = field(extra, "total_duration_ms").collect { case Json.Num(n) => n.doubleValue }
        .flatMap(Millis.from(_).toOption),
      extensions = compat,
    )

  // The first alias whose value is a non-negative integer.
  private def alias(extra: Json.Obj, keys: String*): Option[Long] =
    keys.iterator.flatMap(long(extra, _)).find(_ >= 0)

  private def compatExtensions(compat: Compat): Either[String, Option[Extensions]] =
    for
      ns  <- CompatNamespace
      obj <- AtifJson.toObj(compat)
    yield Option.when(obj.fields.nonEmpty)(Map(ns -> obj))

  private def field(o: Json.Obj, key: String): Option[Json] = o.fields.find(_._1 == key).map(_._2)

  private def string(o: Json.Obj, key: String): Option[String] = field(o, key).collect { case Json.Str(s) => s }

  private def long(o: Json.Obj, key: String): Option[Long] =
    field(o, key).collect { case Json.Num(n) => n }.flatMap(n => Try(n.longValueExact).toOption)

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
