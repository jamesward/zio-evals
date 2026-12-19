package com.jamesward.zio_evals.atif

import zio.Chunk
import zio.json.ast.Json

// The rules of a trajectories document across its records (SPEC.md, Record
// Ordering and Self-Containment; Document Header and Manifest), checked on
// records that each decoded.
private[atif] object TrajectoriesRules:

  private final case class Traj(line: Line, id: TrajectoryId, sessionId: Option[SessionId], trajectory: Trajectory)
  private final case class StepLine(line: Line, trajectoryId: TrajectoryId, sessionId: Option[SessionId], step: Step)

  def check(meta: DocumentMeta, lines: List[Line]): Checked[AtifDocument] =
    val sessions = lines.collect { case l @ Line(_, _, AtifRecord.Session(id, s)) => (l, id, s) }
    val trajs    = lines.collect { case l @ Line(_, _, AtifRecord.Trajectory(sid, id, t)) => Traj(l, id, sid, t) }
    val steps    = lines.collect { case l @ Line(_, _, AtifRecord.Step(sid, id, s)) => StepLine(l, id, sid, s) }
    val extensions = lines.collect { case Line(_, _, AtifRecord.Extension(sid, tid, e)) => ExtensionEntry(e, sid, tid) }
    val firstTraj  = trajs.groupBy(_.id).view.mapValues(_.head).toMap
    val stepsOf    = steps.groupBy(_.trajectoryId)

    val violations =
      sessionRules(sessions.map((l, id, _) => (l, id)), trajs) ++ trajectoryRules(trajs) ++
        stepRules(steps, firstTraj) ++ stepIds(trajs.distinctBy(_.id), stepsOf, firstTraj) ++
        cycles(trajs.distinctBy(_.id), firstTraj) ++ meta.manifest.toList.flatMap(manifest(_, lines))
    val warnings = chronology(sessions, trajs, steps)
    val document = TrajectoriesDocument(
      trajectories = trajs.map(t => TrajectoryEntry(t.id, t.trajectory, stepsOf.getOrElse(t.id, Nil).map(_.step), t.sessionId)),
      sessions = sessions.map((_, id, s) => SessionEntry(id, s)),
      extensionRecords = extensions,
      createTime = meta.createTime,
      manifest = meta.manifest,
      extensions = meta.extensions,
      schemaVersion = meta.schemaVersion,
    )
    Checked(AtifReader.violations(violations).toLeft(document), warnings)

  // A session_id has one session record, before every trajectory carrying it.
  private def sessionRules(sessions: List[(Line, SessionId)], trajs: List[Traj]): List[AtifViolation] =
    sessions.zipWithIndex.flatMap { case ((line, id), i) =>
      if sessions.take(i).exists(_._2 == id) then
        List(AtifViolation(s"${line.pointer}/session_id", s"session '${id.value}' is repeated"))
      else
        trajs.find(t => t.sessionId.contains(id) && t.line.number < line.number).map(_ =>
          AtifViolation(line.pointer, s"session '${id.value}' comes after one of its trajectories")
        ).toList
    }

  // One record per trajectory_id; a Delta child's parent comes earlier in the file.
  private def trajectoryRules(trajs: List[Traj]): List[AtifViolation] =
    trajs.zipWithIndex.flatMap { (t, i) =>
      val earlier = trajs.take(i)
      val body = s"${t.line.pointer}/trajectory"
      val own = List(
        Environments.check(t.trajectory.environments).left.toOption.map(AtifViolation(s"$body/environments", _)),
        Lineage.root(t.trajectory.parentTrajectoryId, t.trajectory.trajectoryDepth, t.trajectory.ancestorTrajectoryIds)
          .left.toOption.map(AtifViolation(body, _)),
      ).flatten
      own ++ (if earlier.exists(_.id == t.id) then
        List(AtifViolation(s"${t.line.pointer}/trajectory_id", s"trajectory '${t.id.value}' is repeated"))
      else if t.trajectory.isDelta then
        val pointer = s"${t.line.pointer}/trajectory/parent_steps_excluded"
        t.trajectory.parentTrajectoryId match
          case None => List(AtifViolation(pointer, "Delta Mode needs a parent_trajectory_id"))
          case Some(parent) if !earlier.exists(_.id == parent) =>
            List(AtifViolation(pointer, s"Delta Mode needs parent '${parent.value}' earlier in the file"))
          case Some(_) => Nil
      else Nil)
    }

  // A step follows its trajectory's record, agrees with its session, and declares action ids new to the trajectory.
  private def stepRules(steps: List[StepLine], trajs: Map[TrajectoryId, Traj]): List[AtifViolation] =
    val placement = steps.flatMap { s =>
      trajs.get(s.trajectoryId) match
        case None => List(AtifViolation(s.line.pointer, s"no trajectory record for '${s.trajectoryId.value}'"))
        case Some(t) =>
          List(
            Option.when(t.line.number > s.line.number)(
              AtifViolation(s.line.pointer, s"step of '${s.trajectoryId.value}' comes before its trajectory record")
            ),
            s.sessionId.filterNot(t.sessionId.contains).map(sid =>
              AtifViolation(s"${s.line.pointer}/session_id",
                s"session_id '${sid.value}' does not match trajectory '${s.trajectoryId.value}'")
            ),
          ).flatten
    }
    val actions = steps.groupBy(_.trajectoryId).values.toList.flatMap { ofTrajectory =>
      ofTrajectory.zipWithIndex.flatMap { (s, i) =>
        val declared = ofTrajectory.take(i).flatMap(_.step.actions.map(_.actionId)).toSet
        s.step.actions.zipWithIndex.collect {
          case (a, j) if declared.contains(a.actionId) =>
            AtifViolation(s"${s.line.pointer}/step/actions/$j/action_id",
              s"action_id '${a.actionId.value}' is declared by an earlier step")
        }
      }
    }
    placement ++ actions

  // Steps are contiguous from first_step_id; step_count counts them; a Delta child's parent supplies the omitted prefix.
  private def stepIds(trajs: List[Traj], stepsOf: Map[TrajectoryId, List[StepLine]], byId: Map[TrajectoryId, Traj])
      : List[AtifViolation] =
    def ids(id: TrajectoryId): List[Int] = stepsOf.getOrElse(id, Nil).map(_.step.stepId.value)
    // The last step a trajectory supplies: its own last, or a step-free Delta child's parent_step_id.
    def lastStep(t: Traj): Int = ids(t.id).lastOption.getOrElse(
      if t.trajectory.isDelta then t.trajectory.parentStepId.fold(0)(_.value) else 0
    )
    trajs.flatMap { t =>
      val own = stepsOf.getOrElse(t.id, Nil)
      // An absent (derived) first_step_id: a Delta child starts at its first step, any other trajectory at 1.
      val start = t.trajectory.firstStepId.fold(if t.trajectory.isDelta then ids(t.id).headOption.getOrElse(1) else 1)(_.value)
      val contiguous = own.zipWithIndex.collect {
        case (s, i) if s.step.stepId.value != start + i =>
          AtifViolation(s"${s.line.pointer}/step/step_id", s"expected step_id ${start + i}, found ${s.step.stepId.value}")
      }.take(1)
      val count = t.trajectory.stepCount.map(_.value) match
        case Some(n) if n != own.size =>
          List(AtifViolation(s"${t.line.pointer}/trajectory/step_count", s"step_count $n, but ${own.size} step records"))
        case Some(0) if t.trajectory.firstStepId.isDefined =>
          List(AtifViolation(s"${t.line.pointer}/trajectory/first_step_id", "first_step_id is omitted when step_count is 0"))
        case _ => Nil
      val prefix = t.trajectory.parentTrajectoryId.flatMap(byId.get).filter(p => t.trajectory.isDelta && p.line.number < t.line.number)
        .flatMap { parent =>
          val prefixEnd = ids(t.id).headOption.map(_ - 1)
            .orElse(t.trajectory.firstStepId.map(_.value - 1))
            .getOrElse(t.trajectory.parentStepId.fold(0)(_.value))
          Option.when(lastStep(parent) < prefixEnd)(
            AtifViolation(s"${t.line.pointer}/trajectory/first_step_id",
              s"steps 1 .. $prefixEnd are omitted, but parent '${parent.id.value}' supplies steps only to ${lastStep(parent)}")
          )
        }
      contiguous ++ count ++ prefix
    }

  // parent_trajectory_id edges among the file's trajectories form a tree.
  private def cycles(trajs: List[Traj], byId: Map[TrajectoryId, Traj]): List[AtifViolation] =
    def ancestors(t: Traj): LazyList[TrajectoryId] =
      LazyList.unfold(t.trajectory.parentTrajectoryId)(_.flatMap(byId.get).map(p => (p.id, p.trajectory.parentTrajectoryId)))
    val cyclic = trajs.filter(t => ancestors(t).take(trajs.size).contains(t.id))
    cyclic.headOption.map(t =>
      AtifViolation(s"${t.line.pointer}/trajectory/parent_trajectory_id", s"'${t.id.value}' is its own ancestor")
    ).toList

  // Every populated manifest field agrees with its body record; manifest agents inline no catalogs.
  private def manifest(m: DocumentManifest, lines: List[Line]): List[AtifViolation] =
    val pointer = "/1/meta/manifest"
    def body(kind: String, idKey: String, id: String): Option[Json.Obj] =
      lines.map(_.json).find(o => field(o, "type").contains(Json.Str(kind)) && field(o, idKey).contains(Json.Str(id)))
    val trajectories = m.trajectories.zipWithIndex.flatMap { (entry, i) =>
      val p = s"$pointer/trajectories/$i"
      body("trajectory", "trajectory_id", entry.id.value) match
        case None => List(AtifViolation(p, s"no trajectory record '${entry.id.value}'"))
        case Some(b) =>
          val session = entry.sessionId.filterNot(s => field(b, "session_id").contains(Json.Str(s.value))).map(_ =>
            AtifViolation(s"$p/session_id", "session_id disagrees with the body")
          )
          val fields = disagreeing(AtifJson.toJson(entry.trajectory), field(b, "trajectory")).map(k =>
            AtifViolation(s"$p/trajectory/$k", s"'$k' disagrees with the body")
          )
          val catalogs = entry.trajectory.agent.toList.flatMap { a =>
            List(
              Option.when(a.systemInstructions.isDefined)("system_instructions"),
              Option.when(a.tools.nonEmpty)("tools"),
              Option.when(a.skills.nonEmpty)("skills"),
              Option.when(a.mcpServers.nonEmpty)("mcp_servers"),
              Option.when(a.subagents.nonEmpty)("subagents"),
            ).flatten.map(k => AtifViolation(s"$p/trajectory/agent/$k", s"the manifest must not inline '$k'"))
          }
          session.toList ++ fields ++ catalogs
    }
    val sessions = m.sessions.zipWithIndex.flatMap { (entry, i) =>
      val p = s"$pointer/sessions/$i"
      body("session", "session_id", entry.id.value) match
        case None => List(AtifViolation(p, s"no session record '${entry.id.value}'"))
        case Some(b) =>
          disagreeing(AtifJson.toJson(entry.session), field(b, "session")).map(k =>
            AtifViolation(s"$p/session/$k", s"'$k' disagrees with the body")
          )
    }
    trajectories ++ sessions

  private def field(o: Json.Obj, key: String): Option[Json] = o.fields.find(_._1 == key).map(_._2)

  // The manifest entry's top-level keys whose values the body doesn't have.
  private def disagreeing(entry: Either[String, Json], body: Option[Json]): List[String] =
    (entry, body) match
      case (Right(Json.Obj(fields)), Some(b: Json.Obj)) =>
        fields.toList.filterNot((k, v) => field(b, k).exists(agrees(v, _))).map(_._1)
      case (Right(Json.Obj(fields)), _) => fields.toList.map(_._1)
      case _                            => Nil

  // Every field the manifest populates is in the body with the same value (objects compared field by field).
  private def agrees(manifest: Json, body: Json): Boolean = (manifest, body) match
    case (Json.Obj(m), b: Json.Obj)   => m.forall((k, v) => field(b, k).exists(agrees(v, _)))
    case (Json.Arr(m), Json.Arr(b))   => m.size == b.size && m.zip(b).forall(agrees)
    case (Json.Num(m), Json.Num(b))   => m.compareTo(b) == 0
    case (Json.Str(m), Json.Str(b))   => m == b
    case (Json.Bool(m), Json.Bool(b)) => m == b
    case (Json.Null, Json.Null)       => true
    case _                            => false

  // start_time is not after end_time, and step start times don't go backwards (warnings).
  private def chronology(sessions: List[(Line, SessionId, Session)], trajs: List[Traj], steps: List[StepLine])
      : List[AtifViolation] =
    def inverted(pointer: String, start: Option[Timestamp], end: Option[Timestamp]): Option[AtifViolation] =
      start.zip(end).filter((s, e) => e.toInstant.isBefore(s.toInstant)).map(_ =>
        AtifViolation(pointer, "start_time is after end_time")
      )
    val sessionWarnings = sessions.flatMap((l, _, s) => inverted(s"${l.pointer}/session", s.startTime, s.endTime))
    val trajWarnings    = trajs.flatMap(t => inverted(s"${t.line.pointer}/trajectory", t.trajectory.startTime, t.trajectory.endTime))
    val stepWarnings = steps.flatMap { s =>
      inverted(s"${s.line.pointer}/step", s.step.startTime, s.step.endTime).toList ++
        s.step.actions.zipWithIndex.flatMap((a, i) => inverted(s"${s.line.pointer}/step/actions/$i", a.startTime, a.endTime))
    }
    val backwards = steps.groupBy(_.trajectoryId).values.toList.flatMap { ofTrajectory =>
      ofTrajectory.flatMap(s => s.step.startTime.map((s, _))).sliding(2).collect {
        case List((_, previous), (s, start)) if start.toInstant.isBefore(previous.toInstant) =>
          AtifViolation(s"${s.line.pointer}/step/start_time", "step start_time goes backwards")
      }
    }
    sessionWarnings ++ trajWarnings ++ stepWarnings ++ backwards
