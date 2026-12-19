package com.jamesward.zio_evals.atif

// The rules of an events document across its records: envelope ids, `seq`,
// repeated event ids, branch targets, and the action ids and markers of each
// logical step. Logical steps are what consolidation makes of the events:
// Phase 1 (DAG linearization) splits each trajectory's events into the trunk
// and its displaced branches, and Phase 2 (the turn state machine) folds each
// chain into steps (SPEC.md, Stream Consolidation Algorithm).
private[atif] object EventsRules:

  def check(meta: DocumentMeta, lines: List[Line]): Checked[AtifDocument] =
    val read = lines.collect {
      case Line(n, _, AtifRecord.Event(sid, tid, event)) => scope(n, sid, tid, event).map(s => (n, EventsRecord.Event(s, event)))
      case Line(n, _, AtifRecord.Extension(sid, tid, e)) => Right((n, EventsRecord.Extension(ExtensionEntry(e, sid, tid))))
    }
    AtifReader.violations(read.collect { case Left(v) => v }) match
      case Some(violations) => Checked(Left(violations), Nil)
      case None =>
        val records = read.collect { case Right(r) => r }
        val events  = records.collect { case (n, EventsRecord.Event(s, e)) => (n, s, e) }
        val (unique, repeats) = dedupe(events)
        val violations = seq(events) ++ trajectories(unique)
        val document = EventsDocument(records.map(_._2), meta.createTime, meta.extensions, meta.schemaVersion)
        Checked(AtifReader.violations(violations).toLeft(document), repeats)

  // A `{ session }` event names only its session; every other event its trajectory.
  private def scope(line: Int, sessionId: Option[SessionId], trajectoryId: Option[TrajectoryId], event: TrajectoryEvent)
      : Either[AtifViolation, EventScope] =
    (event.payload, sessionId, trajectoryId) match
      case (_: EventPayload.SessionUpdate, Some(s), None) => Right(EventScope.OfSession(s))
      case (_: EventPayload.SessionUpdate, None, _) => Left(AtifViolation(s"/$line/session_id", "session events need session_id"))
      case (_: EventPayload.SessionUpdate, _, Some(_)) =>
        Left(AtifViolation(s"/$line/trajectory_id", "session events carry no trajectory_id"))
      case (_, s, Some(t)) => Right(EventScope.OfTrajectory(t, s))
      case (_, _, None)    => Left(AtifViolation(s"/$line/trajectory_id", "events need trajectory_id"))

  // seq never decreases across the events that set it.
  private def seq(events: List[(Int, EventScope, TrajectoryEvent)]): List[AtifViolation] =
    events.flatMap((n, _, e) => e.seq.map((n, _))).sliding(2).collect {
      case List((_, previous), (n, s)) if s.value < previous.value =>
        AtifViolation(s"/$n/event/seq", s"seq ${s.value} is below the previous ${previous.value}")
    }.toList

  // A repeated event id (within its trajectory, or its session for session events) is
  // deduplicated, with a warning (the TCK's AMB-106 = warn).
  private def dedupe(events: List[(Int, EventScope, TrajectoryEvent)])
      : (List[(Int, EventScope, TrajectoryEvent)], List[AtifViolation]) =
    val firsts = events.zipWithIndex.groupBy((e, _) => (e._2, e._3.eventId)).values.map(_.head._2).toSet
    val (unique, repeated) = events.zipWithIndex.partition((_, i) => firsts.contains(i))
    (unique.map(_._1), repeated.map { case ((n, _, e), _) =>
      AtifViolation(s"/$n/event/event_id", s"event_id '${e.eventId.value}' is repeated (deduplicated)")
    })

  private def trajectories(events: List[(Int, EventScope, TrajectoryEvent)]): List[AtifViolation] =
    val byTrajectory = events.collect {
      case (n, EventScope.OfTrajectory(t, _), e) => (t, n, e)
    }.flatMap((t, n, e) => Ev.of(n, e).map((t, _)))
    byTrajectory.map(_._1).distinct.flatMap { t =>
      val (chains, branchViolations) = Phase1.chains(byTrajectory.collect { case (`t`, ev) => ev })
      branchViolations ++ chains.flatMap(Phase2.violations)
    }

  // A `step` or `action` event, or a standalone `branch`.
  private[atif] final case class Ev(line: Int, id: EventId, responseId: Option[ResponseId], kind: Ev.Kind):
    def branch: Option[EventBranch] = kind match
      case Ev.Kind.Step(_, branch) => branch
      case Ev.Kind.Branch(branch)  => Some(branch)
      case Ev.Kind.Action(_)       => None

    def declared: List[ActionId] = kind match
      case Ev.Kind.Step(step, _)               => step.actions.map(_.actionId)
      case Ev.Kind.Action(_) | Ev.Kind.Branch(_) => Nil

    // The action markers of a step event's content, with their pointers.
    def markers: List[(ActionId, String)] = kind match
      case Ev.Kind.Step(step, _) =>
        step.content.zipWithIndex.collect { case (m: ActionMarker, i) =>
          (m.actionId, s"/$line/event/step/content/$i/action_id")
        }
      case Ev.Kind.Action(_) | Ev.Kind.Branch(_) => Nil

  private[atif] object Ev:
    enum Kind:
      case Step(step: StepEvent, branch: Option[EventBranch])
      case Action(action: ActionEvent)
      case Branch(branch: EventBranch)

    def of(line: Int, event: TrajectoryEvent): Option[Ev] =
      val kind = event.payload match
        case EventPayload.StepSlice(step, branch) => Some(Kind.Step(step, branch))
        case EventPayload.ActionUpdate(action)    => Some(Kind.Action(action))
        case EventPayload.Branch(branch)          => Some(Kind.Branch(branch))
        case _: EventPayload.SessionUpdate | _: EventPayload.TrajectoryUpdate => None
      kind.map(Ev(line, event.eventId, event.responseId, _))
