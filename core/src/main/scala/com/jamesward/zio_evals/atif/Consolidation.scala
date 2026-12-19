package com.jamesward.zio_evals.atif

import EventsRules.Ev

// Phase 1 of stream consolidation, over one trajectory's step and action
// events: link each event to its predecessor, following branch jumps and
// late updates to actions on displaced branches, and return every chain from
// the root to a leaf (the trunk, then each displaced tip). Reports branch
// targets that aren't an earlier step, action or standalone-branch event.
private[atif] object Phase1:

  private final case class State(
      prev: Map[EventId, Option[EventId]] = Map.empty,
      byId: Map[EventId, Ev] = Map.empty,
      alias: Map[EventId, Option[EventId]] = Map.empty,
      head: Option[EventId] = None,
      tips: Vector[EventId] = Vector.empty,
      declaredBy: Map[ActionId, EventId] = Map.empty,
      violations: List[AtifViolation] = Nil,
  ):
    def chain(leaf: Option[EventId]): List[EventId] =
      LazyList.unfold(leaf)(_.map(id => (id, prev.getOrElse(id, None)))).take(prev.size + 1).toList.reverse

    def link(e: Ev, to: Option[EventId]): State = copy(prev = prev.updated(e.id, to), byId = byId.updated(e.id, e))

    def declare(e: Ev, ids: List[ActionId]): State =
      copy(declaredBy = ids.foldLeft(declaredBy)((m, a) => if m.contains(a) then m else m.updated(a, e.id)))

  def chains(events: List[Ev]): (List[List[Ev]], List[AtifViolation]) =
    val end = events.foldLeft(State())((s, e) => follow(jump(s, e), e))
    val leaves = end.head.toList ++ end.tips
    (leaves.map(l => end.chain(Some(l)).flatMap(end.byId.get)), end.violations.reverse)

  // A branch (standalone, or with a step) moves the head to its target, keeping the old head as a displaced tip.
  private def jump(s: State, e: Ev): State =
    e.branch.fold(s) { b =>
      val target: Option[Option[EventId]] = b.afterEventId match
        case None => Some(None)
        case Some(a) => if s.prev.contains(a) then Some(Some(a)) else s.alias.get(a)
      target match
        case None =>
          s.copy(violations = AtifViolation(s"/${e.line}/event/branch/after_event_id",
            "after_event_id is not an earlier step, action or branch event of this trajectory") :: s.violations)
        case Some(t) =>
          val tips = s.head.filter(h => !t.contains(h)).fold(s.tips)(s.tips :+ _)
          s.copy(head = t, tips = tips)
    }

  private def follow(s: State, e: Ev): State = e.kind match
    case Ev.Kind.Branch(_) => s.copy(alias = s.alias.updated(e.id, s.head))
    case Ev.Kind.Step(_, _) => s.link(e, s.head).copy(head = Some(e.id)).declare(e, e.declared)
    case Ev.Kind.Action(action) =>
      val onHead = s.chain(s.head).toSet
      s.declaredBy.get(action.actionId) match
        case Some(d) if !onHead.contains(d) =>
          // A late update to an action of a displaced branch extends that branch, not the trunk.
          s.tips.zipWithIndex.find((t, _) => s.chain(Some(t)).contains(d)) match
            case Some((t, i)) => s.link(e, Some(t)).copy(tips = s.tips.updated(i, e.id))
            case None         => s.link(e, s.head).copy(head = Some(e.id))
        case Some(_) => s.link(e, s.head).copy(head = Some(e.id))
        case None    => s.link(e, s.head).copy(head = Some(e.id)).declare(e, List(action.actionId))

// Phase 2 over one chain: which events fold into which logical step. Reports
// action ids declared by two steps, and action markers that don't resolve in
// their own step (the TCK's AMB-107 = step).
private[atif] object Phase2:

  private enum TurnState derives CanEqual:
    case Idle, Generating, Observed

  private final case class Turn(
      source: StepSource,
      compaction: Option[CompactionInfo] = None,
      responseId: Option[ResponseId] = None,
      stopped: Boolean = false,
      declared: List[ActionId] = Nil,
      markers: List[(ActionId, String)] = Nil,
  )

  private final case class State(
      turns: Vector[Turn] = Vector.empty,
      current: Option[Int] = None,
      state: TurnState = TurnState.Idle,
      owner: Map[ActionId, Int] = Map.empty,
      byResponse: Map[ResponseId, Int] = Map.empty,
      lastAgent: Option[Int] = None,
      violations: List[AtifViolation] = Nil,
  ):
    def update(i: Int)(f: Turn => Turn): State = copy(turns = turns.updated(i, f(turns(i))))
    def open(turn: Turn): (State, Int) = (copy(turns = turns :+ turn), turns.size)

  def violations(chain: List[Ev]): List[AtifViolation] =
    val end = chain.foldLeft(State())(fold)
    end.violations.reverse ++ end.turns.toList.flatMap(t =>
      t.markers.filterNot((a, _) => t.declared.contains(a)).map((a, p) => AtifViolation(p, s"no action '${a.value}' in this step"))
    )

  private def fold(s: State, e: Ev): State = e.kind match
    case Ev.Kind.Branch(_) => s
    case Ev.Kind.Action(action) =>
      s.owner.get(action.actionId) match
        // R2: an update to a declared action.
        case Some(k) => if s.current.contains(k) then s.copy(state = TurnState.Observed) else s
        case None =>
          val (next, target) = e.responseId.flatMap(s.byResponse.get).fold(agentTarget(s, e))(k => (s, k))
          merge(next.copy(owner = next.owner.updated(action.actionId, target)).update(target)(t =>
            t.copy(declared = t.declared :+ action.actionId)
          ), e, target)
    case Ev.Kind.Step(step, _) =>
      step.source match
        case StepSource.User | StepSource.System => mergeStep(userOrSystem(s, step), e, step)
        case StepSource.Agent =>
          e.responseId.flatMap(s.byResponse.get) match
            case Some(k) => mergeStep((s, k), e, step) // R5
            case None if lateFieldsOnly(step) => late(s, e, step) // R9
            case None => mergeStep(agentTarget(s, e), e, step)

  // R3/R4: a user or system step closes the current one, except that a system compaction boundary
  // coalesces with an immediately following summary-only compaction event.
  private def userOrSystem(s: State, step: StepEvent): (State, Int) =
    val coalesce = (s.turns.lastOption, step.compaction) match
      case (Some(last), Some(incoming)) =>
        last.compaction.exists { previous =>
          last.source == StepSource.System && step.source == StepSource.System && previous.summary.isEmpty &&
          incoming.summary.isDefined && incoming.eventIdStart.isEmpty && incoming.eventIdEnd.isEmpty &&
          incoming.stepIdStart.isEmpty && incoming.stepIdEnd.isEmpty &&
          !incoming.boundary.zip(previous.boundary).exists(_ != _)
        }
      case _ => false
    val (next, target) = if coalesce then (s, s.turns.size - 1) else s.open(Turn(step.source, step.compaction))
    (next.copy(current = None, state = TurnState.Idle), target)

  // R7 coalesces into the current agent step; R6/R8/R10 open a new one.
  private def agentTarget(s: State, e: Ev): (State, Int) =
    val coalesce = (s.state, s.current) match
      case (TurnState.Generating, Some(k)) =>
        val t = s.turns(k)
        (e.responseId.isDefined && e.responseId == t.responseId) || (e.responseId.isEmpty && !t.stopped)
      case _ => false
    s.current.filter(_ => coalesce) match
      case Some(k) => (s, k)
      case None =>
        val (next, k) = s.open(Turn(StepSource.Agent))
        (next.copy(current = Some(k), state = TurnState.Generating, lastAgent = Some(k)), k)

  private def lateFieldsOnly(step: StepEvent): Boolean =
    (step.metrics.isDefined || step.stopReason.isDefined) &&
      step.copy(metrics = None, stopReason = None) == StepEvent(source = step.source)

  // R9: late metrics or stop_reason attach to the current or latest agent step.
  private def late(s: State, e: Ev, step: StepEvent): State =
    s.current.orElse(s.lastAgent).fold(s) { k =>
      val stopped = if step.stopReason.isDefined then s.update(k)(_.copy(stopped = true)) else s
      e.responseId.filterNot(stopped.byResponse.contains).fold(stopped)(r =>
        stopped.copy(byResponse = stopped.byResponse.updated(r, k))
      )
    }

  private def merge(s: State, e: Ev, target: Int): State =
    e.responseId.filterNot(s.byResponse.contains).fold(s)(r =>
      s.copy(byResponse = s.byResponse.updated(r, target)).update(target)(t => t.copy(responseId = t.responseId.orElse(Some(r))))
    )

  private def mergeStep(at: (State, Int), e: Ev, step: StepEvent): State =
    val (s, target) = at
    val stopped = if step.stopReason.isDefined then merge(s, e, target).update(target)(_.copy(stopped = true)) else merge(s, e, target)
    val declared = step.actions.zipWithIndex.foldLeft(stopped) { case (acc, (a, i)) =>
      val owned = acc.owner.get(a.actionId) match
        case Some(k) if k != target =>
          acc.copy(violations = AtifViolation(s"/${e.line}/event/step/actions/$i/action_id",
            s"action_id '${a.actionId.value}' is declared by another step") :: acc.violations)
        case Some(_) => acc
        case None    => acc.copy(owner = acc.owner.updated(a.actionId, target))
      owned.update(target)(t => t.copy(declared = t.declared :+ a.actionId))
    }
    declared.update(target)(t => t.copy(markers = t.markers ++ e.markers))
