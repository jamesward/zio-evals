package com.jamesward.zio_evals.inspector

import java.time.{ LocalDateTime, OffsetDateTime, ZoneOffset }
import scala.util.Try
import zio.json.*
import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.fieldName
import com.jamesward.zio_evals.{ EvalVerdict, TrajectoryFiles }
import com.jamesward.zio_evals.atif.*
import com.jamesward.zio_evals.atif.AtifJson.given

// A JSON file's ATIF trajectories as the inspector shows them: each trajectory
// (and its embedded subagents) summarized, and every step, tool call and tool
// result as an entry, with when it ran, how long it took and the tokens it
// used. A file is anything holding trajectories: an ATIF file, an
// `EvalTranscript` (its samples' `trajectory`), a `WorkspaceSampleResult`.
// Pure: built from the file's text.
object TrajectoryIndex:

  enum Kind derives Schema, CanEqual:
    case Prompt, System, Agent, Exchange, ExchangeFailed, ToolCall, ToolResult, ToolFailed

  // One row. `start` and `ms` are the span it ran over, in epoch ms: a step
  // from the previous step's last event to its own last, a tool result from
  // its call. `trajectory` is the trajectory's id in the file.
  final case class Entry(
      i: Int,
      trajectory: Int,
      step: Int,
      kind: Kind,
      title: String,
      start: Option[Long],
      ms: Option[Long],
      inputTokens: Option[Long],
      outputTokens: Option[Long],
      summary: String,
  ) derives Schema

  // A part of an entry's detail: labelled JSON (pretty-printed by the page), or text.
  final case class Part(label: String, json: Option[Json] = None, text: Option[String] = None) derives Schema

  final case class Detail(entry: Entry, parts: List[Part]) derives Schema

  final case class TrajectorySummary(
      id: Int,
      label: String,
      parent: Option[Int],
      agent: String,
      model: Option[String],
      prompt: String,
      outcome: Option[String],
      rationale: Option[String],
      start: Option[Long],
      wallMs: Option[Long],
      steps: Int,
      toolCalls: Int,
      failedCalls: Int,
      llmCalls: Int,
      inputTokens: Option[Long],
      outputTokens: Option[Long],
      cachedTokens: Option[Long],
      costUsd: Option[Double],
  ) derives Schema

  final case class Total(kind: Kind, count: Int, ms: Long, inputTokens: Long, outputTokens: Long) derives Schema

  // What the file's page loads: the trajectories, every entry's row, the
  // totals, and what in the file looked like a trajectory but isn't valid ATIF.
  final case class Summary(trajectories: List[TrajectorySummary], entries: Vector[Entry], totals: List[Total], problems: List[String])
      derives Schema

  final case class Index(summary: Summary, details: Vector[Detail])

  def of(text: String): Index =
    text.fromJson[Json] match
      case Left(error) => Index(Summary(Nil, Vector.empty, Nil, List(s"not JSON: $error")), Vector.empty)
      case Right(json) =>
        val found = candidates(json, "")
        val decoded = found.map((path, obj) => path -> AtifJson.fromJson[Trajectory](obj))
        val problems = decoded.collect { case (path, Left(error)) => s"${label(path)}: $error" }
        val docs = decoded.collect { case (path, Right(t)) => (label(path), t) }
          .foldLeft(Vector.empty[Doc])((acc, labelled) => acc ++ flatten(labelled._2, labelled._1, None, acc.size))
        val built = docs.foldLeft((Vector.empty[Detail], List.empty[TrajectorySummary])) { case ((details, summaries), doc) =>
          val rows = entries(doc, details.size)
          (details ++ rows, summaries :+ summarize(doc, rows.map(_.entry)))
        }
        val entriesAll = built._1.map(_.entry)
        Index(Summary(built._2, entriesAll, totals(entriesAll), problems), built._1)

  // Where a file holds trajectories: every object with an ATIF `schema_version`.
  // The file's shape is anyone's, so it's walked as JSON.
  private def candidates(json: Json, path: String): List[(String, Json.Obj)] = json match
    case obj: Json.Obj if obj.get("schema_version").flatMap(_.asString).exists(_.startsWith("ATIF-")) => List(path -> obj)
    case obj: Json.Obj => obj.fields.toList.flatMap((key, value) => candidates(value, if path.isEmpty then key else s"$path.$key"))
    case arr: Json.Arr => arr.elements.toList.zipWithIndex.flatMap((value, i) => candidates(value, s"$path[$i]"))
    case _             => Nil

  private def label(path: String): String = if path.isEmpty then "trajectory" else path

  private final case class Doc(id: Int, label: String, parent: Option[Int], trajectory: Trajectory)

  private def flatten(t: Trajectory, label: String, parent: Option[Int], next: Int): Vector[Doc] =
    val outcome = outcomeOf(t)
    val named = outcome.fold(label)(o => s"${o.arm} · ${o.modelId} · sample ${o.sample}${o.attempt.fold("")(a => s" attempt $a")}")
    t.subagentTrajectories.foldLeft(Vector(Doc(next, named, parent, t))) { (docs, sub) =>
      docs ++ flatten(sub, s"$named › ${sub.trajectoryId.fold("subagent")(_.value)}", Some(next), next + docs.size)
    }

  // zio-evals' own `extra` fields (`atif.Extra`). Another producer's `extra` may
  // use these names for other things; what doesn't read as ours is shown, not used.
  private def extra[A](obj: Option[Json.Obj], none: A)(using Schema[A]): A =
    obj.flatMap(o => Extra.read[A](Some(o)).toOption).getOrElse(none)

  private def stepExtra(obj: Option[Json.Obj]): Extra.Step = extra(obj, Extra.Step())
  private def callExtra(obj: Option[Json.Obj]): Extra.ToolCall = extra(obj, Extra.ToolCall())
  private def resultExtra(obj: Option[Json.Obj]): Extra.Result = extra(obj, Extra.Result())
  private def metricsExtra(obj: Option[Json.Obj]): Extra.Metrics = extra(obj, Extra.Metrics())

  private def outcomeOf(t: Trajectory): Option[TrajectoryFiles.EvalOutcome] =
    t.extra.flatMap(o => AtifJson.fromObj[TrajectoryFiles.RootExtra](o).toOption).map(_.zioEvals)

  // Epoch ms of a timestamp; a local one (no offset, as OpenHands writes) is taken as UTC.
  private def epochMs(timestamp: String): Option[Long] =
    Try(OffsetDateTime.parse(timestamp).toInstant.toEpochMilli)
      .orElse(Try(LocalDateTime.parse(timestamp).toInstant(ZoneOffset.UTC).toEpochMilli))
      .toOption

  private def text(content: Content): String = content.asText

  private def cut(text: String): String =
    val flat = text.replace('\n', ' ')
    if flat.length <= 220 then flat else flat.take(220) + "…"

  private def json[A: Schema](label: String, a: A): Option[Part] =
    AtifJson.toJson(a).toOption.map(j => Part(label, json = Some(j)))

  private def textPart(label: String, value: String): Part =
    value.fromJson[Json].toOption.filter(j => j.asObject.nonEmpty || j.asArray.nonEmpty)
      .fold(Part(label, text = Some(value)))(j => Part(label, json = Some(j)))

  // When a step's events happened: its own time, and its calls', results', message's, LLM call's and exchanges' when
  // it gives them (an exchange until it ended).
  private def stepTimes(step: Step): List[Long] =
    val own = step.timestamp.flatMap(t => epochMs(t.value)).toList
    val inner = step match
      case agent: Step.Agent =>
        val se = stepExtra(agent.extra)
        (se.messageTimestamp.toList ++ agent.toolCalls.flatMap(c => callExtra(c.extra).timestamp) ++
          agent.metrics.flatMap(m => metricsExtra(m.extra).timestamp) ++
          agent.observation.toList.flatMap(_.results.toList.flatMap(r => resultExtra(r.extra).timestamp)))
          .map(_.value).flatMap(epochMs) ++
          se.exchanges.flatMap(e => e.timestamp.flatMap(t => epochMs(t.value)).map(_ + e.durationMs.getOrElse(0L)))
      case _: Step.System | _: Step.User => Nil
    own ++ inner

  private def entries(doc: Doc, first: Int): Vector[Detail] =
    val steps = doc.trajectory.steps.toVector
    val ends = steps.map(stepTimes(_).maxOption)
    steps.zipWithIndex.foldLeft(Vector.empty[Detail]) { case (acc, (step, s)) =>
      val previousEnd = ends.take(s).flatten.lastOption
      val spanStart = previousEnd.orElse(step.timestamp.flatMap(t => epochMs(t.value)))
      val span = spanStart.zip(ends(s)).map((a, b) => (a, (b - a).max(0)))
      acc ++ stepDetails(doc.id, step, span, first + acc.size)
    }

  private def stepDetails(trajectory: Int, step: Step, span: Option[(Long, Long)], i: Int): Vector[Detail] =
    def entry(i: Int, kind: Kind, title: String, summary: String, start: Option[Long], ms: Option[Long],
        in: Option[Long] = None, out: Option[Long] = None) =
      Entry(i, trajectory, step.stepId, kind, title, start, ms, in, out, cut(summary))
    val stepJson = json("step (ATIF)", step).toList
    val start = span.map(_._1)
    val ms = span.map(_._2)
    step match
      case user: Step.User =>
        Vector(Detail(entry(i, Kind.Prompt, "prompt", text(user.message), user.timestamp.flatMap(t => epochMs(t.value)), None),
          Part("message", text = Some(text(user.message))) :: stepJson))
      case system: Step.System =>
        Vector(Detail(entry(i, Kind.System, "system", text(system.message), start, ms),
          Part("message", text = Some(text(system.message))) :: system.observation.flatMap(json("observation", _)).toList ++ stepJson))
      case agent: Step.Agent =>
        val message = text(agent.message)
        val summary = Option.when(message.nonEmpty)(message).orElse(agent.reasoningContent.map(r => s"(thinking) $r"))
          .getOrElse(agent.toolCalls.map(_.functionName).mkString("calls ", ", ", ""))
        val title = agent.modelName.fold("agent")(m => s"agent $m")
        val stepDetail = Detail(
          entry(i, Kind.Agent, title, summary, start, ms, agent.metrics.flatMap(_.promptTokens), agent.metrics.flatMap(_.completionTokens)),
          Option.when(message.nonEmpty)(Part("message", text = Some(message))).toList ++
            agent.reasoningContent.map(r => Part("reasoning", text = Some(r))) ++ agent.metrics.flatMap(json("metrics", _)) ++ stepJson,
        )
        val stepStart = agent.timestamp.flatMap(t => epochMs(t.value))
        // each exchange with a model that made the step, whole (`Extra.Exchange`)
        val exchanges = stepExtra(agent.extra).exchanges.zipWithIndex.map { (e, x) =>
          val failed = e.error.nonEmpty
          Detail(
            entry(i + 1 + x, if failed then Kind.ExchangeFailed else Kind.Exchange, s"${e.kind} ${e.model}",
              e.error.orElse(e.response.map(_.toJson)).getOrElse(e.request.toJson),
              e.timestamp.flatMap(t => epochMs(t.value)), e.durationMs, e.inputTokens, e.outputTokens),
            Part("request", json = Some(e.request)) :: e.response.map(r => Part("response", json = Some(r))).toList ++
              e.error.map(err => Part("error", text = Some(err))),
          )
        }
        val first = i + 1 + exchanges.size
        val callTimes = agent.toolCalls.map(c => c.id -> callExtra(c.extra).timestamp.flatMap(t => epochMs(t.value)).orElse(stepStart)).toMap
        val calls = agent.toolCalls.zipWithIndex.map { (call, c) =>
          Detail(
            entry(first + c, Kind.ToolCall, call.functionName, call.arguments.toJson, callTimes.get(call.id).flatten, None),
            Part("arguments", json = Some(call.arguments)) :: call.extra.map(e => Part("extra", json = Some(e))).toList,
          )
        }
        val names = agent.toolCalls.map(c => c.id -> c.functionName).toMap
        val results = agent.observation.toList.flatMap(_.results.toList).zipWithIndex.map { (result, r) =>
          val known = resultExtra(result.extra)
          val name = result.sourceCallId.flatMap(names.get).orElse(known.toolName).getOrElse("result")
          val failed = known.isError.contains(true)
          val at = known.timestamp.flatMap(t => epochMs(t.value)).orElse(stepStart)
          val from = result.sourceCallId.flatMap(callTimes.get).flatten
          val content = result.content.fold("")(text)
          Detail(
            entry(first + calls.size + r, if failed then Kind.ToolFailed else Kind.ToolResult,
              s"$name ${if failed then "failed" else "returned"}", content, from.orElse(at), from.zip(at).map((a, b) => (b - a).max(0))),
            textPart("content", content) :: result.extra.map(e => Part("extra", json = Some(e))).toList ++
              Option.when(result.subagentTrajectoryRefs.nonEmpty)(result).flatMap(json("result (ATIF)", _)),
          )
        }
        stepDetail +: (exchanges.toVector ++ calls ++ results)

  private def summarize(doc: Doc, rows: Vector[Entry]): TrajectorySummary =
    val t = doc.trajectory
    val outcome = outcomeOf(t)
    val metrics = t.steps.toList.collect { case a: Step.Agent => a.metrics }.flatten
    def sum(f: Metrics => Option[Long]) = Option.when(metrics.exists(f(_).nonEmpty))(metrics.flatMap(f).sum)
    val starts = rows.flatMap(_.start)
    val ends = rows.flatMap(e => e.start.map(_ + e.ms.getOrElse(0L)))
    TrajectorySummary(
      id = doc.id,
      label = doc.label,
      parent = doc.parent,
      agent = s"${t.agent.name} ${t.agent.version}",
      model = t.agent.modelName,
      prompt = t.steps.toList.collectFirst { case u: Step.User => text(u.message) }.getOrElse(""),
      outcome = outcome.flatMap(o => o.verdict.map(verdictName).orElse(o.passed.map(p => if p then "passed" else "failed"))),
      rationale = outcome.flatMap(_.rationale).filter(_.nonEmpty),
      start = starts.minOption,
      wallMs = starts.minOption.zip(ends.maxOption).map((a, b) => b - a),
      steps = t.steps.length,
      toolCalls = rows.count(_.kind == Kind.ToolCall),
      failedCalls = rows.count(_.kind == Kind.ToolFailed),
      llmCalls = t.steps.toList.collect { case a: Step.Agent => a.llmCallCount.getOrElse(if a.metrics.nonEmpty then 1 else 0) }.sum,
      inputTokens = t.finalMetrics.flatMap(_.totalPromptTokens).orElse(sum(_.promptTokens)),
      outputTokens = t.finalMetrics.flatMap(_.totalCompletionTokens).orElse(sum(_.completionTokens)),
      cachedTokens = t.finalMetrics.flatMap(_.totalCachedTokens).orElse(sum(_.cachedTokens)),
      costUsd = t.finalMetrics.flatMap(_.totalCostUsd),
    )

  private def verdictName(verdict: EvalVerdict): String = verdict match
    case EvalVerdict.Pass  => "pass"
    case EvalVerdict.Fail  => "fail"
    case EvalVerdict.Error => "error"

  private def totals(entries: Vector[Entry]): List[Total] =
    Kind.values.toList.flatMap { k =>
      val of = entries.filter(_.kind == k)
      Option.when(of.nonEmpty)(Total(k, of.size, of.flatMap(_.ms).sum, of.flatMap(_.inputTokens).sum, of.flatMap(_.outputTokens).sum))
    }
