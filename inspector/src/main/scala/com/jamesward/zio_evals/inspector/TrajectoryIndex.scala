package com.jamesward.zio_evals.inspector

import zio.json.*
import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import com.jamesward.zio_evals.{ EvalVerdict, TrajectoryFiles, TranscriptTrajectory }
import com.jamesward.zio_evals.atif.*
import com.jamesward.zio_evals.atif.AtifJson.given

// A file's ATIF trajectories as the inspector shows them: each trajectory
// summarized, and every step, tool call and tool result as an entry, with when
// it ran, how long it took and the tokens it used. A file is an ATIF v2
// trajectories document, an ATIF v1 trajectory (upgraded to v2), or any JSON
// holding them: an `EvalTranscript` (its samples' `trajectory`), a
// `WorkspaceSampleResult`. Pure: built from the file's text.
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
    val (documents, problems) = found(text)
    val docs = documents.foldLeft(Vector.empty[Doc])((acc, labelled) => acc ++ docsOf(labelled._1, labelled._2, acc.size))
    val built = docs.foldLeft((Vector.empty[Detail], List.empty[TrajectorySummary])) { case ((details, summaries), doc) =>
      val rows = entries(doc, details.size)
      (details ++ rows, summaries :+ summarize(doc, rows.map(_.entry)))
    }
    val entriesAll = built._1.map(_.entry)
    Index(Summary(built._2, entriesAll, totals(entriesAll), problems), built._1)

  // The file's trajectories documents (by where they are in it), and what isn't valid ATIF.
  private def found(text: String): (List[(String, TrajectoriesDocument)], List[String]) =
    text.linesIterator.find(!_.isBlank).flatMap(_.fromJson[Json.Obj].toOption) match
      // line 1 a record: an ATIF v2 document
      case Some(first) if first.fields.exists(_._1 == "type") =>
        read("document", Atif.read(text))
      case _ =>
        text.fromJson[Json] match
          case Left(error) => (Nil, List(s"not JSON: $error"))
          case Right(json) =>
            val all = candidates(json, "").map { (path, candidate) =>
              val name = label(path)
              candidate match
                case v1: Json.Obj => read(name, Atif.readAny(v1.toJson, TrajectoryId.from(name).toOption))
                case records      => read(name, TranscriptTrajectory.fromJson(records).map(t => TrajectoriesDocument(List(t))))
            }
            (all.flatMap(_._1), all.flatMap(_._2))

  private def read(name: String, checked: Checked[AtifDocument]): (List[(String, TrajectoriesDocument)], List[String]) =
    checked.result match
      case Right(d: TrajectoriesDocument) => (List(name -> d), Nil)
      case Right(_: EventsDocument)       => (Nil, List(s"$name: an events document (the inspector shows trajectories documents)"))
      case Left(violations)               => (Nil, violations.toList.map(v => s"$name: ${v.render}"))

  private def read(name: String, document: Either[String, TrajectoriesDocument]): (List[(String, TrajectoriesDocument)], List[String]) =
    document.fold(e => (Nil, List(s"$name: $e")), d => (List(name -> d), Nil))

  // Where a file holds trajectories: an object with an ATIF v1 `schema_version`, or an
  // array of ATIF v2 records (line 1 a meta record). The file's shape is anyone's, so it's walked as JSON.
  private def candidates(json: Json, path: String): List[(String, Json)] = json match
    case obj: Json.Obj if obj.get("schema_version").flatMap(_.asString).exists(_.startsWith("ATIF-v1")) => List(path -> obj)
    case obj: Json.Obj => obj.fields.toList.flatMap((key, value) => candidates(value, if path.isEmpty then key else s"$path.$key"))
    case arr: Json.Arr if arr.elements.headOption.flatMap(_.asObject).flatMap(_.get("type")).flatMap(_.asString).contains("meta") =>
      List(path -> arr)
    case arr: Json.Arr => arr.elements.toList.zipWithIndex.flatMap((value, i) => candidates(value, s"$path[$i]"))
    case _             => Nil

  private def label(path: String): String = if path.isEmpty then "trajectory" else path

  private final case class Doc(id: Int, label: String, parent: Option[Int], trajectory: TrajectoryEntry)

  // A document's trajectories, each a child of its parent's when its parent is in the document.
  private def docsOf(label: String, document: TrajectoriesDocument, next: Int): Vector[Doc] =
    val ids = document.trajectories.zipWithIndex.map((t, i) => t.id -> (next + i)).toMap
    val parents = document.trajectories.map(t => t.id -> t.trajectory.parentTrajectoryId.flatMap(ids.get)).toMap
    // one root is the document's label; its children (and several roots) are named by their ids
    val single = parents.values.count(_.isEmpty) == 1
    document.trajectories.zipWithIndex.toVector.map { (t, i) =>
      val parent = parents.get(t.id).flatten
      val outcome = outcomeOf(t)
      val named = outcome.fold(if single && parent.isEmpty then label else s"$label › ${t.id.value}")(o =>
        s"${o.arm} · ${o.modelId} · sample ${o.sample}${o.attempt.fold("")(a => s" attempt $a")}"
      )
      Doc(next + i, named, parent, t)
    }

  // zio-evals' own extensions (`atif.Extra`). What doesn't read as ours is shown, not used.
  private def ours[A](extensions: Option[Extensions], none: A)(using Schema[A]): A =
    Extra.read[A](extensions).getOrElse(none)

  private def outcomeOf(t: TrajectoryEntry): Option[TrajectoryFiles.EvalOutcome] =
    TrajectoryFiles.outcome(t).toOption.flatten

  private def epochMs(t: Timestamp): Long = t.toInstant.toEpochMilli

  private def text(parts: List[ContentPart]): String = parts.map {
    case OutputPart.Text(text, _, _)      => text
    case OutputPart.Reasoning(r, _, _)    => r.text.fold("(reasoning)")(t => s"(reasoning) $t")
    case OutputPart.Data(data, _, _)      => data.toJson
    case OutputPart.Media(kind, s, _, _)  => s"[${kind.toString.toLowerCase} ${s.location.uriOption.fold("")(_.value)}]"
    case m: ActionMarker                  => s"[action ${m.actionId.value}]"
  }.mkString("\n")

  private def messageOf(step: Step): String =
    text(step.content.filter {
      case _: OutputPart.Text | _: OutputPart.Data | _: OutputPart.Media => true
      case _: OutputPart.Reasoning | _: ActionMarker                     => false
    })

  private def reasoningOf(step: Step): Option[String] =
    Option(step.content.collect { case OutputPart.Reasoning(r, _, _) => r.text }.flatten).filter(_.nonEmpty).map(_.mkString("\n"))

  private def cut(text: String): String =
    val flat = text.replace('\n', ' ')
    if flat.length <= 220 then flat else flat.take(220) + "…"

  private def json[A: Schema](label: String, a: A): Option[Part] =
    AtifJson.toJson(a).toOption.map(j => Part(label, json = Some(j)))

  private def textPart(label: String, value: String): Part =
    value.fromJson[Json].toOption.filter(j => j.asObject.nonEmpty || j.asArray.nonEmpty)
      .fold(Part(label, text = Some(value)))(j => Part(label, json = Some(j)))

  // A step's actions as calls (in the order its content invoked them) and results (in the order the actions are listed).
  private def called(step: Step): List[Action] =
    val markers = step.content.collect { case m: ActionMarker => m.actionId }
    val invoked = markers.flatMap(step.action)
    invoked ++ step.actions.filterNot(a => markers.contains(a.actionId) || ours(a.extensions, Extra.Action()).uncalled.contains(true))

  // When a step's events happened: its own times, its actions', and its exchanges' (an exchange until it ended).
  private def stepTimes(step: Step): List[Long] =
    (step.startTime.toList ++ step.endTime ++ step.actions.flatMap(a => a.startTime.toList ++ a.endTime)).map(epochMs) ++
      ours(step.extensions, Extra.Step()).exchanges.flatMap(e => e.timestamp.map(epochMs).map(_ + e.durationMs.getOrElse(0L)))

  private def entries(doc: Doc, first: Int): Vector[Detail] =
    val steps = doc.trajectory.steps.toVector
    val ends = steps.map(stepTimes(_).maxOption)
    steps.zipWithIndex.foldLeft(Vector.empty[Detail]) { case (acc, (step, s)) =>
      val previousEnd = ends.take(s).flatten.lastOption
      val spanStart = previousEnd.orElse(step.startTime.map(epochMs))
      val span = spanStart.zip(ends(s)).map((a, b) => (a, (b - a).max(0)))
      acc ++ stepDetails(doc.id, step, span, first + acc.size)
    }

  private def stepDetails(trajectory: Int, step: Step, span: Option[(Long, Long)], i: Int): Vector[Detail] =
    def entry(i: Int, kind: Kind, title: String, summary: String, start: Option[Long], ms: Option[Long],
        in: Option[Long] = None, out: Option[Long] = None) =
      Entry(i, trajectory, step.stepId.value, kind, title, start, ms, in, out, cut(summary))
    val stepJson = json("step (ATIF)", step).toList
    val start = span.map(_._1)
    val ms = span.map(_._2)
    val message = messageOf(step)
    step.source match
      case StepSource.User =>
        Vector(Detail(entry(i, Kind.Prompt, "prompt", message, step.startTime.map(epochMs), None),
          Part("message", text = Some(message)) :: stepJson))
      case StepSource.System =>
        val summary = if message.nonEmpty then message else step.compaction.flatMap(_.summary).getOrElse("")
        Vector(Detail(entry(i, Kind.System, "system", summary, start, ms),
          Part("message", text = Some(message)) :: step.compaction.flatMap(json("compaction", _)).toList ++ stepJson))
      case StepSource.Agent =>
        val calls = called(step)
        val reasoning = reasoningOf(step)
        val summary = Option.when(message.nonEmpty)(message).orElse(reasoning.map(r => s"(thinking) $r"))
          .getOrElse(calls.map(_.name.value).mkString("calls ", ", ", ""))
        val model = step.model.flatMap(_.name)
        val stepDetail = Detail(
          entry(i, Kind.Agent, model.fold("agent")(m => s"agent $m"), summary, start, ms,
            step.metrics.flatMap(_.inputTokens).map(_.value), step.metrics.flatMap(_.outputTokens).map(_.value)),
          Option.when(message.nonEmpty)(Part("message", text = Some(message))).toList ++
            reasoning.map(r => Part("reasoning", text = Some(r))) ++ step.metrics.flatMap(json("metrics", _)) ++ stepJson,
        )
        val stepStart = step.startTime.map(epochMs)
        // each exchange with a model that made the step, whole (`Extra.Exchange`)
        val exchanges = ours(step.extensions, Extra.Step()).exchanges.zipWithIndex.map { (e, x) =>
          val failed = e.error.nonEmpty
          Detail(
            entry(i + 1 + x, if failed then Kind.ExchangeFailed else Kind.Exchange, s"${e.kind} ${e.model}",
              e.error.orElse(e.response.map(_.toJson)).getOrElse(e.request.toJson),
              e.timestamp.map(epochMs), e.durationMs, e.inputTokens, e.outputTokens),
            Part("request", json = Some(e.request)) :: e.response.map(r => Part("response", json = Some(r))).toList ++
              e.error.map(err => Part("error", text = Some(err))),
          )
        }
        val first = i + 1 + exchanges.size
        def callTime(a: Action) = a.startTime.map(epochMs).orElse(stepStart)
        val callDetails = calls.zipWithIndex.map { (call, c) =>
          val input = ours(call.extensions, Extra.Action()).rawInput.getOrElse(call.arguments.getOrElse(Json.Obj()).toJson)
          Detail(
            entry(first + c, Kind.ToolCall, call.name.value, input, callTime(call), None),
            call.arguments.map(a => Part("arguments", json = Some(a))).toList ++ call.canonical.flatMap(json("canonical", _)) ++
              call.extensions.flatMap(json("extensions", _)),
          )
        }
        val results = step.actions.filter(_.output.nonEmpty).zipWithIndex.map { (action, r) =>
          val failed = action.errored.contains(true) || action.error.isDefined
          val uncalled = ours(action.extensions, Extra.Action()).uncalled.contains(true)
          val from = Option.when(!uncalled)(callTime(action)).flatten
          val at = action.endTime.map(epochMs).orElse(stepStart)
          val content = text(action.output)
          Detail(
            entry(first + callDetails.size + r, if failed then Kind.ToolFailed else Kind.ToolResult,
              s"${action.name.value} ${if failed then "failed" else "returned"}", content, from.orElse(at),
              from.zip(at).map((a, b) => (b - a).max(0))),
            textPart("content", content) :: action.error.flatMap(json("error", _)).toList ++ json("action (ATIF)", action),
          )
        }
        stepDetail +: (exchanges.toVector ++ callDetails ++ results)

  private def summarize(doc: Doc, rows: Vector[Entry]): TrajectorySummary =
    val t = doc.trajectory.trajectory
    val outcome = outcomeOf(doc.trajectory)
    val steps = doc.trajectory.steps
    val metrics = steps.flatMap(_.metrics) ++ steps.flatMap(_.actions.flatMap(_.metrics))
    def sum(f: StepMetrics => Option[Tokens]) = Option.when(metrics.exists(f(_).nonEmpty))(metrics.flatMap(f).map(_.value).sum)
    def total(f: FinalMetrics => Option[Tokens]) = t.finalMetrics.flatMap(f).map(_.value)
    val starts = rows.flatMap(_.start)
    val ends = rows.flatMap(e => e.start.map(_ + e.ms.getOrElse(0L)))
    TrajectorySummary(
      id = doc.id,
      label = doc.label,
      parent = doc.parent,
      agent = (t.agent.name.value :: t.agent.version.toList).mkString(" "),
      model = t.agent.model.flatMap(_.name),
      prompt = steps.find(_.source == StepSource.User).fold("")(messageOf),
      outcome = outcome.flatMap(o => o.verdict.map(verdictName).orElse(o.passed.map(p => if p then "passed" else "failed"))),
      rationale = outcome.flatMap(_.rationale).filter(_.nonEmpty),
      start = starts.minOption,
      wallMs = starts.minOption.zip(ends.maxOption).map((a, b) => b - a),
      steps = steps.length,
      toolCalls = rows.count(_.kind == Kind.ToolCall),
      failedCalls = rows.count(_.kind == Kind.ToolFailed),
      llmCalls = metrics.size,
      inputTokens = total(_.totalInputTokens).orElse(sum(_.inputTokens)),
      outputTokens = total(_.totalOutputTokens).orElse(sum(_.outputTokens)),
      cachedTokens = total(_.totalCacheReadTokens).orElse(sum(_.cacheReadTokens)),
      costUsd = t.finalMetrics.flatMap(_.totalCostUsd).map(_.value),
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
