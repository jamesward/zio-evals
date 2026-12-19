package com.jamesward.zio_evals.atif

import zio.json.*
import zio.json.ast.Json
import zio.test.*
import com.jamesward.zio_evals.atif.v1.{ V1, V1Spec }

object AtifSpec extends ZIOSpecDefault:

  // SPEC.md's paired example (Overview): one run as an events document and as the trajectories document it consolidates to.
  private val events =
    """{"type":"meta","meta":{"schema_version":"ATIF-v2.0","document_type":"events","create_time":"2026-10-30T18:00:00Z"}}
      |{"type":"event","trajectory_id":"traj-1","event":{"event_id":"ev-0","timestamp":"2026-10-30T18:00:00Z","trajectory":{"agent":{"name":"my-agent","model":{"name":"claude-sonnet-4-5"}}}}}
      |{"type":"event","trajectory_id":"traj-1","event":{"event_id":"ev-1","timestamp":"2026-10-30T18:00:01Z","step":{"source":"user","content":[{"text":"Check git status and recent commits."}]}}}
      |{"type":"event","trajectory_id":"traj-1","event":{"event_id":"ev-2","timestamp":"2026-10-30T18:00:02Z","response_id":"msg_1","step":{"source":"agent","content":[{"text":"Checking both now."},{"action_id":"call_1"},{"action_id":"call_2"}],"actions":[{"action_id":"call_1","name":"Bash","arguments":{"command":"git status -s"},"canonical":{"shell_command":{"command":"git status -s"}}},{"action_id":"call_2","name":"Bash","arguments":{"command":"git log -n 2 --oneline"},"canonical":{"shell_command":{"command":"git log -n 2 --oneline"}}}],"stop_reason":"tools"}}}
      |{"type":"event","trajectory_id":"traj-1","event":{"event_id":"ev-3","timestamp":"2026-10-30T18:00:03Z","action":{"action_id":"call_2","output":[{"text":"a1b2c3d Fix auth retry"}],"canonical":{"shell_command":{"exit_code":0}}}}}
      |{"type":"event","trajectory_id":"traj-1","event":{"event_id":"ev-4","timestamp":"2026-10-30T18:00:04Z","action":{"action_id":"call_1","output":[{"text":"M src/auth.py"}],"canonical":{"shell_command":{"exit_code":0}}}}}
      |{"type":"event","trajectory_id":"traj-1","event":{"event_id":"ev-5","timestamp":"2026-10-30T18:00:05Z","response_id":"msg_2","step":{"source":"agent","content":[{"text":"src/auth.py has uncommitted changes since a1b2c3d."}],"stop_reason":"completed"}}}
      |""".stripMargin

  private val trajectories =
    """{"type":"meta","meta":{"schema_version":"ATIF-v2.0","document_type":"trajectories","create_time":"2026-10-30T18:00:06Z"}}
      |{"type":"trajectory","trajectory_id":"traj-1","trajectory":{"agent":{"name":"my-agent","model":{"name":"claude-sonnet-4-5"}},"status":"completed","step_count":3,"first_step_id":1,"start_time":"2026-10-30T18:00:01Z","end_time":"2026-10-30T18:00:05Z"}}
      |{"type":"step","trajectory_id":"traj-1","step":{"step_id":1,"event_ids":["ev-1"],"source":"user","start_time":"2026-10-30T18:00:01Z","end_time":"2026-10-30T18:00:01Z","content":[{"type":"text","text":"Check git status and recent commits."}]}}
      |{"type":"step","trajectory_id":"traj-1","step":{"step_id":2,"event_ids":["ev-2"],"source":"agent","start_time":"2026-10-30T18:00:02Z","end_time":"2026-10-30T18:00:04Z","content":[{"type":"text","text":"Checking both now."},{"type":"action","action_id":"call_1"},{"type":"action","action_id":"call_2"}],"actions":[{"action_id":"call_1","event_ids":["ev-2","ev-4"],"name":"Bash","arguments":{"command":"git status -s"},"output":[{"type":"text","text":"M src/auth.py"}],"end_time":"2026-10-30T18:00:04Z","canonical":{"type":"shell_command","shell_command":{"command":"git status -s","exit_code":0}}},{"action_id":"call_2","event_ids":["ev-2","ev-3"],"name":"Bash","arguments":{"command":"git log -n 2 --oneline"},"output":[{"type":"text","text":"a1b2c3d Fix auth retry"}],"end_time":"2026-10-30T18:00:03Z","canonical":{"type":"shell_command","shell_command":{"command":"git log -n 2 --oneline","exit_code":0}}}],"stop_reason":"tools"}}
      |{"type":"step","trajectory_id":"traj-1","step":{"step_id":3,"event_ids":["ev-5"],"source":"agent","start_time":"2026-10-30T18:00:05Z","end_time":"2026-10-30T18:00:05Z","content":[{"type":"text","text":"src/auth.py has uncommitted changes since a1b2c3d."}],"stop_reason":"completed"}}
      |""".stripMargin

  private def lines(document: String) = document.linesIterator.toVector

  // The document with line `n` (1-based) replaced.
  private def withLine(document: String, n: Int, line: String) = lines(document).updated(n - 1, line).mkString("\n")

  private def trajectoriesOf(checked: Checked[AtifDocument]): Option[TrajectoriesDocument] =
    checked.result.toOption.collect { case d: TrajectoriesDocument => d }

  private def eventsOf(checked: Checked[AtifDocument]): Option[EventsDocument] =
    checked.result.toOption.collect { case d: EventsDocument => d }

  private def errors[A](checked: Checked[A]): List[String] = checked.result.left.toOption.toList.flatMap(_.toList.map(_.render))

  def spec = suite("ATIF v2")(
    test("reads a trajectories document into the typed model") {
      val read = Atif.read(trajectories)
      val doc = read.result.toOption.collect { case d: TrajectoriesDocument => d }
      val step2 = doc.flatMap(_.trajectories.head.steps.lift(1))
      assertTrue(
        read.warnings == Nil,
        doc.map(_.trajectories.map(t => (t.id.value, t.steps.map(_.stepId.value)))).contains(List("traj-1" -> List(1, 2, 3))),
        step2.map(_.content.collect { case m: ActionMarker => m.actionId.value }).contains(List("call_1", "call_2")),
        step2.flatMap(_.action(ActionId("call_1"))).flatMap(_.canonical).map(_.target).contains(
          CanonicalTarget.Semantic(CanonicalShellCommand(command = "git status -s", exitCode = Some(0)))
        ),
        step2.flatMap(_.stopReason).contains(StopReason.Tools),
      )
    },
    test("writes what it reads, one record a line, without nulls") {
      val read = trajectoriesOf(Atif.read(trajectories))
      val written = read.map(Atif.encode)
      assertTrue(
        read.isDefined,
        written.flatMap(w => trajectoriesOf(Atif.read(w))) == read,
        written.exists(w => !w.contains("null") && lines(w).size == lines(trajectories).size),
      )
    },
    test("reads an events document, and writes it back the same") {
      val read = eventsOf(Atif.read(events))
      assertTrue(
        read.map(_.records.size).contains(6),
        read.flatMap(d => eventsOf(Atif.read(Atif.encode(d)))) == read,
      )
    },
    test("checks each record against the schema") {
      assertTrue(
        // a consolidated content part carries its type
        errors(Atif.read(withLine(trajectories, 3, lines(trajectories)(2).replace("""{"type":"text","text"""", """{"text"""))))
          .exists(_.startsWith("/3:")),
        // integers are JSON numbers, and token counts aren't negative
        errors(Atif.read(trajectories.replace(""""step_count":3""", """"step_count":"3""""))).nonEmpty,
        errors(Atif.read(trajectories.replace(""""step_id":1,""", """"step_id":0,"""))).nonEmpty,
        // timestamps are RFC 3339, with an offset
        errors(Atif.read(trajectories.replace("2026-10-30T18:00:06Z", "2026-10-30T18:00:06"))).exists(_.startsWith("/1:")),
        // a field the schema doesn't define
        errors(Atif.read(trajectories.replace(""""status":"completed"""", """"status":"completed","colour":"red""""))).nonEmpty,
      )
    },
    test("checks the rules across records") {
      val step2 = lines(trajectories)(3)
      assertTrue(
        // an action marker names an action of its step
        errors(Atif.read(trajectories.replace("""{"type":"action","action_id":"call_2"}""", """{"type":"action","action_id":"call_9"}""")))
          .exists(_.contains("no action 'call_9'")),
        // steps are contiguous from first_step_id, and step_count counts them
        errors(Atif.read(lines(trajectories).patch(3, Nil, 1).mkString("\n"))).exists(_.contains("expected step_id 2, found 3")),
        // a trajectory's steps follow its record
        errors(Atif.read((lines(trajectories).take(1) ++ List(step2) ++ lines(trajectories).drop(1)).mkString("\n")))
          .exists(_.contains("comes before its trajectory record")),
        // line 1 is the meta record
        errors(Atif.read(lines(trajectories).drop(1).mkString("\n"))) == List("/1: line 1 must be a meta record"),
        errors(Atif.read("")) == List("the document is empty"),
      )
    },
    test("an events document's markers resolve in the logical step its events fold into") {
      // msg_2 is a new step: call_1 is declared by msg_1's
      val elsewhere = events.replace(
        """"content":[{"text":"src/auth.py has uncommitted changes since a1b2c3d."}]""",
        """"content":[{"text":"src/auth.py has uncommitted changes since a1b2c3d."},{"action_id":"call_1"}]""",
      )
      assertTrue(errors(Atif.read(elsewhere)).exists(_.contains("no action 'call_1' in this step")))
    },
    test("warnings don't make a document invalid") {
      val inverted = trajectories.replace(
        """"start_time":"2026-10-30T18:00:01Z","end_time":"2026-10-30T18:00:05Z"""",
        """"start_time":"2026-10-30T18:00:06Z","end_time":"2026-10-30T18:00:05Z"""",
      )
      val repeated = events + lines(events)(2) + "\n"
      assertTrue(
        Atif.read(inverted).result.isRight,
        Atif.read(inverted).warnings.map(_.render) == List("/2/trajectory: start_time is after end_time"),
        Atif.read(repeated).result.isRight,
        Atif.read(repeated).warnings.map(_.render) == List("/8/event/event_id: event_id 'ev-1' is repeated (deduplicated)"),
      )
    },
    suite("upgrading ATIF v1")(
      test("a v1 trajectory is read as a v2 trajectories document") {
        val upgraded = Atif.decode(V1Spec.golden)
        val root = upgraded.toOption.flatMap(_.trajectories.headOption)
        val step2 = root.flatMap(_.steps.lift(1))
        assertTrue(
          upgraded.map(_.trajectories.map(_.id.value)) == Right(List("025B810F-B3A2-4C67-93C0-FE7A142A947A", "quote-lookup")),
          upgraded.map(_.sessions.map(_.id.value)) == Right(List("025B810F-B3A2-4C67-93C0-FE7A142A947A")),
          root.map(_.trajectory.agent.tools.map(t => (t.name.value, t.inputSchema.isDefined))).contains(List("financial_search" -> true)),
          root.flatMap(_.trajectory.finalMetrics).map(m => (m.totalInputTokens, m.totalCacheReadTokens)) ==
            Some((Tokens.from(1120).toOption, Tokens.from(200).toOption)),
          // reasoning first, then the message, then a marker for each tool call
          step2.map(_.content.map {
            case OutputPart.Reasoning(_, _, _) => "reasoning"
            case OutputPart.Text(_, _, _)      => "text"
            case m: ActionMarker               => m.actionId.value
            case other                         => other.toString
          }).contains(List("reasoning", "text", "call_price_1", "call_volume_2")),
          // each call joined with its result; a result with no call is an internal action
          step2.map(_.actions.map(a => (a.actionId.value, a.name.value, a.output))).contains(List(
            ("call_price_1", "financial_search", List(OutputPart.Text("GOOGL is currently trading at $185.35"))),
            ("call_volume_2", "financial_search", List(OutputPart.Text("GOOGL volume: 1.5M shares traded."))),
            ("2-obs-0", "observation", List(OutputPart.Text("delegated"))),
          )),
          step2.flatMap(_.actions.lift(2)).flatMap(_.canonical).map(_.target).contains(
            CanonicalTarget.Semantic(CanonicalSubagent(trajectoryId = Some("quote-lookup")))
          ),
          // a local time is read as UTC; the model and its effort are the step's model
          step2.flatMap(_.startTime).map(_.value).contains("2025-10-11T10:30:02.158090Z"),
          step2.flatMap(_.model).map(m => (m.name, m.reasoningEffort)).contains((Some("gemini-2.5-flash"), Some("medium"))),
          // the subagent is a sibling trajectory, its parent the root
          upgraded.map(_.trajectories(1).trajectory.parentTrajectoryId.map(_.value)) ==
            Right(Some("025B810F-B3A2-4C67-93C0-FE7A142A947A")),
        )
      },
      test("the upgraded document is valid ATIF v2") {
        val upgraded = Atif.decode(V1Spec.golden)
        val reread = upgraded.map(d => Atif.read(Atif.encode(d)))
        assertTrue(upgraded.isRight, reread.map(trajectoriesOf) == upgraded.map(Some(_)), reread.map(_.warnings) == Right(Nil))
      },
      test("what v2 has no field for is kept under com.harborframework.v1") {
        val upgraded = V1.decode(V1Spec.golden).flatMap(V1Upgrade.upgrade(_))
        val root = upgraded.toOption.flatMap(_.trajectories.headOption)
        def compat(extensions: Option[Extensions]) =
          V1Upgrade.CompatNamespace.toOption.flatMap(ns => extensions.flatMap(_.get(ns)))
        val volume = root.flatMap(_.steps.lift(1)).flatMap(_.actions.lift(1))
        assertTrue(
          compat(root.flatMap(_.trajectory.extensions)).exists(_.toJson.contains(""""schema_version":"ATIF-v1.8"""")),
          compat(root.flatMap(_.trajectory.extensions)).exists(_.toJson.contains(""""omitted_trajectory_id":true""")),
          compat(volume.flatMap(_.extensions)).exists(_.toJson.contains(""""tool_call_extra":{"retries":1}""")),
          compat(root.flatMap(_.steps.headOption).flatMap(_.extensions)).isEmpty,
        )
      },
      test("a v1 metric v2 can't hold (a negative cost) is kept under com.harborframework.v1, not a failure") {
        val refund = """{"schema_version": "ATIF-v1.8", "session_id": "s", "agent": {"name": "a", "version": "1"},
                       |"steps": [{"step_id": 1, "source": "agent", "message": "x",
                       |"metrics": {"prompt_tokens": 10, "cached_tokens": 40, "cost_usd": -0.5}}]}""".stripMargin
        val metrics = Atif.decode(refund).toOption.flatMap(_.trajectories.head.steps.head.metrics)
        val compat = V1Upgrade.CompatNamespace.toOption.flatMap(ns => metrics.flatMap(_.extensions).flatMap(_.get(ns)))
        assertTrue(
          metrics.map(m => (m.inputTokens, m.cacheReadTokens, m.costUsd)) == Some((Tokens.from(10).toOption, None, None)),
          compat.exists(_.toJson.contains(""""unpromoted_metrics":{"cached_tokens":40,"cost_usd":-0.5}""")),
        )
      },
      test("a v1 trajectory with neither id needs one given") {
        val anonymous = """{"schema_version": "ATIF-v1.8", "agent": {"name": "a", "version": "1"},
                          |"steps": [{"step_id": 1, "source": "user", "message": "hi"}]}""".stripMargin
        val v1 = V1.decode(anonymous)
        assertTrue(
          v1.flatMap(V1Upgrade.upgrade(_)).isLeft,
          v1.flatMap(V1Upgrade.upgrade(_, Some(TrajectoryId("t")))).map(_.trajectories.map(_.id.value)) == Right(List("t")),
        )
      },
    ),
  )

  private given CanEqual[Json, Json] = CanEqual.derived
