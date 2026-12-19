package com.jamesward.zio_evals.inspector

import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.time.Instant
import zio.*
import zio.http.*
import zio.test.*
import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.atif.{ Atif, TrajectoriesDocument }

object TrajectoryInspectorSpec extends ZIOSpecDefault:
  import TrajectoryFixtures.*

  private def get(routes: Routes[Any, Nothing], path: String, query: (String, String)*): Task[(Int, String, String)] =
    val params = query.map((k, v) => s"$k=${URLEncoder.encode(v, StandardCharsets.UTF_8)}").mkString("&")
    ZIO.scoped:
      for
        url      <- ZIO.fromEither(URL.decode(if params.isEmpty then path else s"$path?$params"))
        response <- routes.runZIO(Request.get(url))
        body     <- response.body.asString
      yield (response.status.code, body, response.header(Header.CacheControl).fold("")(_.renderedValue))

  def spec = suite("trajectory inspector")(
    test("every step, call and result is an entry, with its span, tokens and trajectory") {
      val index = TrajectoryIndex.of(sample.trajectory.map(t => Atif.encode(TrajectoriesDocument(List(t)))).toOption.get)
      val entries = index.summary.entries
      val t = index.summary.trajectories.head
      def kinds = entries.map(_.kind.toString).toList
      val agent = entries.find(_.kind == TrajectoryIndex.Kind.Agent)
      val search = entries.find(_.title == "search returned")
      val start = startedAt.toEpochMilli
      assertTrue(
        // the fetch call after the search's result starts the next step
        kinds == List("Prompt", "System", "Agent", "ToolCall", "ToolResult", "Agent", "ToolCall", "ToolFailed", "Agent"),
        agent.flatMap(_.start).contains(start), agent.flatMap(_.ms).contains(1500L), // from the note to the turn's last result
        agent.flatMap(_.inputTokens).contains(500L),
        search.flatMap(_.start).contains(start + 900), search.flatMap(_.ms).contains(600L),
        entries.last.start.contains(start + 1700), entries.last.ms.contains(700L),
        t.toolCalls == 2, t.failedCalls == 1, t.llmCalls == 1, t.inputTokens.contains(900L), t.wallMs.contains(2400L),
        t.prompt == "latest zio?",
        index.summary.problems.isEmpty,
      )
    },
    test("a step's exchanges with models (Extra.Exchange) are entries of their own, request and response whole") {
      import com.jamesward.zio_evals.atif.*
      def at(ms: Long) = Some(Timestamp(startedAt.plusMillis(ms)))
      val decided = Extra.Exchange("decision", "jev", at(0), Some(300L), zio.json.ast.Json.Obj("q" -> zio.json.ast.Json.Num(1)),
        Some(zio.json.ast.Json.Obj("a" -> zio.json.ast.Json.Num(2))), inputTokens = Some(7000L), outputTokens = Some(30L))
      val failed = Extra.Exchange("llm", "m", at(300), Some(900L), zio.json.ast.Json.Obj(), error = Some("503 overloaded"))
      val document = Extra.write(Extra.Step(exchanges = List(decided, failed))).map { extensions =>
        TrajectoriesDocument(List(TrajectoryEntry(TrajectoryId("t"), Trajectory(agent = AgentMetadata(AgentName("a"))), List(
          Step(StepId.First, source = StepSource.User, startTime = at(0), content = List(OutputPart.Text("go"))),
          Step(StepId.First.next, source = StepSource.Agent, startTime = at(0),
            content = List(OutputPart.Text("done"), ActionMarker(ActionId("c1"))),
            actions = List(Action(ActionId("c1"), name = ToolName("read"), startTime = at(1200))), extensions = extensions),
        ))))
      }
      val index = TrajectoryIndex.of(Atif.encode(document.toOption.get))
      val entries = index.summary.entries
      val exchanges = entries.filter(e => e.kind == TrajectoryIndex.Kind.Exchange || e.kind == TrajectoryIndex.Kind.ExchangeFailed)
      val parts = index.details(exchanges.head.i).parts.map(_.label)
      val agent = entries.find(_.kind == TrajectoryIndex.Kind.Agent)
      assertTrue(
        entries.map(_.kind.toString).toList == List("Prompt", "Agent", "Exchange", "ExchangeFailed", "ToolCall"),
        exchanges.map(_.title).toList == List("decision jev", "llm m"),
        exchanges.head.ms.contains(300L), exchanges.head.inputTokens.contains(7000L),
        exchanges(1).start.contains(startedAt.toEpochMilli + 300), exchanges(1).summary == "503 overloaded",
        parts == List("request", "response"), index.details(exchanges(1).i).parts.map(_.label) == List("request", "error"),
        // the step lasts until its last exchange ended
        agent.flatMap(_.ms).contains(1200L),
        index.summary.totals.exists(t => t.kind == TrajectoryIndex.Kind.Exchange && t.count == 1 && t.ms == 300L),
      )
    },
    test("finds the trajectories in any JSON: an EvalTranscript's samples, ATIF v1 (embedded subagents too); and says which aren't valid") {
      val transcript = EvalCodecs.encode(EvalTranscript.of(List(sample, sample.copy(verdict = EvalVerdict.Fail))))
      val broken = """{"list":[{"schema_version":"ATIF-v1.8","agent":{"name":"a","version":"1"},"steps":[]}]}"""
      val nested =
        """{"schema_version":"ATIF-v1.8","agent":{"name":"lead","version":"1"},
          |"steps":[{"step_id":1,"source":"user","message":"go"}],
          |"subagent_trajectories":[{"schema_version":"ATIF-v1.8","trajectory_id":"helper","agent":{"name":"h","version":"1"},
          |"steps":[{"step_id":1,"source":"user","message":"help"}]}]}""".stripMargin
      val fromTranscript = TrajectoryIndex.of(transcript).summary
      val fromNested = TrajectoryIndex.of(nested).summary
      assertTrue(
        fromTranscript.trajectories.map(_.label) == List("samples[0].trajectory", "samples[1].trajectory"),
        fromTranscript.entries.map(_.trajectory).distinct.toList == List(0, 1),
        fromNested.trajectories.map(t => (t.label, t.parent)) == List(("trajectory", None), ("trajectory › helper", Some(0))),
        TrajectoryIndex.of(broken).summary.problems.exists(_.startsWith("list[0]:")),
      )
    },
    test("the pages and the API serve only the .json files under the inspector's paths, the page's scripts and stylesheet") {
      for
        dir    <- ZIO.attemptBlocking(Files.createTempDirectory("trajectories"))
        paths  <- TrajectoryFiles.write(dir, List(arm))
        // every file under the path, flat, named relative to it
        file    = dir.relativize(paths.head).toString
        cache  <- TrajectoryInspector.Cache.make
        routes  = TrajectoryInspector.routes(List(dir), cache)
        files  <- get(routes, "/")
        page   <- get(routes, "/view", "file" -> file)
        api    <- get(routes, "/api/file", "file" -> file)
        entry  <- get(routes, "/api/entry", "file" -> file, "i" -> "2")
        other  <- get(routes, "/api/file", "file" -> "/etc/passwd")
        whole  <- get(routes, "/api/file", "file" -> paths.head.toAbsolutePath.toString)
        js     <- get(routes, "/static/inspector.js")
        css    <- get(routes, "/static/inspector.css")
      yield assertTrue(
        files._1 == 200, files._2.contains("sample-1.atif.jsonl"), files._2.contains("/static/inspector.css"), !files._2.contains("tailwindcss"),
        file.contains("/"), files._2.contains(s">$file<"), !files._2.contains(dir.toString),
        page._2.contains(s"data-file=\"$file\""), whole._1 == 404,
        // a file's time in UTC, shown in the browser's time zone by the page's script
        "<time datetime=\"\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ\">".r.findFirstIn(files._2).nonEmpty,
        files._2.contains("/static/inspector.js"),
        page._1 == 200, page._2.contains("/static/inspector.js"),
        api._1 == 200, api._2.contains("\"trajectories\":[{"), api._2.contains("\"problems\":[]"),
        entry._1 == 200, entry._2.contains("\"label\":\"reasoning\""), entry._2.contains("look it up"),
        other._1 == 404,
        // the script, linked from Scala.js (inspector-js) for the release
        js._1 == 200, js._2.contains("/api/entry"), js._2.contains("time[datetime]"), js._3.contains("no-cache"),
        // compiled in the build (tailwind4s): the classes of the pages (tw"…") and of the script, its own rules, nothing else
        css._1 == 200, css._2.contains(".bg-slate-950"), css._2.contains(".bg-fuchsia-700"), css._2.contains("color-scheme: dark"),
        !css._2.contains(".bg-pink-900"),
      )
    },
  ) @@ TestAspect.timeout(60.seconds)
