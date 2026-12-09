package com.jamesward.zio_evals
package cli

import zio.*
import zio.json.EncoderOps
import zio.json.ast.Json
import zio.process.Command
import zio.schema.*
import zio.schema.annotation.fieldName

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.Files

// An `AgentLoop` backed by the `claude -p` CLI. MCP servers are isolated with
// --strict-mcp-config. Baseline and judge calls load no setting sources and deny
// Skill; a skills arm stages only its skills in the throwaway project's
// .claude/skills directory, enables only the project setting source, and grants
// only those skill names.
final class ClaudeCliAgentLoop(
    modelOverride: Option[String] = None,
    maxBudgetUsd:  String         = "1.00",
    runTimeout:    Duration       = 120.seconds,
    allowShell:    Boolean        = false,
    systemPrompt:  Option[String] = None,
    // Extra environment for runs inside a sandbox workspace (for example the
    // Bash tool's BASH_DEFAULT_TIMEOUT_MS / BASH_MAX_TIMEOUT_MS for long
    // builds). Host auth variables (`authEnvVars`) are forwarded automatically.
    workspaceEnv:  Map[String, String] = Map.empty,
) extends AgentLoop:

  import ClaudeCliAgentLoop.*

  def run(prompt: String, modelId: String, mcpServers: List[McpServerConfig], policy: AgentPolicy): Task[AgentRunResult] =
    run(prompt, modelId, mcpServers, policy, AgentSkills.none)

  override def run(
      prompt: String,
      modelId: String,
      mcpServers: List[McpServerConfig],
      policy: AgentPolicy,
      skills: AgentSkills,
  ): Task[AgentRunResult] =
    run(prompt, modelId, mcpServers, policy, skills, systemPrompt = None)

  override def run(
      prompt: String,
      modelId: String,
      mcpServers: List[McpServerConfig],
      policy: AgentPolicy,
      skills: AgentSkills,
      systemPrompt: Option[String],
  ): Task[AgentRunResult] =
    runInTemp(
      "arm",
      modelId,
      mcpServers,
      policy,
      skills,
      schema = None,
      prompt = prompt,
      systemPromptOverride = systemPrompt,
    ).map { parsed =>
      val finalR = parsed.finalResult.get
      toRunResult(parsed)
    }

  // Runs inside `request.workspace` when present: the `claude` process itself
  // executes in the sandbox, so its Bash/Read/Write tools only see the
  // workspace. Without a workspace the throwaway host temp project is used
  // (which cannot be resumed, because the temp project is deleted).
  override def run(request: AgentRunRequest): Task[AgentRunResult] =
    request.workspace match
      case Some(ws) => runInWorkspace(ws, request).map(toRunResult)
      case None if request.resumeSessionId.nonEmpty =>
        ZIO.fail(UnsupportedOperationException("ClaudeCliAgentLoop can only resume sessions inside a workspace"))
      case None =>
        run(request.prompt, request.modelId, request.mcpServers, request.policy, request.skills, request.systemPrompt)

  private def toRunResult(parsed: ClaudeStreamJson.Parsed): AgentRunResult =
    val finalR = parsed.finalResult.get
    AgentRunResult(
      answer              = finalR.result,
      iterations          = finalR.numTurns,
      toolCalls           = toolCallCount(parsed.events),
      inputTokens         = finalR.inputTokens,
      outputTokens        = finalR.outputTokens,
      latencyMs           = finalR.durationMs,
      events              = parsed.events,
      cacheReadTokens     = finalR.cacheReadTokens,
      cacheCreationTokens = finalR.cacheCreationTokens,
      costUsd             = finalR.totalCostUsd,
      sessionId           = finalR.sessionId,
      timeline            = parsed.timeline,
      modelId             = parsed.model,
    )

  private val controlDir = "/tmp/zio-evals-claude"

  private def runInWorkspace(ws: Workspace, request: AgentRunRequest): Task[ClaudeStreamJson.Parsed] =
    val label = "arm/workspace"
    val timeout = request.timeout.getOrElse(runTimeout)
    def write(path: String, bytes: Array[Byte]): Task[Unit] = ws.writeFile(path, bytes).mapError(_.toThrowable)
    for
      // Skills are staged on the host, then copied into the workspace project's
      // .claude/skills (the only setting source a skills arm enables).
      skillFiles <- ZIO.scoped {
                      for
                        tmp <- ZIO.acquireRelease(ZIO.attempt(Files.createTempDirectory("agent-skills")))(d => ZIO.attempt(deleteRecursively(d.toFile)).ignoreLogged)
                        mat <- SkillMaterializer.materialize(request.skills, tmp)
                        files <- ZIO.attemptBlocking {
                                   import scala.jdk.CollectionConverters.*
                                   scala.util.Using.resource(Files.walk(tmp))(_.iterator().asScala.filter(Files.isRegularFile(_)).toList)
                                     .map(f => tmp.relativize(f).toString -> Files.readAllBytes(f))
                                 }
                      yield files
                    }
      _ <- ZIO.foreachDiscard(skillFiles)((rel, bytes) => write(s".claude/skills/$rel", bytes))
      mcpPath <- if request.mcpServers.isEmpty then ZIO.none
                 else
                   val p = s"$controlDir/mcp-config.json"
                   write(p, McpServerConfig.claudeMcpConfigJson(request.mcpServers).getBytes(StandardCharsets.UTF_8)).as(Some(p))
      effectiveSystemPrompt = request.systemPrompt.filter(_.nonEmpty).orElse(systemPrompt)
      args = cliArgs(
               request.skills.augmentPrompt(request.prompt),
               effectiveModel(request.modelId),
               mcpPath,
               request.mcpServers.map(_.name),
               request.policy.web,
               schema = None,
               skillNames = request.skills.values.map(_.name),
               systemPrompt = effectiveSystemPrompt,
               coding = request.policy.coding,
               resume = request.resumeSessionId,
             )
      authEnv <- ZIO.foreach(authEnvVars)(v => zio.System.env(v).orElseSucceed(None).map(_.filter(_.trim.nonEmpty).map(v -> _))).map(_.flatten.toMap)
      env = workspaceEnv ++ authEnv ++ Map(
              "CLAUDE_CODE_DISABLE_AUTO_MEMORY" -> "1",
              "DISABLE_AUTOUPDATER"             -> "1",
              "ENABLE_TOOL_SEARCH"              -> (if request.policy.toolSearch then "true" else "false"),
            )
      _ <- ZIO.logInfo(s"claude CLI request [$label] (timeout=$timeout, resume=${request.resumeSessionId.getOrElse("-")}): claude ${args.map(_.take(200)).mkString(" ")}")
      startedAt <- Clock.instant
      res <- ws.exec("claude" :: args, timeout, env = env, stdoutTo = request.streamLog).mapError(_.toThrowable)
      // stdout comes whole from the workspace: the events' times are the lines' own timestamps
      parsed = ClaudeStreamJson.parse(res.stdout, Some(startedAt))
      finalR <- ZIO.fromOption(parsed.finalResult).orElseFail(
                  RuntimeException(s"claude -p (workspace) exited ${res.exitCode} with no result line; stderr: ${res.stderr.takeRight(2000)}; stdout: ${res.stdout.takeRight(2000)}")
                )
      _ <- ZIO.logInfo(
             s"claude CLI usage [$label]: turns=${finalR.numTurns} inTok=${finalR.inputTokens} outTok=${finalR.outputTokens} " +
               s"costUsd=${finalR.totalCostUsd} durationMs=${finalR.durationMs} toolCalls=${toolCallCount(parsed.events)} isError=${finalR.isError}"
           )
      // A workspace run's error result (budget or turn limit, ...) still carries
      // its usage, so it is returned and the workspace verifier decides.
      _ <- ZIO.logWarning(s"claude CLI reported an error [$label]: ${finalR.errorDetail.getOrElse(finalR.result)}").when(finalR.isError)
    yield parsed

  def runStructured(prompt: String, modelId: String, mcpServers: List[McpServerConfig], policy: AgentPolicy, schema: Json): Task[String] =
    // Judges are intentionally skill-free.
    runInTemp("judge", modelId, mcpServers, policy, AgentSkills.none, schema = Some(schema), prompt = prompt, systemPromptOverride = None).map { parsed =>
      parsed.finalResult.flatMap(_.structuredOutput).map(_.toJson)
        .orElse(parsed.finalResult.map(_.result))
        .getOrElse("")
    }

  private def effectiveModel(modelId: String): String = modelOverride.getOrElse(modelId)

  // Pure argument construction so permission and isolation behavior is covered
  // without paid calls. --disallowedTools remains last because it is variadic.
  def cliArgs(
      prompt: String,
      model: String,
      mcpConfigPath: Option[String],
      serverNames: List[String],
      web: Boolean,
      schema: Option[Json],
      skillNames: List[String] = Nil,
      systemPrompt: Option[String] = None,
      coding: Boolean = false,
      resume: Option[String] = None,
  ): List[String] =
    val mcpConfigArgs  = mcpConfigPath.toList.flatMap(p => List("--mcp-config", p))
    val schemaArgs     = schema.toList.flatMap(s => List("--json-schema", s.toJson))
    val systemArgs     = systemPrompt.filter(_.nonEmpty).toList.flatMap(p => List("--append-system-prompt", p))
    val shellTools    = if coding then codingTools else if allowShell then List("Bash") else Nil
    val resumeArgs    = resume.toList.flatMap(id => List("--resume", id))
    val skillGrants   = skillNames.map(n => s"Skill($n)")
    val allowed       = (if web then webTools else Nil) ++ serverNames.map(n => s"mcp__$n") ++ shellTools ++ skillGrants
    val allowedArgs   = if allowed.isEmpty then Nil else List("--allowedTools") ++ allowed
    val permittedAgentic = shellTools ++ (if skillNames.nonEmpty then List("Skill") else Nil)
    val disallowed    = (disallowedTools ++ (if web then Nil else webTools)).filterNot(permittedAgentic.contains)
    val settingSources = if skillNames.nonEmpty then "project" else ""
    List("-p", prompt, "--setting-sources", settingSources, "--strict-mcp-config", "--output-format", "stream-json", "--verbose", "--max-budget-usd", maxBudgetUsd, "--model", model) ++
      resumeArgs ++ schemaArgs ++ systemArgs ++ mcpConfigArgs ++ allowedArgs ++ List("--disallowedTools") ++ disallowed

  def cliArgsFor(
      prompt: String,
      modelId: String,
      mcpServers: List[McpServerConfig],
      policy: AgentPolicy,
      schema: Option[Json] = None,
      skills: AgentSkills = AgentSkills.none,
      systemPromptOverride: Option[String] = None,
  ): List[String] =
    val path = if mcpServers.isEmpty then None else Some("/tmp/mcp-config.json")
    val effectiveSystemPrompt = systemPromptOverride.filter(_.nonEmpty).orElse(systemPrompt)
    cliArgs(
      prompt,
      effectiveModel(modelId),
      path,
      mcpServers.map(_.name),
      policy.web,
      schema,
      skills.values.map(_.name),
      effectiveSystemPrompt,
    )

  private def writeMcpConfig(dir: File, servers: List[McpServerConfig]): Task[File] =
    ZIO.attempt {
      val f = File(dir, "mcp-config.json")
      Files.writeString(f.toPath, McpServerConfig.claudeMcpConfigJson(servers))
      f
    }

  private def runClaudeCli(label: String, args: List[String], cwd: File, toolSearch: Boolean): Task[ClaudeStreamJson.Parsed] =
    for
      auth <- activeAuthSource
      _ <- ZIO.logInfo(s"claude CLI request [$label] (auth=$auth, maxBudgetUsd=$maxBudgetUsd, timeout=$runTimeout): claude ${args.mkString(" ")}")
      startedAt <- Clock.instant
      start <- Clock.nanoTime
      // read as the lines arrive, so each event has its time
      lines <- Command("claude", args*)
                  .workingDirectory(cwd)
                  .env(Map(
                    "CLAUDE_CODE_DISABLE_AUTO_MEMORY" -> "1",
                    "ENABLE_TOOL_SEARCH"              -> (if toolSearch then "true" else "false"),
                  ))
                  .linesStream
                  .mapZIO(line => Clock.nanoTime.map(now => line -> Some((now - start) / 1000000L)))
                  .runCollect
                  .timeoutFail(RuntimeException(s"claude -p exceeded $runTimeout"))(runTimeout)
                  .tapErrorCause(c => ZIO.logErrorCause(s"claude CLI transport/timeout failed [$label]", c))
      stdout = lines.map(_._1).mkString("\n")
      _ <- ZIO.logInfo(s"claude CLI response [$label] (stdout, stream-json):\n$stdout")
      parsed = ClaudeStreamJson.parseLines(lines.toList, Some(startedAt))
      _ <- parsed.finalResult match
             case Some(r) =>
               ZIO.logInfo(
                 s"claude CLI usage [$label]: turns=${r.numTurns} inTok=${r.inputTokens} outTok=${r.outputTokens} " +
                   s"costUsd=${r.totalCostUsd} durationMs=${r.durationMs} toolCalls=${toolCallCount(parsed.events)} isError=${r.isError}"
               )
             case None => ZIO.logError(s"claude CLI produced no result line [$label]; stdout above")
      finalR <- ZIO.fromOption(parsed.finalResult).orElseFail(RuntimeException(s"claude -p produced no result line:\n$stdout"))
      _ <- ZIO.logError(s"claude CLI reported an error [$label]: ${finalR.errorDetail.getOrElse(finalR.result)}").when(finalR.isError)
      // A workspace run's error result (budget or turn limit, ...) still carries
      // its usage, so it is returned and the workspace verifier decides.
      _ <- ZIO.logWarning(s"claude CLI reported an error [$label]: ${finalR.errorDetail.getOrElse(finalR.result)}").when(finalR.isError)
    yield parsed

  private def runInTemp(
      label: String,
      modelId: String,
      mcpServers: List[McpServerConfig],
      policy: AgentPolicy,
      skills: AgentSkills,
      schema: Option[Json],
      prompt: String,
      systemPromptOverride: Option[String],
  ): Task[ClaudeStreamJson.Parsed] =
    ZIO.scoped {
      for
        cwd <- ZIO.acquireRelease(ZIO.attempt(Files.createTempDirectory("agent-eval").toFile)) { dir =>
                 ZIO.attempt(deleteRecursively(dir)).ignoreLogged
               }
        _ <- SkillMaterializer.materialize(skills, File(cwd, ".claude/skills").toPath)
        mcpConfigPath <- if mcpServers.isEmpty then ZIO.none else writeMcpConfig(cwd, mcpServers).map(f => Some(f.getAbsolutePath))
        effectivePrompt = skills.augmentPrompt(prompt)
        effectiveSystemPrompt = systemPromptOverride.filter(_.nonEmpty).orElse(systemPrompt)
        args = cliArgs(
          effectivePrompt,
          effectiveModel(modelId),
          mcpConfigPath,
          mcpServers.map(_.name),
          policy.web,
          schema,
          skills.values.map(_.name),
          effectiveSystemPrompt,
        )
        parsed <- runClaudeCli(label, args, cwd, policy.toolSearch)
      yield parsed
    }

  private def deleteRecursively(f: File): Unit =
    if f.isDirectory then Option(f.listFiles()).getOrElse(Array.empty[File]).foreach(deleteRecursively)
    f.delete()
    ()

object ClaudeCliAgentLoop:

  val disallowedTools: List[String] =
    List(
      "Bash", "Read", "Write", "Edit", "NotebookEdit", "Glob", "Grep",
      "Task", "TaskCreate", "TaskGet", "TaskList", "TaskOutput", "TaskStop", "TaskUpdate",
      "Skill", "Monitor", "Workflow", "DesignSync", "SendMessage",
      "CronCreate", "CronDelete", "CronList",
      "EnterWorktree", "ExitWorktree", "PushNotification", "RemoteTrigger", "ScheduleWakeup",
    )

  val webTools: List[String] = List("WebFetch", "WebSearch")

  // Built-in tools granted by `AgentPolicy.coding` (only inside a sandbox
  // workspace). Subagents (`Task`) stay disallowed so a run's reported usage is
  // the whole cost of the work.
  val codingTools: List[String] =
    List("Bash", "Read", "Write", "Edit", "Glob", "Grep", "TodoWrite", "TaskCreate", "TaskGet", "TaskList", "TaskUpdate", "TaskOutput", "TaskStop")

  def toolCallCount(events: Seq[TranscriptEvent]): Int =
    events.count { case TranscriptEvent.ToolCall(_, _) => true; case _ => false }

  def apply(
      modelOverride: Option[String] = None,
      maxBudgetUsd: String = "1.00",
      runTimeout: Duration = 120.seconds,
      allowShell: Boolean = false,
      systemPrompt: Option[String] = None,
      workspaceEnv: Map[String, String] = Map.empty,
  ): ClaudeCliAgentLoop =
    new ClaudeCliAgentLoop(modelOverride, maxBudgetUsd, runTimeout, allowShell, systemPrompt, workspaceEnv)

  val authEnvVars: List[String] = List("ANTHROPIC_API_KEY", "CLAUDE_CODE_OAUTH_TOKEN")

  private val reauthHint =
    "Run `claude auth login` (stored Claude subscription/Console login), or set " +
      "ANTHROPIC_API_KEY / CLAUDE_CODE_OAUTH_TOKEN."

  val isInstalled: UIO[Boolean] =
    Command("claude", "--version").string
      .timeoutFail(RuntimeException("`claude --version` timed out"))(10.seconds)
      .isSuccess

  private final case class AuthStatus(
      loggedIn: Boolean,
      authMethod: Option[String],
      subscriptionType: Option[String],
  ) derives Schema

  private def environmentAuthSources: UIO[List[String]] =
    ZIO.foreach(authEnvVars)(v => zio.System.env(v).orElseSucceed(None).map(_.filter(_.trim.nonEmpty).map(_ => v))).map(_.flatten)

  private def storedAuthStatus: UIO[Option[AuthStatus]] =
    Command("claude", "auth", "status", "--json").string
      .timeoutFail(RuntimeException("`claude auth status` timed out"))(10.seconds)
      .flatMap(out => ZIO.fromEither(EvalCodecs.decode[AuthStatus](out)))
      .option

  val hasCredential: UIO[Boolean] =
    environmentAuthSources.zipWith(storedAuthStatus) { (env, stored) =>
      env.nonEmpty || stored.exists(_.loggedIn)
    }

  private val activeAuthSource: UIO[String] =
    environmentAuthSources.flatMap {
      case env if env.nonEmpty => ZIO.succeed(env.mkString("+"))
      case _ =>
        storedAuthStatus.map {
          case Some(s) if s.loggedIn =>
            val method = s.authMethod.filter(_.nonEmpty).getOrElse("stored")
            val plan   = s.subscriptionType.filter(_.nonEmpty).fold("")(p => s"/$p")
            s"$method$plan"
          case _ => "none"
        }
    }

  private val authCheckTimeout = 60.seconds

  private final case class AuthProbeResult(
      @fieldName("is_error") isError: Boolean,
      result: String,
  ) derives Schema

  val validate: Task[Unit] =
    for
      out <- Command("claude", "-p", "Reply with the single word: ok", "--setting-sources", "", "--strict-mcp-config", "--output-format", "json")
               .string
               .timeoutFail(RuntimeException(s"`claude -p` auth check timed out after $authCheckTimeout"))(authCheckTimeout)
      res <- ZIO.fromEither(EvalCodecs.decode[AuthProbeResult](out))
               .mapError(e => RuntimeException(s"claude -p auth check: could not parse CLI output ($e):\n$out"))
      _ <- ZIO.fail(RuntimeException(s"claude is installed but not working for inference: ${res.result}. $reauthHint"))
               .when(res.isError)
      _ <- ZIO.logInfo("claude authenticated and working")
    yield ()
