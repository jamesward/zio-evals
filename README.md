zio-evals
---------

[![javadocs.dev](https://www.javadocs.dev/com.jamesward/zio-evals_3/badge.svg?1)](https://www.javadocs.dev/com.jamesward/zio-evals_3/latest)

A ZIO 2 / Scala 3 toolkit for running **agent evals**: give an agent a task,
run it through several *arms* (different tool loadouts), grade the answers with
a judge, and compare. The orchestration engine is persistence-free and
host-agnostic; network and process I/O belong to the selected agent, judge, and
sandbox implementations. It works both **inside an application** (persist
results via an observer) and **as integration tests** (assert on the returned
results).

### Core concepts

- **`AgentLoop`** — the provider-agnostic seam: `run` / `runStructured` take a
  prompt, a model id, a list of `McpServerConfig` to expose, an
  `AgentPolicy` (web / tool-search / coding), and optionally `AgentSkills` plus
  a per-run system prompt; they return an `AgentRunResult` (answer + efficiency
  metrics, including cache tokens, cost, and session id where the backend
  reports them, + a `TranscriptEvent` list). `run(AgentRunRequest)` is the
  general entry point; it adds a sandbox `workspace`, `resumeSessionId`, and a
  per-run `timeout`. Existing custom backends remain compatible for skill-free,
  system-prompt-free, workspace-free arms. Bundled backends:
  - **`ClaudeCliAgentLoop`** — the `claude -p` CLI (stream-json parsed for full
    metrics + transcript; MCP via `--mcp-config`; system prompts via
    `--append-system-prompt`). It can run inside a sandbox workspace and
    resume a session there (see [Workspace evals](#workspace-evals)).
  - **`KiroCliAgentLoop`** — the `kiro-cli chat` CLI (headless v2
    `stream-json`; MCP via a throwaway agent config). Its ACP stream is
    normalized into message/thinking/tool-call/result transcript events;
    metrics include provider-reported turn latency (measured wall-time fallback)
    and captured call count (token/turn counts are unavailable). Parse errors include the effective model and a bounded raw
    stream snippet.
  - **`acp.AcpAgentLoop`** — any [Agent Client Protocol](https://agentclientprotocol.com)
    agent (Kiro's `kiro-cli acp`, Claude Code through
    `npx @agentclientprotocol/claude-agent-acp`, Zed's agents, your own), with
    zio-evals as the ACP client an editor would be. Each run launches the agent
    (`AcpAgentLoop(AgentCommand(...))`, or `AcpAgentLoop.connecting` for one
    reached another way, in process say), opens a session in a working
    directory with the run's MCP servers, selects the model (the session's
    `model` config option, else ACP's unstable `session/set_model`), sends the
    prompt and records the turn: the answer, thinking, each tool call with its
    input and result, the turn's token usage when the agent reports it (ACP's
    `usage`), its cumulative cost (`usage_update`), and the response `_meta`
    (`AgentRunResult.meta`). `runIn` takes ACP's own session parameters
    (`AcpAgentLoop.Session`: any MCP transport, additional directories,
    `session/new` and `session/prompt` `_meta`) and a custom `initialize`, to
    drive an agent exactly as a particular editor does. Permission requests are
    allowed, so run it where the agent may act; the agent's own tools are its
    own (`AgentPolicy` doesn't apply), and skills and system prompts aren't
    supported. `RealAcpSpec` runs Kiro, and Claude with
    `ZIO_EVALS_CLAUDE_ACP=true`.
  A host can plug in its own backend (e.g. a hosted-agent runner) by
  implementing `AgentLoop`.

- **`EvalArm`** — one configuration under test: which `McpServerConfig`s and
  `AgentSkills` to expose, the `AgentPolicy`, and optional `systemPrompt` /
  `taskOverride` variants. Helpers: `EvalArm.modelOnly` / `.web` / `.mcp` /
  `.withSkills`.

- **`AgentSkills`** — skills isolated to one arm. `SkillSource.Directory`
  recursively copies a skill directory; `SkillSource.Classpath` resolves an
  exact `SKILL.md` resource from a SkillsJar. `Available` activation measures
  automatic discovery, while `Explicit` invokes the configured skills before
  the task.

- **`McpServerConfig`** — an MCP server (`name`, `url`, `headers`) reached over
  HTTP; rendered into each CLI's config shape.

- **`EvalSpec`** — the model-facing definition: `task`, `criteria` (judge
  rubric), and deterministic `EvalCheck`s.

- **`Judge`** — grades all arms' answers together. `AgentLoopJudge` is the
  bundled generative default (an `AgentLoop` + the judge's own MCP servers,
  retry-once). `JevJudge` uses TypeSafe AI's Jev model for typed binary grading:
  it returns a calibrated pass probability per candidate and applies a
  configurable threshold.

- **`EvalRunner`** — drives arms × models × samples through the `AgentLoop`,
  grades each sample, aggregates into `ArmResult`s, and streams live progress
  through an optional `EvalObserver`. No `DataSource`, no host types.

- **`Sandbox` / `Workspace`** — an isolated, ephemeral place to run untrusted,
  agent-produced commands: `run` (shell), `exec` (argv with stdin/env),
  `writeFile` / `readFile`, and `copyOut` to keep the work product.
  `DockerSandbox` provisions one container per workspace from the
  `WorkspaceSpec`'s image.

- **`WorkspaceEvalRunner`** — runs the agent inside a workspace, verifies the
  workspace's end state with a `WorkspaceVerifier`, and feeds failures back to
  the agent until it passes or runs out of attempts. Reports time and tokens
  summed over attempts.

### Example

Run one task through two arms — the agent alone vs. the agent with an MCP
server — grade them with a judge, and assert on the results:

```scala
import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.cli.KiroCliAgentLoop
import zio.*

object MyEval extends ZIOAppDefault:
  val spec = EvalSpec(
    task     = "What is the capital of France?",
    criteria = "The answer must name Paris.",
    checks   = List(EvalCheck.AnswerContains("Paris")),
  )

  val arms = List(
    EvalArm.modelOnly(),
    EvalArm.mcp("atlas", "Agent with Atlas", List(McpServerConfig("atlas", "http://localhost:8080/mcp"))),
  )

  def run =
    val agentLoop = KiroCliAgentLoop()
    val judge     = AgentLoopJudge(agentLoop, judgeModelId = "claude-opus-4.8")
    for
      results <- EvalRunner.run(spec, arms, modelIds = List("claude-opus-4.8"), samples = 1, agentLoop, judge)
      _       <- ZIO.foreachDiscard(results)(r => Console.printLine(s"${r.arm.label}: ${r.verdict} (pass=${r.passRate})"))
    yield ()
```

To use Jev instead of a generative judge, configure `TYPESAFE_API_KEY` (and,
optionally, `TYPESAFE_DEFAULT_MODEL`; the default is `jev-latest`) and provide
TypeSafe AI's HTTP-backed client layer. Jev performs one typed binary
classification per candidate and includes the calibrated probability in each
rationale:

```scala
import com.jamesward.zio_decisions.typesafe.TypeSafe
import zio.http.Client

val judged = (for
  judge   <- JevJudge.make(passThreshold = 0.5)
  results <- EvalRunner.run(spec, arms, List("claude-opus-4.8"), 1, agentLoop, judge)
yield results).provide(Client.default, TypeSafe.live)
```

A skill can be loaded directly from a normal runtime SkillsJar dependency:

```scala
val zen = AgentSkill(
  "zen-of-james",
  SkillSource.Classpath("META-INF/skills/jamesward/skills/zen-of-james/SKILL.md"),
)

val arms = List(
  EvalArm.modelOnly("a", "A"),
  EvalArm.withSkills("b", "B", AgentSkills.explicit(zen)),
)
```

Prompt/content variants can stay in one cross-arm run and one same-sample judge
call. `taskOverride` replaces `EvalSpec.task` only for that arm; `systemPrompt`
is passed separately to supporting backends:

```scala
val variants = List(
  EvalArm.modelOnly("control", "Control"),
  EvalArm.modelOnly(
    "variant",
    "Variant document",
    systemPrompt = Some("Use the document at https://example.test/variant"),
    taskOverride = Some("Summarize the configured document"),
  ),
)
```

Both bundled CLI backends support per-arm system prompts. Custom `AgentLoop`
implementations remain source-compatible and need to override the six-argument
`run` overload only if they support a non-empty per-run system prompt.

Both bundled CLI backends stage skills in a fresh temporary project. Kiro uses
always-loaded `file://` resources for `Explicit` activation and progressive
`skill://` resources for `Available`, while disabling inherited default
resources. Claude uses project-only settings and grants only the configured
skill names. Baseline and judge calls therefore do not inherit user-global
skills.

Each `ArmResult` carries the `verdict`, `passRate`, `checksPassed`, averaged
`metrics`, and the full per-sample transcript — so the same code works as an
integration test (assert on the list) or inside an app (persist via an
`EvalObserver`).

### Trajectories (ATIF)

Persisted transcripts are [ATIF v2.0](https://github.com/harbor-framework/atif)
(Agent Trajectory Interchange Format) trajectories. An ATIF v2 document is
newline-delimited JSON: line 1 is a `meta` record, and each following line is
a `session`, `trajectory`, `step` or `extension` record. In the JSON that
`EvalCodecs` writes, each `TranscriptSample` and `WorkspaceAttempt` holds its
prompt and events as a `trajectory` field. That field is an array of the
document's records, so writing them one per line gives a `.atif.jsonl` file:

```scala
import com.jamesward.zio_evals.atif.*

val written: Either[String, String] = sample.trajectory.map(t => Atif.encode(TrajectoriesDocument(List(t))))
val read: Either[String, TrajectoriesDocument] = written.flatMap(Atif.decode)  // also checks the ATIF rules
```

The prompt becomes the user step. Each LLM turn (reasoning, message, tool
calls, and their results) becomes one agent step, and each `Note` becomes a
system step. An agent step's `content` holds its reasoning, its message and a
marker for each tool call. Its `actions` hold the calls, each with its result
as `output`, and a failed tool is `errored`. Reading a trajectory back gives the
same events.

The run's usage becomes the trajectory's `final_metrics`: input, output,
cache-read and cache-write tokens, cost, and the step count. A backend reports
0 for a metric it doesn't have, so a metric that is 0 is left out rather than
written as a measured zero. ATIF's input tokens include the cache tokens. A
cache count larger than the input count is left out.

#### Times and per-call tokens

A backend that sees events as they happen records an `AgentRunResult.timeline`:
the run's start and each event's time. A step's `start_time` and `end_time` are
the times of its first and last events. An action's `start_time` is when it was
called, and its `end_time` is when its result came. A backend that reports each
LLM call emits `TranscriptEvent.LlmCall(usage)`, which becomes its step's
`metrics`.

| Backend | Times | Per-call tokens |
| --- | --- | --- |
| `AcpAgentLoop` | each update's arrival | no (ACP reports a turn's usage) |
| `ClaudeCliAgentLoop` | each line's arrival, or its own `timestamp` in a workspace | yes, from the result line's `iterations` |
| `KiroCliAgentLoop` | each line's arrival | no (kiro-cli reports no tokens) |

#### Extensions, and exchanges with models

ATIF has no field for some of what zio-evals records. Those values go in the
extensions under the namespace `com.jamesward.zio-evals`, as a public model
`atif.Extra` with `Extra.write` and `Extra.read`:

- `Extra.Timed` on the message's text part and on the step's `metrics`: the
  message's or LLM call's time, when it isn't the step's start.
- `Extra.Action`: a call's `raw_input`, when its input isn't exactly a compact
  JSON object, and `uncalled` for a result that no call of the step made.
- `Extra.Step.exchanges`: each exchange with a model that made the step. An
  `Extra.Exchange` holds its kind, model, start, duration, request and response
  whole, error and tokens, for a producer that records them (a replay needs the
  request as sent). The inspector shows each exchange as a row of its own.

`TrajectoryFiles.writeAtomically` writes a trajectory file whole (beside it,
then moved into place), so a reader never sees half of one: for a trajectory
rewritten as its run goes on, too.

#### Trajectory files and the inspector

`TrajectoryFiles` writes run results as ATIF trajectories documents, one per
sample (`<dir>/<arm>/<model>/sample-<n>.atif.jsonl`) or workspace attempt
(`sample-<n>-attempt-<k>.atif.jsonl`). Each trajectory's id is its file's path
without the extension. Its zio-evals extension records the run's outcome
(verdict, rationale, answer), which `TrajectoryFiles.outcome` reads:

```scala
EvalRunner.run(spec, arms, models, samples, loop, judge, TrajectoryFiles.observer())  // as each arm completes
TrajectoryFiles.write(TrajectoryFiles.DefaultDir, results)                             // or after the run
TrajectoryFiles.writeWorkspace(dir, workspaceResults)
```

A host that writes an attempt's trajectory itself, such as a live one read
again from a Claude Code stream as the attempt runs, can put it where the
inspector looks, under the same name the attempt's finished file will have:

```scala
val parsed = ClaudeStreamJson.parse(streamSoFar, Some(startedAt))
for
  t <- ZIO.fromEither(TranscriptTrajectory.trajectory(TranscriptTrajectory.EmbeddedId,
         TranscriptTrajectory.agent(Some(model)), prompt, parsed.events, parsed.usage, parsed.timeline))
  _ <- TrajectoryFiles.writeAtomically(dir.resolve(TrajectoryFiles.attemptPath(arm, model, sample, attempt)), t)
yield ()
```

`ToolSpan.of(trajectory)` gives each tool call's name, arguments, start and
end, read from its action's times, for measuring time spent in tools. A call
with no result or no time has no span, and a zio-evals extension it can't read
is an error.

The trajectory inspector is a local web page for exploring them, in its own
artifact:

```scala
libraryDependencies += "com.jamesward" %% "zio-evals-inspector" % "<version>"
```

Its trajectories
table shows each one's prompt, outcome, time, steps, tool calls (and
failures), LLM calls, tokens and cost. Below that, every step, tool call and
result is a row with when it ran, how long it took, its tokens and a timeline
bar. You can filter the rows, and opening one shows its message, reasoning,
arguments, result, metrics and the step's ATIF. It reads ATIF v2 trajectories
documents (`.atif.jsonl`), ATIF v1 files (another agent's `trajectory.json`,
embedded subagents included, upgraded to v2), and any `.json` file that holds
them: an `EvalTranscript`, a `WorkspaceSampleResult`. It also lists what in a
file looks like a trajectory but isn't valid ATIF.

```bash
./sbta "runMain com.jamesward.zio_evals.inspector.TrajectoryInspector [--port 8078] [file-or-directory …]"   # with it on the classpath
```

With no paths it reads `target/trajectories`, then serves http://127.0.0.1:8078.
It lists every `.json` and `.jsonl` file under its paths, flat, each named
relative to the path it's under:
`target/trajectories/20261208-084949/arm/model/sample-1.atif.jsonl` shows as
`20261208-084949/arm/model/sample-1.atif.jsonl`. It listens only on loopback,
with no authentication, and serves only those files. Its script (Scala.js) and
stylesheet (Tailwind CSS) are compiled when it's built, so it brings no
JavaScript or Tailwind dependency and compiles nothing in the browser. In this
build, `./sbta "inspector <paths>"` runs it.

#### The `atif` package

The `atif` package models ATIF v2.0 with typed classes, so you can also write
and read other agents' trajectories:

- `Atif.read(text)` reads an ATIF v2 document: a `TrajectoriesDocument`
  (consolidated trajectories, each with its steps) or an `EventsDocument` (an
  agent's event stream, which is not consolidated here). It checks the spec's
  rules, across records too: contiguous step ids, action markers that resolve,
  lineage, the manifest, and an events document's branches and logical steps.
  `Checked` holds the document or every violation, and the warnings (such as a
  start after its end) either way.
- `Atif.readAny(text)` and `Atif.decode(text)` also read ATIF v1. They detect
  the format the way the spec says to, and upgrade a v1 trajectory with
  `V1Upgrade`, by the spec's normative mapping (`references/v1-migration.md`).
  What v2 has no field for goes under the `com.harborframework.v1` extension.
  `atif.v1` holds the v1 model, which only reads.
- `Atif.encode` writes either document type.

The types rule out what the spec does: identifiers, names and counts are opaque
types that can't be empty or negative, and closed vocabularies are enums. A
content part has exactly one payload, and a canonical action has exactly one
variant (`CanonicalTarget`).

`Atif.read` passes the [ATIF conformance suite](https://github.com/jamesward/atif-tck):
`core/src/test/atif-tck/run.sh` is its adapter (after `./sbta core/atifTckClasspath`).
Where the spec leaves a choice open, zio-evals reads an explicit `null` as an
absent field and rejects names that v2.0 doesn't define, in any minor version.
Its other choices are in `AtifTckAdapter.interpretations`.

`EvalTranscript` is at version 3, which holds ATIF v2 trajectories. Version 2
transcripts, which hold ATIF v1 trajectories, are read by upgrading them. The
times and failures that v1 kept in `extra` are lost. Version 1 transcripts,
which predate ATIF, don't decode.

### Evaluating tool calls

Tool activity is backend-neutral: bundled backends normalize each invocation to
`TranscriptEvent.ToolCall(name, input)`, where `input` is raw JSON. Access the
normalized calls through `AgentRunResult.capturedToolCalls`, or evaluate them
without a judge-side model using deterministic checks:

```scala
val spec = EvalSpec(
  task = "Look up ZIO's latest release",
  criteria = "Report the release accurately.",
  checks = List(
    EvalCheck.ToolCalled("search"),
    EvalCheck.ToolInputContains("search", "ZIO"),
  ),
)
```

`ToolCalled` and `ToolInputContains` accept either the full backend tool name or
a suffix, so `search` also matches names such as `mcp__atlas__search`. Checks are
evaluated against every successful sample and contribute to
`ArmResult.checksPassed`. Custom `AgentLoop` implementations opt in by adding
`TranscriptEvent.ToolCall` events to their `AgentRunResult`.

Common answer checks avoid regexes for simple predicates:

- `AnswerContains` — case-sensitive single substring.
- `AnswerContainsIgnoreCase` — case-insensitive single substring.
- `AnswerContainsAny` — at least one case-sensitive substring; an empty list fails.
- `AnswerContainsAll` — every case-sensitive substring; an empty list passes.
- `AnswerMatches` / `AnswerNotMatches` — regex checks; invalid regexes fail.

### EvalCheck applicability

| Check family | Claude CLI | Kiro CLI | Other requirements |
| --- | --- | --- | --- |
| `AnswerContains*`, `AnswerMatches`, `AnswerNotMatches` | Yes | Yes | Uses `AgentRunResult.answer`; works for every backend. |
| `ToolCalled`, `ToolInputContains` | Yes | Yes | A custom backend must emit `TranscriptEvent.ToolCall`. |
| `ResourceRead` | Yes | Yes | A custom backend must emit tool calls/results containing the resource URI. |
| `CommandSucceeds`, `CommandOutputMatches`, `FileExists` | Backend-independent | Backend-independent | Requires a workspace: `Checks.evaluateAll(..., workspace = Some(...))`, `Checks.detailedSandboxCheck`, or `WorkspaceVerifier.fromChecks` in `WorkspaceEvalRunner`. `EvalRunner` has no workspace and fails these checks closed. |

Transcript checks are not inferred from the numeric `toolCalls` metric: the
backend must supply normalized transcript events. Both bundled CLI backends do
so; unavailable token/turn metrics remain `0` rather than being estimated.

### Workspace evals

For coding tasks ("build X from an empty directory"), the agent works inside a
sandbox: it builds, tests, and iterates there, and only the workspace is
visible to its tools. `WorkspaceEvalRunner` then:

1. provisions a fresh `Workspace` per sample from the arm's `WorkspaceSpec`
   (image, seed files, environment);
2. runs the agent with `AgentPolicy(coding = true)`, which grants the backend's
   coding tools (for Claude: Bash, Read, Write, Edit, Glob, Grep, todo/task
   tracking; subagents stay disallowed so reported usage is the whole cost);
3. verifies the workspace with a `WorkspaceVerifier`, which returns named
   `CheckOutcome`s;
4. if verification failed, resumes the agent's session with the failing checks
   as feedback (`Config.feedback`), up to `Config.maxAttempts`;
5. measures the finished workspace (`Config.measure`, for example lines of
   code) and optionally copies it to the host (`Config.exportTo`).

`WorkspaceSampleResult.totals` sums every attempt: host wall time of the agent
runs, backend-reported duration, turns, tool calls, input/output/cache tokens,
and cost. Verification and measurement time are recorded per attempt but are
not part of the totals. Samples run one at a time by default
(`Config.parallelism = 1`) so concurrent builds don't distort timings.

```scala
import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.cli.ClaudeCliAgentLoop
import zio.*

val arm = WorkspaceArm(
  EvalArm("go", "Go", policy = AgentPolicy(coding = true)),
  WorkspaceSpec(image = Some("my-go-toolchain:1")),
)

val verifier = WorkspaceVerifier.fromChecks(List(
  EvalCheck.CommandSucceeds("go test ./..."),
  EvalCheck.CommandOutputMatches("go run .", "^hello$"),
))

val results = WorkspaceEvalRunner.run(
  EvalSpec("Write a Go program that prints hello, with a test.", criteria = "n/a"),
  List(arm), List("sonnet"), samples = 3,
  ClaudeCliAgentLoop(maxBudgetUsd = "5.00"),
  DockerSandbox("my-go-toolchain:1"),
  verifier,
  WorkspaceEvalRunner.Config(maxAttempts = 3, agentTimeout = 30.minutes),
)
```

The image must contain the agent CLI (`claude`) and the task's toolchain.
Anything the agent downloads or compiles inside the workspace is part of the
measured run; anything baked into the image is not. `ClaudeCliAgentLoop`
forwards `ANTHROPIC_API_KEY` / `CLAUDE_CODE_OAUTH_TOKEN` into the workspace
(or seed a credentials file with `WorkspaceSpec.seedFiles`), and
`workspaceEnv` adds variables such as `BASH_MAX_TIMEOUT_MS` for long builds.
`KiroCliAgentLoop` does not support workspaces (it reports no token counts).

`DockerSandbox` options: `user`, `network`, bind `mounts`, `groupAdd`, `env`,
`extraRunArgs` (resource limits, ulimits, ...), and `dockerHost`, to run on a
daemon other than the default one (for example a dedicated docker-in-docker
daemon). `DockerSandbox.ensureImage` builds an image from a Dockerfile
directory unless the tag already exists, also on a given `dockerHost`.

`WorkspaceEvalRunner.Config.streamLog` writes each attempt's raw agent event
stream (Claude Code's stream-json) to a host file as it arrives, so a long run
can be followed live.
Mounting the Docker socket (for Testcontainers inside the workspace) gives the
agent's code control of the host's Docker daemon; only do that on a machine
where that is acceptable.

### Evaluating zio-decisions orchestration

Because zio-evals depends on zio-decisions, it can evaluate provider-neutral orchestration runs without depending on Bedrock or an MCP implementation. `OrchestrationLoop` is the host seam, `OrchestrationEvalAdapter` normalizes a run into `AgentRunResult`, and `OrchestrationCheck` provides deterministic checks over the complete `OrchestrationResult`. Runtime selection/classification stays in zio-decisions; grading whether the resulting answer and committed workflow are good stays here.

Checks cover the selected experiment mode, operations called or omitted, committed Ready filters in both plan and no-plan execution, Jev-only or LLM-only filtering, safe fanout authorization, MCP call/failure bounds, recovery bounds, and replan counts. For example:

```scala
import com.jamesward.zio_evals.*
import com.jamesward.zio_decisions.orchestration.OrchestrationMode

val checks = List(
  OrchestrationCheck.ModeIs(OrchestrationMode.NoPlan),
  OrchestrationCheck.FilterBackendOnly(OrchestrationFilterBackend.Jev),
  OrchestrationCheck.FilterReachedReady,
  OrchestrationCheck.OperationCalled("get_javadoc_symbol"),
  OrchestrationCheck.NoUnsafeFanOut,
  OrchestrationCheck.McpCallsAtMost(12),
  OrchestrationCheck.McpFailuresEqual(0),
  OrchestrationCheck.ReplansEqual(0),
)

val passed = OrchestrationCheck.evaluateAll(checks, result)
val normalized = OrchestrationEvalAdapter.toAgentRunResult(result)
```

The normalized `iterations` value is the common Jev logical-turn metric. Input/output tokens combine controller Jev, internal Jev filtering, extraction, LLM-filter fallback, and summary usage without using physical-attempt totals. `toolCalls` is the physical MCP count. Transcript `ToolCall` events represent committed logical workflow operations (one event per call/fanout step, without reconstructing runtime arguments), so their count can intentionally differ from physical calls when fanout or retries occur. The transcript also includes the stable orchestration mode and action trace.

The orchestration API is released in `zio-decisions` 0.1.0, which is the default pinned dependency:

```bash
./sbta --server test
```

For source-level development against the sibling checkouts `../zio-decisions` and `../zio-acp`, list them in a `.local-deps` file (one directory a line, gitignored; [sbt-local-deps](https://github.com/jamesward/sbt-local-deps)); the local source projects then replace the published artifacts.

### Eval records

`EvalRecords` keeps an eval's per-sample records, a JSON line each in
`target/evals/<eval>.jsonl`, so runs can be compared across changes. A record
is your own model (`derives Schema`); a reader decodes only the fields it
needs, and a line that doesn't decode fails the read with its line number:

```scala
final case class Sample(at: Instant, task: String, label: Option[String], passed: Boolean, checks: Map[String, Boolean])
    derives Schema
final case class Outcome(label: Option[String], passed: Boolean) derives Schema

EvalRecords.append("tasks", Sample(at, "katas", Some("before"), passed = true, Map("compiles" -> true)))
EvalRecords.read[Outcome]("tasks")   // Task[List[Outcome]], oldest first
```

### Breaking changes in 0.7.0

zio-evals reads and writes ATIF v2.0. ATIF v1 is still read, by upgrading it.

- `atif` models ATIF v2. The v1 model moved to `atif.v1`, which only reads
  (`V1.decode`).
- `TranscriptTrajectory.trajectory` takes the trajectory's id and returns a
  `TrajectoryEntry`. `steps` and `events` work on a `List[Step]`, and `usage`
  returns a `RunUsage`.
- `TranscriptSample.trajectory` and `WorkspaceAttempt.trajectory` are
  `TrajectoryEntry`s. Their JSON field `trajectory` is an array of ATIF v2
  records, and `EvalTranscript` is at version 3 (version 2 is still read).
- `TrajectoryFiles` writes `.atif.jsonl` files. A run's outcome is in the
  trajectory's zio-evals extension (`TrajectoryFiles.outcome`), not
  `extra.zio_evals`.
- `atif.Extra` holds v2 extensions: `Step` (exchanges), `Action` and `Timed`.
- `ToolSpan.callId` is an `ActionId`.

Migrating a host that stores trajectories in its own records (for example a
database column of `Trajectory` JSON): store the trajectory as `Json` with
`TranscriptTrajectory.toJson`, and read it back with
`TranscriptTrajectory.fromJson`, as `TranscriptSample` does. `fromJson` also
reads an ATIF v1 trajectory object, so rows written before 0.7.0 still read.
Pass `TranscriptTrajectory.EmbeddedId` (or your own `TrajectoryId`) to
`trajectory`, and read the steps from the returned `TrajectoryEntry`. Rolling
back past 0.7.0 leaves the older build unable to read rows written in the new
format.

### Breaking changes in 0.6.0

`Atif.decode` now passes the [ATIF conformance suite](https://github.com/jamesward/atif-tck)
(see its `reports/second-pass-zio-evals.md`):

- Numbers must be JSON numbers: `"step_id": "2"` or `"cost_usd": "0.001"` no
  longer decode. An integer may be written as `1.0`.
- `schema_version` and a tool call's `arguments` are required, so
  `Trajectory.schemaVersion` and `ToolCall.arguments` have no defaults: pass
  `AtifVersion.Current` and `Json.Obj()`.

### Breaking changes in 0.5.0

- `TranscriptSample` has a new `prompt` parameter, the run's prompt (the
  trajectory's user step).
- `TranscriptEvent` has a new case, `LlmCall(usage)`, and no longer derives
  `Schema`: transcripts are encoded as ATIF trajectories.
- `EvalTranscript` is at version 2; version 1 files don't decode.
- The trajectory inspector moved to its own artifact, `zio-evals-inspector`.

New in 0.5.0: ATIF trajectories (`atif`, `TranscriptTrajectory`,
`TrajectoryFiles`, `ToolSpan`), `EvalRecords`, `ClaudeStreamJson.Parsed.usage`,
`timeline` and `model`, `RunUsage.+`, `AgentRunResult.modelId` (the model an
ACP agent or Claude Code ran with), and `ToolCallTiming.output` and
`toolCallId` (from ACP's updates, so a call's output is its own when parallel
calls finish out of order).

### License

MIT
