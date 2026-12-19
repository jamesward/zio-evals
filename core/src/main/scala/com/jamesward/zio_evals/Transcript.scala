package com.jamesward.zio_evals

import java.time.Instant
import zio.schema.*
import zio.json.ast.Json
import com.jamesward.zio_evals.atif.AtifJson.{ given Schema[Json] }
import com.jamesward.zio_evals.atif.TrajectoryEntry

// The full agent transcript for an eval run — every turn: the agent's visible
// messages, its thinking/reasoning, each tool call + the result it got back,
// and the final answer.
//
// Provider-agnostic on purpose: a CLI backend's `claude -p` stream-json events,
// a kiro-cli plain-text answer, and a hosted-agent event stream all map onto
// the same `TranscriptEvent` ADT, so read surfaces render one shape regardless
// of which backend produced it. Persisted, a run's events are an ATIF
// trajectory (see `TranscriptTrajectory`).

// The judge's (or a deterministic check's) outcome for one candidate answer.
enum EvalVerdict derives CanEqual, Schema:
  case Pass, Fail, Error

// One step in the agent's conversation. Closed ADT (exhaustive matching for the
// renderers) covering what the backends can observe.
enum TranscriptEvent:
  // The agent's user-visible assistant text for a turn.
  case AgentMessage(text: String)
  // The agent's internal reasoning ("thinking"/"reasoning") when the backend
  // exposes it. Kept distinct from `AgentMessage` so a UI can label it.
  case Thinking(text: String)
  // A tool invocation by the agent. `input` is the raw JSON arguments text.
  case ToolCall(name: String, input: String)
  // The result handed back for a prior `ToolCall`. `isError` flags a failed
  // tool. `text` is the (possibly truncated) result text.
  case ToolResult(name: String, text: String, isError: Boolean)
  // A backend/system note (e.g. session init, an error surfaced mid-run, a
  // timeout). Never silently dropped — surfaced so failures are visible.
  case Note(text: String)
  // The end of one LLM call, with what it used, for backends that report each
  // call (Claude's stream-json does). It follows the events the call produced.
  case LlmCall(usage: RunUsage)

object TranscriptEvent:
  given CanEqual[TranscriptEvent, TranscriptEvent] = CanEqual.derived

// When a run's events happened: the run's start (when the prompt was sent),
// and each event's time, in ms since then, in the order of the events (the
// first chunk of a message, a tool call's first report, its completion). For
// backends that see events as they happen; a timeline whose length isn't the
// events' is left out of the trajectory.
final case class Timeline(startedAt: Instant, offsetsMs: Vector[Long])

object Timeline:
  given CanEqual[Timeline, Timeline] = CanEqual.derived

  // The events and their timeline, from events each with its time in ms since `startedAt`.
  def of(startedAt: Instant, timed: List[(TranscriptEvent, Long)]): (List[TranscriptEvent], Timeline) =
    (timed.map(_._1), Timeline(startedAt, timed.map(_._2).toVector))

// What a run used, as its backend reported it. `inputTokens` includes both
// cache counts. A backend that doesn't report a metric leaves it 0.
final case class RunUsage(
    inputTokens:         Long = 0,
    outputTokens:        Long = 0,
    cacheReadTokens:     Long = 0,
    cacheCreationTokens: Long = 0,
    costUsd:             Double = 0.0,
):
  def +(other: RunUsage): RunUsage =
    RunUsage(inputTokens + other.inputTokens, outputTokens + other.outputTokens, cacheReadTokens + other.cacheReadTokens,
      cacheCreationTokens + other.cacheCreationTokens, costUsd + other.costUsd)

object RunUsage:
  val zero: RunUsage = RunUsage()

  def of(result: AgentRunResult): RunUsage =
    RunUsage(result.inputTokens, result.outputTokens, result.cacheReadTokens, result.cacheCreationTokens, result.costUsd)

  given CanEqual[RunUsage, RunUsage] = CanEqual.derived

// One sample's conversation: the prompt and the ordered events (and when they
// happened, when the backend saw that), what the run used, plus the scored outcome the judge assigned. `arm` and `modelId` let a
// multi-arm/multi-model run's transcript be grouped on read. In JSON the prompt,
// events and usage are the ATIF v2 `trajectory` (usage as its `final_metrics`):
// its records, so a host can store that field as a trajectory file a line each.
final case class TranscriptSample(
    arm:       String,
    modelId:   String,
    prompt:    String,
    events:    List[TranscriptEvent],
    answer:    String,
    verdict:   EvalVerdict,
    rationale: String,
    usage:     RunUsage = RunUsage.zero,
    timeline:  Option[Timeline] = None,
):
  def trajectory: Either[String, TrajectoryEntry] =
    TranscriptTrajectory.trajectory(TranscriptTrajectory.EmbeddedId, TranscriptTrajectory.agent(Some(modelId)), prompt,
      events, usage, timeline)

object TranscriptSample:
  given CanEqual[TranscriptSample, TranscriptSample] = CanEqual.derived

  private final case class Wire(
      arm:        String,
      modelId:    String,
      answer:     String,
      verdict:    EvalVerdict,
      rationale:  String,
      trajectory: Json,
  ) derives Schema

  given Schema[TranscriptSample] = Schema[Wire].transformOrFail(
    wire =>
      for
        trajectory <- TranscriptTrajectory.fromJson(wire.trajectory)
        run        <- TranscriptTrajectory.events(trajectory.steps)
        usage      =  TranscriptTrajectory.usage(trajectory.trajectory.finalMetrics)
      yield TranscriptSample(wire.arm, wire.modelId, run.prompt, run.events, wire.answer, wire.verdict, wire.rationale, usage,
        run.timeline),
    sample =>
      sample.trajectory.flatMap(TranscriptTrajectory.toJson)
        .map(Wire(sample.arm, sample.modelId, sample.answer, sample.verdict, sample.rationale, _)),
  )

// The full decoded transcript body for one (arm, model) run cell: every
// sample's conversation. Version-tagged so a future shape change can be
// detected rather than mis-decoded. Version 2: each sample's conversation is an
// ATIF v1 trajectory (still read, upgraded to v2). Version 3: an ATIF v2
// trajectory's records.
final case class EvalTranscript(
    version: Int,
    samples: List[TranscriptSample],
) derives Schema

object EvalTranscript:
  val CurrentVersion: Int = 3

  def of(samples: List[TranscriptSample]): EvalTranscript =
    EvalTranscript(CurrentVersion, samples)

  given CanEqual[EvalTranscript, EvalTranscript] = CanEqual.derived
