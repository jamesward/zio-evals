package com.jamesward.zio_evals.atif

import zio.schema.{ derived, Schema }
import zio.schema.annotation.caseName

// ATIF's closed vocabularies: only the listed values are valid.

enum DocumentType derives Schema, CanEqual:
  @caseName("events") case Events
  @caseName("trajectories") case Trajectories

enum StepSource derives Schema, CanEqual:
  @caseName("system") case System
  @caseName("user") case User
  @caseName("agent") case Agent

// Where an action ran.
enum ActionExecutor derives Schema, CanEqual:
  @caseName("client") case Client
  @caseName("environment") case Environment
  @caseName("provider") case Provider
  @caseName("external") case External

enum TruncationStrategy derives Schema, CanEqual:
  @caseName("head") case Head
  @caseName("tail") case Tail
  @caseName("head_tail") case HeadTail

enum FileScope derives Schema, CanEqual:
  @caseName("workspace") case Workspace
  @caseName("computer") case Computer
  @caseName("memory") case Memory
  @caseName("session") case Session
  @caseName("scratch") case Scratch
  @caseName("artifact") case Artifact

enum ApprovalDecision derives Schema, CanEqual:
  @caseName("approved") case Approved
  @caseName("rejected") case Rejected
  @caseName("timeout") case Timeout

enum ApprovalAuthority derives Schema, CanEqual:
  @caseName("user") case User
  @caseName("agent") case Agent
  @caseName("policy") case Policy

// ATIF's open vocabularies: the standard values, or any other non-empty string.
abstract class OpenVocabulary[T](what: String):
  def standard: List[T]
  def wire(t: T): String
  def custom(value: String): T

  def from(value: String): Either[String, T] =
    if value.isEmpty then Left(s"$what must not be empty")
    else Right(standard.find(wire(_) == value).getOrElse(custom(value)))

  given Schema[T] = Schema[String].transformOrFail(from, t => Right(wire(t)))

enum TrajectoryStatus derives CanEqual:
  case Running, Completed, Failed, Cancelled, MaxSteps, ContextLimit
  case Other(value: String)

object TrajectoryStatus extends OpenVocabulary[TrajectoryStatus]("status"):
  val standard = List(Running, Completed, Failed, Cancelled, MaxSteps, ContextLimit)
  def wire(t: TrajectoryStatus): String = t match
    case Running      => "running"
    case Completed    => "completed"
    case Failed       => "failed"
    case Cancelled    => "cancelled"
    case MaxSteps     => "max_steps"
    case ContextLimit => "context_limit"
    case Other(value) => value
  def custom(value: String): TrajectoryStatus = Other(value)

// How a trajectory relates to its parent (and a copied step to its origin).
enum LineageReason derives CanEqual:
  case Subagent, Fork, Rewind, Retry, Candidate, Compaction, Continuation, Unspecified
  case Other(value: String)

object LineageReason extends OpenVocabulary[LineageReason]("a lineage reason"):
  val standard = List(Subagent, Fork, Rewind, Retry, Candidate, Compaction, Continuation, Unspecified)
  def wire(t: LineageReason): String = t match
    case Subagent     => "subagent"
    case Fork         => "fork"
    case Rewind       => "rewind"
    case Retry        => "retry"
    case Candidate    => "candidate"
    case Compaction   => "compaction"
    case Continuation => "continuation"
    case Unspecified  => "other"
    case Other(value) => value
  def custom(value: String): LineageReason = Other(value)

enum StopReason derives CanEqual:
  case Completed, Tools, Cancelled, MaxTokens, ContextLimit, TimedOut, Errored, Refused
  case Other(value: String)

object StopReason extends OpenVocabulary[StopReason]("stop_reason"):
  val standard = List(Completed, Tools, Cancelled, MaxTokens, ContextLimit, TimedOut, Errored, Refused)
  def wire(t: StopReason): String = t match
    case Completed    => "completed"
    case Tools        => "tools"
    case Cancelled    => "cancelled"
    case MaxTokens    => "max_tokens"
    case ContextLimit => "context_limit"
    case TimedOut     => "timed_out"
    case Errored      => "errored"
    case Refused      => "refused"
    case Other(value) => value
  def custom(value: String): StopReason = Other(value)

enum ActionType derives CanEqual:
  case Tool, System, UserInteraction, Policy, Internal
  case Other(value: String)

object ActionType extends OpenVocabulary[ActionType]("an action type"):
  val standard = List(Tool, System, UserInteraction, Policy, Internal)
  def wire(t: ActionType): String = t match
    case Tool            => "tool"
    case System          => "system"
    case UserInteraction => "user_interaction"
    case Policy          => "policy"
    case Internal        => "internal"
    case Other(value)    => value
  def custom(value: String): ActionType = Other(value)

enum CostSource derives CanEqual:
  case Reported, Estimated
  case Other(value: String)

object CostSource extends OpenVocabulary[CostSource]("cost_source"):
  val standard = List(Reported, Estimated)
  def wire(t: CostSource): String = t match
    case Reported     => "reported"
    case Estimated    => "estimated"
    case Other(value) => value
  def custom(value: String): CostSource = Other(value)

enum Modality derives CanEqual:
  case Text, Image, Audio, Video, Document
  case Other(value: String)

object Modality extends OpenVocabulary[Modality]("a modality"):
  val standard = List(Text, Image, Audio, Video, Document)
  def wire(t: Modality): String = t match
    case Text         => "text"
    case Image        => "image"
    case Audio        => "audio"
    case Video        => "video"
    case Document     => "document"
    case Other(value) => value
  def custom(value: String): Modality = Other(value)

enum RedactionStrategy derives CanEqual:
  case Omitted, Masked, Hashed
  case Other(value: String)

object RedactionStrategy extends OpenVocabulary[RedactionStrategy]("a redaction strategy"):
  val standard = List(Omitted, Masked, Hashed)
  def wire(t: RedactionStrategy): String = t match
    case Omitted      => "omitted"
    case Masked       => "masked"
    case Hashed       => "hashed"
    case Other(value) => value
  def custom(value: String): RedactionStrategy = Other(value)

enum RedactionReason derives CanEqual:
  case Pii, Secret, Policy, Unspecified
  case Other(value: String)

object RedactionReason extends OpenVocabulary[RedactionReason]("a redaction reason"):
  val standard = List(Pii, Secret, Policy, Unspecified)
  def wire(t: RedactionReason): String = t match
    case Pii          => "pii"
    case Secret       => "secret"
    case Policy       => "policy"
    case Unspecified  => "other"
    case Other(value) => value
  def custom(value: String): RedactionReason = Other(value)

enum CompactionTrigger derives CanEqual:
  case Limit, Manual, Agent, SubagentHandoff, Pruning, Injection
  case Other(value: String)

object CompactionTrigger extends OpenVocabulary[CompactionTrigger]("a compaction trigger"):
  val standard = List(Limit, Manual, Agent, SubagentHandoff, Pruning, Injection)
  def wire(t: CompactionTrigger): String = t match
    case Limit           => "limit"
    case Manual          => "manual"
    case Agent           => "agent"
    case SubagentHandoff => "subagent_handoff"
    case Pruning         => "pruning"
    case Injection       => "injection"
    case Other(value)    => value
  def custom(value: String): CompactionTrigger = Other(value)

enum CompactionBoundary derives CanEqual:
  case Replace, Truncate, Append
  case Other(value: String)

object CompactionBoundary extends OpenVocabulary[CompactionBoundary]("a compaction boundary"):
  val standard = List(Replace, Truncate, Append)
  def wire(t: CompactionBoundary): String = t match
    case Replace      => "replace"
    case Truncate     => "truncate"
    case Append       => "append"
    case Other(value) => value
  def custom(value: String): CompactionBoundary = Other(value)
