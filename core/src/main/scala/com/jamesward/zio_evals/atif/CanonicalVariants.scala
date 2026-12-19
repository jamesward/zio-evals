package com.jamesward.zio_evals.atif

import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.{ caseName, fieldName, rejectExtraFields }
import AtifJson.given

// The canonical action variants (generated from the normative
// canonical-actions.schema.json). A `…Patch` is a variant's form in events
// documents, where its required fields may come in a later update; a variant
// with no required fields is its own patch.

sealed trait CanonicalVariant
sealed trait CanonicalVariantPatch

// Several semantic actions performed by one call.
final case class CanonicalMulti(actions: List[CanonicalAction]) extends CanonicalVariant derives CanEqual

final case class CanonicalMultiPatch(actions: List[CanonicalAction] = Nil) extends CanonicalVariantPatch
    derives CanEqual

enum SyntheticContextSource derives Schema, CanEqual:
  @caseName("system") case System
  @caseName("environment") case Environment
  @caseName("event") case Event

enum FileWriteOperation derives Schema, CanEqual:
  @caseName("create") case Create
  @caseName("edit") case Edit
  @caseName("append") case Append

@rejectExtraFields
final case class MessageParticipant(
    name: Option[String] = None,
    @fieldName("trajectory_id") trajectoryId: Option[String] = None,
    identifier: Option[Identifier] = None,
) derives Schema, CanEqual

// The MCP server and tool behind an action, beside (or instead of) a semantic variant.
@rejectExtraFields
final case class CanonicalMcpProvenance(
    @fieldName("server_name") serverName: McpServerName,
    @fieldName("server_identifier") serverIdentifier: Option[Identifier] = None,
    @fieldName("tool_name") toolName: ToolName,
) derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSubagent(
    @fieldName("trajectory_id") trajectoryId: Option[String] = None,
    uri: Option[String] = None,
    @fieldName("agent_name") agentName: Option[String] = None,
    @fieldName("agent_identifier") agentIdentifier: Option[Identifier] = None,
    prompt: Option[String] = None,
    usage: Option[FinalMetrics] = None,
) extends CanonicalVariant, CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalMessageSend(
    sender: Option[MessageParticipant] = None,
    recipients: List[MessageParticipant] = Nil,
    broadcast: Option[Boolean] = None,
    @fieldName("task_id") taskId: Option[String] = None,
    @fieldName("channel_id") channelId: Option[String] = None,
    @fieldName("thread_id") threadId: Option[String] = None,
    @fieldName("message_id") messageId: Option[String] = None,
    message: Option[String] = None,
) extends CanonicalVariant, CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalMessageRead(
    @fieldName("channel_id") channelId: Option[String] = None,
    @fieldName("thread_id") threadId: Option[String] = None,
    @fieldName("message_ids") messageIds: List[String] = Nil,
    senders: List[MessageParticipant] = Nil,
    @fieldName("wait") blocking: Option[Boolean] = None,
) extends CanonicalVariant, CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalElicitation(
    question: String,
    choices: List[String] = Nil,
    @fieldName("requested_schema") requestedSchema: Option[Json.Obj] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalElicitationPatch(
    question: Option[String] = None,
    choices: List[String] = Nil,
    @fieldName("requested_schema") requestedSchema: Option[Json.Obj] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalTimer(
    @fieldName("duration_sec") durationSec: Option[Seconds] = None,
    @fieldName("cron_expression") cronExpression: Option[String] = None,
    @fieldName("expire_time") expireTime: Option[Timestamp] = None,
    prompt: Option[String] = None,
) extends CanonicalVariant, CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSyntheticContext(
    source: SyntheticContextSource,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSyntheticContextPatch(
    source: Option[SyntheticContextSource] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalTaskStatus(
    @fieldName("task_id") taskId: NonEmptyString,
    @fieldName("wait") blocking: Option[Boolean] = None,
    @fieldName("wait_timeout_sec") waitTimeoutSec: Option[Seconds] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalTaskStatusPatch(
    @fieldName("task_id") taskId: Option[NonEmptyString] = None,
    @fieldName("wait") blocking: Option[Boolean] = None,
    @fieldName("wait_timeout_sec") waitTimeoutSec: Option[Seconds] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalTaskList(
    @fieldName("task_type") taskType: Option[String] = None,
    @fieldName("include_completed") includeCompleted: Option[Boolean] = None,
) extends CanonicalVariant, CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalTaskStop(
    @fieldName("task_id") taskId: NonEmptyString,
    signal: Option[String] = None,
    reason: Option[String] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalTaskStopPatch(
    @fieldName("task_id") taskId: Option[NonEmptyString] = None,
    signal: Option[String] = None,
    reason: Option[String] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalShellCommand(
    @fieldName("task_id") taskId: Option[String] = None,
    cwd: Option[String] = None,
    command: String,
    @fieldName("exit_code") exitCode: Option[Int] = None,
    @fieldName("timeout_sec") timeoutSec: Option[Seconds] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalShellCommandPatch(
    @fieldName("task_id") taskId: Option[String] = None,
    cwd: Option[String] = None,
    command: Option[String] = None,
    @fieldName("exit_code") exitCode: Option[Int] = None,
    @fieldName("timeout_sec") timeoutSec: Option[Seconds] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalShellSendInput(
    @fieldName("task_id") taskId: NonEmptyString,
    input: String,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalShellSendInputPatch(
    @fieldName("task_id") taskId: Option[NonEmptyString] = None,
    input: Option[String] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalScriptExec(
    pid: Option[String] = None,
    language: Option[String] = None,
    path: Option[String] = None,
    source: Option[String] = None,
    arguments: List[String] = Nil,
    @fieldName("exit_code") exitCode: Option[Int] = None,
) extends CanonicalVariant, CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileRead(
    scope: Option[FileScope] = None,
    path: NonEmptyString,
    @fieldName("line_start") lineStart: Option[LineNumber] = None,
    @fieldName("line_end") lineEnd: Option[LineNumber] = None,
    digest: Option[Sha256Urn] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileReadPatch(
    scope: Option[FileScope] = None,
    path: Option[NonEmptyString] = None,
    @fieldName("line_start") lineStart: Option[LineNumber] = None,
    @fieldName("line_end") lineEnd: Option[LineNumber] = None,
    digest: Option[Sha256Urn] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileWrite(
    scope: Option[FileScope] = None,
    path: NonEmptyString,
    operation: Option[FileWriteOperation] = None,
    diff: Option[String] = None,
    @fieldName("lines_added") linesAdded: Option[Count] = None,
    @fieldName("lines_deleted") linesDeleted: Option[Count] = None,
    @fieldName("before_digest") beforeDigest: Option[Sha256Urn] = None,
    @fieldName("after_digest") afterDigest: Option[Sha256Urn] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileWritePatch(
    scope: Option[FileScope] = None,
    path: Option[NonEmptyString] = None,
    operation: Option[FileWriteOperation] = None,
    diff: Option[String] = None,
    @fieldName("lines_added") linesAdded: Option[Count] = None,
    @fieldName("lines_deleted") linesDeleted: Option[Count] = None,
    @fieldName("before_digest") beforeDigest: Option[Sha256Urn] = None,
    @fieldName("after_digest") afterDigest: Option[Sha256Urn] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileSearch(
    scope: Option[FileScope] = None,
    query: String,
    directory: Option[String] = None,
    @fieldName("file_extensions") fileExtensions: List[String] = Nil,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileSearchPatch(
    scope: Option[FileScope] = None,
    query: Option[String] = None,
    directory: Option[String] = None,
    @fieldName("file_extensions") fileExtensions: List[String] = Nil,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileList(
    scope: Option[FileScope] = None,
    directory: NonEmptyString,
    @fieldName("glob_pattern") globPattern: Option[String] = None,
    recurse: Option[Boolean] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileListPatch(
    scope: Option[FileScope] = None,
    directory: Option[NonEmptyString] = None,
    @fieldName("glob_pattern") globPattern: Option[String] = None,
    recurse: Option[Boolean] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileMove(
    scope: Option[FileScope] = None,
    source: NonEmptyString,
    destination: NonEmptyString,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileMovePatch(
    scope: Option[FileScope] = None,
    source: Option[NonEmptyString] = None,
    destination: Option[NonEmptyString] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileDelete(
    scope: Option[FileScope] = None,
    path: NonEmptyString,
    recurse: Option[Boolean] = None,
    @fieldName("before_digest") beforeDigest: Option[Sha256Urn] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalFileDeletePatch(
    scope: Option[FileScope] = None,
    path: Option[NonEmptyString] = None,
    recurse: Option[Boolean] = None,
    @fieldName("before_digest") beforeDigest: Option[Sha256Urn] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSearch(
    query: String,
    source: Option[String] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSearchPatch(
    query: Option[String] = None,
    source: Option[String] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalWebFetch(
    method: Option[String] = None,
    url: NonEmptyString,
    headers: Option[Json.Obj] = None,
    @fieldName("request_body") requestBody: Option[String] = None,
    @fieldName("response_status") responseStatus: Option[HttpStatus] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalWebFetchPatch(
    method: Option[String] = None,
    url: Option[NonEmptyString] = None,
    headers: Option[Json.Obj] = None,
    @fieldName("request_body") requestBody: Option[String] = None,
    @fieldName("response_status") responseStatus: Option[HttpStatus] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSkillActivate(
    @fieldName("skill_name") skillName: SkillName,
    @fieldName("skill_identifier") skillIdentifier: Option[Identifier] = None,
    prompt: Option[String] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSkillActivatePatch(
    @fieldName("skill_name") skillName: Option[SkillName] = None,
    @fieldName("skill_identifier") skillIdentifier: Option[Identifier] = None,
    prompt: Option[String] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSkillReference(
    @fieldName("skill_name") skillName: SkillName,
    @fieldName("skill_identifier") skillIdentifier: Option[Identifier] = None,
    path: NonEmptyString,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSkillReferencePatch(
    @fieldName("skill_name") skillName: Option[SkillName] = None,
    @fieldName("skill_identifier") skillIdentifier: Option[Identifier] = None,
    path: Option[NonEmptyString] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSkillScript(
    @fieldName("skill_name") skillName: SkillName,
    @fieldName("skill_identifier") skillIdentifier: Option[Identifier] = None,
    @fieldName("script_name") scriptName: NonEmptyString,
    arguments: List[String] = Nil,
    cwd: Option[String] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalSkillScriptPatch(
    @fieldName("skill_name") skillName: Option[SkillName] = None,
    @fieldName("skill_identifier") skillIdentifier: Option[Identifier] = None,
    @fieldName("script_name") scriptName: Option[NonEmptyString] = None,
    arguments: List[String] = Nil,
    cwd: Option[String] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalGenerateMedia(
    modality: Modality,
    prompt: String,
    model: Option[ModelMetadata] = None,
    @fieldName("candidate_count") candidateCount: Option[PositiveCount] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalGenerateMediaPatch(
    modality: Option[Modality] = None,
    prompt: Option[String] = None,
    model: Option[ModelMetadata] = None,
    @fieldName("candidate_count") candidateCount: Option[PositiveCount] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalExtension(
    namespace: NonEmptyString,
    data: Option[Json.Obj] = None,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalExtensionPatch(
    namespace: Option[NonEmptyString] = None,
    data: Option[Json.Obj] = None,
) extends CanonicalVariantPatch derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalResourceDiscovery(
    query: String,
    types: List[String] = Nil,
) extends CanonicalVariant derives Schema, CanEqual

@rejectExtraFields
final case class CanonicalResourceDiscoveryPatch(
    query: Option[String] = None,
    types: List[String] = Nil,
) extends CanonicalVariantPatch derives Schema, CanEqual


enum CanonicalActionType(val wire: String) derives CanEqual:
  case Multi extends CanonicalActionType("multi")
  case Subagent extends CanonicalActionType("subagent")
  case MessageSend extends CanonicalActionType("message_send")
  case MessageRead extends CanonicalActionType("message_read")
  case Elicitation extends CanonicalActionType("elicitation")
  case Timer extends CanonicalActionType("timer")
  case SyntheticContext extends CanonicalActionType("synthetic_context")
  case TaskStatus extends CanonicalActionType("task_status")
  case TaskList extends CanonicalActionType("task_list")
  case TaskStop extends CanonicalActionType("task_stop")
  case ShellCommand extends CanonicalActionType("shell_command")
  case ShellSendInput extends CanonicalActionType("shell_send_input")
  case ScriptExec extends CanonicalActionType("script_exec")
  case FileRead extends CanonicalActionType("file_read")
  case FileWrite extends CanonicalActionType("file_write")
  case FileSearch extends CanonicalActionType("file_search")
  case FileList extends CanonicalActionType("file_list")
  case FileMove extends CanonicalActionType("file_move")
  case FileDelete extends CanonicalActionType("file_delete")
  case Search extends CanonicalActionType("search")
  case WebFetch extends CanonicalActionType("web_fetch")
  case SkillActivate extends CanonicalActionType("skill_activate")
  case SkillReference extends CanonicalActionType("skill_reference")
  case SkillScript extends CanonicalActionType("skill_script")
  case GenerateMedia extends CanonicalActionType("generate_media")
  case McpTool extends CanonicalActionType("mcp_tool")
  case Extension extends CanonicalActionType("extension")
  case ResourceDiscovery extends CanonicalActionType("resource_discovery")

object CanonicalActionType:
  def from(wire: String): Option[CanonicalActionType] = values.find(_.wire == wire)

private[atif] object CanonicalVariants:
  def decode(kind: CanonicalActionType, json: Json): Either[String, CanonicalVariant] = kind match
    case CanonicalActionType.Subagent => AtifJson.fromJson[CanonicalSubagent](json)
    case CanonicalActionType.MessageSend => AtifJson.fromJson[CanonicalMessageSend](json)
    case CanonicalActionType.MessageRead => AtifJson.fromJson[CanonicalMessageRead](json)
    case CanonicalActionType.Elicitation => AtifJson.fromJson[CanonicalElicitation](json)
    case CanonicalActionType.Timer => AtifJson.fromJson[CanonicalTimer](json)
    case CanonicalActionType.SyntheticContext => AtifJson.fromJson[CanonicalSyntheticContext](json)
    case CanonicalActionType.TaskStatus => AtifJson.fromJson[CanonicalTaskStatus](json)
    case CanonicalActionType.TaskList => AtifJson.fromJson[CanonicalTaskList](json)
    case CanonicalActionType.TaskStop => AtifJson.fromJson[CanonicalTaskStop](json)
    case CanonicalActionType.ShellCommand => AtifJson.fromJson[CanonicalShellCommand](json)
    case CanonicalActionType.ShellSendInput => AtifJson.fromJson[CanonicalShellSendInput](json)
    case CanonicalActionType.ScriptExec => AtifJson.fromJson[CanonicalScriptExec](json)
    case CanonicalActionType.FileRead => AtifJson.fromJson[CanonicalFileRead](json)
    case CanonicalActionType.FileWrite => AtifJson.fromJson[CanonicalFileWrite](json)
    case CanonicalActionType.FileSearch => AtifJson.fromJson[CanonicalFileSearch](json)
    case CanonicalActionType.FileList => AtifJson.fromJson[CanonicalFileList](json)
    case CanonicalActionType.FileMove => AtifJson.fromJson[CanonicalFileMove](json)
    case CanonicalActionType.FileDelete => AtifJson.fromJson[CanonicalFileDelete](json)
    case CanonicalActionType.Search => AtifJson.fromJson[CanonicalSearch](json)
    case CanonicalActionType.WebFetch => AtifJson.fromJson[CanonicalWebFetch](json)
    case CanonicalActionType.SkillActivate => AtifJson.fromJson[CanonicalSkillActivate](json)
    case CanonicalActionType.SkillReference => AtifJson.fromJson[CanonicalSkillReference](json)
    case CanonicalActionType.SkillScript => AtifJson.fromJson[CanonicalSkillScript](json)
    case CanonicalActionType.GenerateMedia => AtifJson.fromJson[CanonicalGenerateMedia](json)
    case CanonicalActionType.Extension => AtifJson.fromJson[CanonicalExtension](json)
    case CanonicalActionType.ResourceDiscovery => AtifJson.fromJson[CanonicalResourceDiscovery](json)
    case CanonicalActionType.Multi | CanonicalActionType.McpTool => Left(s"'${kind.wire}' is not a variant struct")

  def decodePatch(kind: CanonicalActionType, json: Json): Either[String, CanonicalVariantPatch] = kind match
    case CanonicalActionType.Subagent => AtifJson.fromJson[CanonicalSubagent](json)
    case CanonicalActionType.MessageSend => AtifJson.fromJson[CanonicalMessageSend](json)
    case CanonicalActionType.MessageRead => AtifJson.fromJson[CanonicalMessageRead](json)
    case CanonicalActionType.Elicitation => AtifJson.fromJson[CanonicalElicitationPatch](json)
    case CanonicalActionType.Timer => AtifJson.fromJson[CanonicalTimer](json)
    case CanonicalActionType.SyntheticContext => AtifJson.fromJson[CanonicalSyntheticContextPatch](json)
    case CanonicalActionType.TaskStatus => AtifJson.fromJson[CanonicalTaskStatusPatch](json)
    case CanonicalActionType.TaskList => AtifJson.fromJson[CanonicalTaskList](json)
    case CanonicalActionType.TaskStop => AtifJson.fromJson[CanonicalTaskStopPatch](json)
    case CanonicalActionType.ShellCommand => AtifJson.fromJson[CanonicalShellCommandPatch](json)
    case CanonicalActionType.ShellSendInput => AtifJson.fromJson[CanonicalShellSendInputPatch](json)
    case CanonicalActionType.ScriptExec => AtifJson.fromJson[CanonicalScriptExec](json)
    case CanonicalActionType.FileRead => AtifJson.fromJson[CanonicalFileReadPatch](json)
    case CanonicalActionType.FileWrite => AtifJson.fromJson[CanonicalFileWritePatch](json)
    case CanonicalActionType.FileSearch => AtifJson.fromJson[CanonicalFileSearchPatch](json)
    case CanonicalActionType.FileList => AtifJson.fromJson[CanonicalFileListPatch](json)
    case CanonicalActionType.FileMove => AtifJson.fromJson[CanonicalFileMovePatch](json)
    case CanonicalActionType.FileDelete => AtifJson.fromJson[CanonicalFileDeletePatch](json)
    case CanonicalActionType.Search => AtifJson.fromJson[CanonicalSearchPatch](json)
    case CanonicalActionType.WebFetch => AtifJson.fromJson[CanonicalWebFetchPatch](json)
    case CanonicalActionType.SkillActivate => AtifJson.fromJson[CanonicalSkillActivatePatch](json)
    case CanonicalActionType.SkillReference => AtifJson.fromJson[CanonicalSkillReferencePatch](json)
    case CanonicalActionType.SkillScript => AtifJson.fromJson[CanonicalSkillScriptPatch](json)
    case CanonicalActionType.GenerateMedia => AtifJson.fromJson[CanonicalGenerateMediaPatch](json)
    case CanonicalActionType.Extension => AtifJson.fromJson[CanonicalExtensionPatch](json)
    case CanonicalActionType.ResourceDiscovery => AtifJson.fromJson[CanonicalResourceDiscoveryPatch](json)
    case CanonicalActionType.Multi | CanonicalActionType.McpTool => Left(s"'${kind.wire}' is not a variant struct")

  def encode(variant: CanonicalVariant): Either[String, (CanonicalActionType, Json)] = variant match
    case x: CanonicalSubagent => AtifJson.toJson(x).map((CanonicalActionType.Subagent, _))
    case x: CanonicalMessageSend => AtifJson.toJson(x).map((CanonicalActionType.MessageSend, _))
    case x: CanonicalMessageRead => AtifJson.toJson(x).map((CanonicalActionType.MessageRead, _))
    case x: CanonicalElicitation => AtifJson.toJson(x).map((CanonicalActionType.Elicitation, _))
    case x: CanonicalTimer => AtifJson.toJson(x).map((CanonicalActionType.Timer, _))
    case x: CanonicalSyntheticContext => AtifJson.toJson(x).map((CanonicalActionType.SyntheticContext, _))
    case x: CanonicalTaskStatus => AtifJson.toJson(x).map((CanonicalActionType.TaskStatus, _))
    case x: CanonicalTaskList => AtifJson.toJson(x).map((CanonicalActionType.TaskList, _))
    case x: CanonicalTaskStop => AtifJson.toJson(x).map((CanonicalActionType.TaskStop, _))
    case x: CanonicalShellCommand => AtifJson.toJson(x).map((CanonicalActionType.ShellCommand, _))
    case x: CanonicalShellSendInput => AtifJson.toJson(x).map((CanonicalActionType.ShellSendInput, _))
    case x: CanonicalScriptExec => AtifJson.toJson(x).map((CanonicalActionType.ScriptExec, _))
    case x: CanonicalFileRead => AtifJson.toJson(x).map((CanonicalActionType.FileRead, _))
    case x: CanonicalFileWrite => AtifJson.toJson(x).map((CanonicalActionType.FileWrite, _))
    case x: CanonicalFileSearch => AtifJson.toJson(x).map((CanonicalActionType.FileSearch, _))
    case x: CanonicalFileList => AtifJson.toJson(x).map((CanonicalActionType.FileList, _))
    case x: CanonicalFileMove => AtifJson.toJson(x).map((CanonicalActionType.FileMove, _))
    case x: CanonicalFileDelete => AtifJson.toJson(x).map((CanonicalActionType.FileDelete, _))
    case x: CanonicalSearch => AtifJson.toJson(x).map((CanonicalActionType.Search, _))
    case x: CanonicalWebFetch => AtifJson.toJson(x).map((CanonicalActionType.WebFetch, _))
    case x: CanonicalSkillActivate => AtifJson.toJson(x).map((CanonicalActionType.SkillActivate, _))
    case x: CanonicalSkillReference => AtifJson.toJson(x).map((CanonicalActionType.SkillReference, _))
    case x: CanonicalSkillScript => AtifJson.toJson(x).map((CanonicalActionType.SkillScript, _))
    case x: CanonicalGenerateMedia => AtifJson.toJson(x).map((CanonicalActionType.GenerateMedia, _))
    case x: CanonicalExtension => AtifJson.toJson(x).map((CanonicalActionType.Extension, _))
    case x: CanonicalResourceDiscovery => AtifJson.toJson(x).map((CanonicalActionType.ResourceDiscovery, _))
    case _: CanonicalMulti => Left("multi is encoded by CanonicalAction")

  def encodePatch(variant: CanonicalVariantPatch): Either[String, (CanonicalActionType, Json)] = variant match
    case x: CanonicalSubagent => AtifJson.toJson(x).map((CanonicalActionType.Subagent, _))
    case x: CanonicalMessageSend => AtifJson.toJson(x).map((CanonicalActionType.MessageSend, _))
    case x: CanonicalMessageRead => AtifJson.toJson(x).map((CanonicalActionType.MessageRead, _))
    case x: CanonicalElicitationPatch => AtifJson.toJson(x).map((CanonicalActionType.Elicitation, _))
    case x: CanonicalTimer => AtifJson.toJson(x).map((CanonicalActionType.Timer, _))
    case x: CanonicalSyntheticContextPatch => AtifJson.toJson(x).map((CanonicalActionType.SyntheticContext, _))
    case x: CanonicalTaskStatusPatch => AtifJson.toJson(x).map((CanonicalActionType.TaskStatus, _))
    case x: CanonicalTaskList => AtifJson.toJson(x).map((CanonicalActionType.TaskList, _))
    case x: CanonicalTaskStopPatch => AtifJson.toJson(x).map((CanonicalActionType.TaskStop, _))
    case x: CanonicalShellCommandPatch => AtifJson.toJson(x).map((CanonicalActionType.ShellCommand, _))
    case x: CanonicalShellSendInputPatch => AtifJson.toJson(x).map((CanonicalActionType.ShellSendInput, _))
    case x: CanonicalScriptExec => AtifJson.toJson(x).map((CanonicalActionType.ScriptExec, _))
    case x: CanonicalFileReadPatch => AtifJson.toJson(x).map((CanonicalActionType.FileRead, _))
    case x: CanonicalFileWritePatch => AtifJson.toJson(x).map((CanonicalActionType.FileWrite, _))
    case x: CanonicalFileSearchPatch => AtifJson.toJson(x).map((CanonicalActionType.FileSearch, _))
    case x: CanonicalFileListPatch => AtifJson.toJson(x).map((CanonicalActionType.FileList, _))
    case x: CanonicalFileMovePatch => AtifJson.toJson(x).map((CanonicalActionType.FileMove, _))
    case x: CanonicalFileDeletePatch => AtifJson.toJson(x).map((CanonicalActionType.FileDelete, _))
    case x: CanonicalSearchPatch => AtifJson.toJson(x).map((CanonicalActionType.Search, _))
    case x: CanonicalWebFetchPatch => AtifJson.toJson(x).map((CanonicalActionType.WebFetch, _))
    case x: CanonicalSkillActivatePatch => AtifJson.toJson(x).map((CanonicalActionType.SkillActivate, _))
    case x: CanonicalSkillReferencePatch => AtifJson.toJson(x).map((CanonicalActionType.SkillReference, _))
    case x: CanonicalSkillScriptPatch => AtifJson.toJson(x).map((CanonicalActionType.SkillScript, _))
    case x: CanonicalGenerateMediaPatch => AtifJson.toJson(x).map((CanonicalActionType.GenerateMedia, _))
    case x: CanonicalExtensionPatch => AtifJson.toJson(x).map((CanonicalActionType.Extension, _))
    case x: CanonicalResourceDiscoveryPatch => AtifJson.toJson(x).map((CanonicalActionType.ResourceDiscovery, _))
    case _: CanonicalMultiPatch => Left("multi is encoded by CanonicalPatch")
