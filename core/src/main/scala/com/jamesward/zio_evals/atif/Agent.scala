package com.jamesward.zio_evals.atif

import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.{ fieldName, rejectExtraFields }
import AtifJson.given

@rejectExtraFields
final case class ModelMetadata(
    name: Option[String] = None,
    provider: Option[String] = None,
    version: Option[String] = None,
    @fieldName("reasoning_effort") reasoningEffort: Option[String] = None,
    @fieldName("reasoning_budget") reasoningBudget: Option[NonNegativeNumber] = None,
    @fieldName("context_window_tokens") contextWindowTokens: Option[Tokens] = None,
    @fieldName("supported_modalities") supportedModalities: List[Modality] = Nil,
    parameters: Option[Json.Obj] = None,
    identifier: Option[Identifier] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class SkillDefinition(
    name: SkillName,
    description: Option[String] = None,
    version: Option[String] = None,
    uri: Option[String] = None,
    identifier: Option[Identifier] = None,
    `type`: Option[String] = None,
    source: Option[BlobReference] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class McpServerDefinition(
    name: McpServerName,
    transport: Option[String] = None,
    uri: Option[String] = None,
    command: Option[String] = None,
    args: List[String] = Nil,
    version: Option[String] = None,
    identifier: Option[Identifier] = None,
    tools: List[String] = Nil,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class SubagentDefinition(
    name: AgentName,
    description: Option[String] = None,
    @fieldName("model_name") modelName: Option[String] = None,
    @fieldName("system_instructions") systemInstructions: Option[String] = None,
    @fieldName("allowed_tools") allowedTools: List[String] = Nil,
    identifier: Option[Identifier] = None,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// A tool available to the agent; `input_schema` is a JSON Schema.
@rejectExtraFields
final case class ToolDefinition(
    name: ToolName,
    title: Option[String] = None,
    description: Option[String] = None,
    @fieldName("input_schema") inputSchema: Option[Json.Obj] = None,
    @fieldName("output_schema") outputSchema: Option[Json.Obj] = None,
    annotations: Option[Json.Obj] = None,
    executor: Option[ActionExecutor] = None,
    @fieldName("mcp_server") mcpServer: Option[String] = None,
    identifier: Option[Identifier] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// The agent harness and its configuration.
@rejectExtraFields
final case class AgentMetadata(
    name: AgentName,
    version: Option[String] = None,
    role: Option[String] = None,
    identifier: Option[Identifier] = None,
    model: Option[ModelMetadata] = None,
    @fieldName("system_instructions") systemInstructions: Option[String] = None,
    skills: List[SkillDefinition] = Nil,
    @fieldName("mcp_servers") mcpServers: List[McpServerDefinition] = Nil,
    subagents: List[SubagentDefinition] = Nil,
    tools: List[ToolDefinition] = Nil,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// Agent fields in a trajectory patch or a manifest entry: all of them optional.
@rejectExtraFields
final case class AgentMetadataPatch(
    name: Option[AgentName] = None,
    version: Option[String] = None,
    role: Option[String] = None,
    identifier: Option[Identifier] = None,
    model: Option[ModelMetadata] = None,
    @fieldName("system_instructions") systemInstructions: Option[String] = None,
    skills: List[SkillDefinition] = Nil,
    @fieldName("mcp_servers") mcpServers: List[McpServerDefinition] = Nil,
    subagents: List[SubagentDefinition] = Nil,
    tools: List[ToolDefinition] = Nil,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class SandboxMetadata(
    `type`: Option[String] = None,
    image: Option[String] = None,
    @fieldName("network_restricted") networkRestricted: Option[Boolean] = None,
    @fieldName("filesystem_restricted") filesystemRestricted: Option[Boolean] = None,
    @fieldName("writable_roots") writableRoots: List[String] = Nil,
    @fieldName("approval_mode") approvalMode: Option[String] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class VcsMetadata(
    system: Option[String] = None,
    @fieldName("repo_uri") repoUri: Option[String] = None,
    @fieldName("root_dir") rootDir: Option[String] = None,
    branch: Option[String] = None,
    commit: Option[String] = None,
    dirty: Option[Boolean] = None,
    diff: Option[BlobReference] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// A runtime environment or sandbox the agent's actions ran in.
@rejectExtraFields
final case class EnvironmentDefinition(
    name: Option[EnvironmentName] = None,
    os: Option[String] = None,
    @fieldName("os_version") osVersion: Option[String] = None,
    arch: Option[String] = None,
    cwd: Option[String] = None,
    shell: Option[String] = None,
    identifier: Option[Identifier] = None,
    sandbox: Option[SandboxMetadata] = None,
    vcs: Option[VcsMetadata] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// A trajectory's environments: names are required when there are several, and aren't repeated.
object Environments:
  def check(environments: List[EnvironmentDefinition]): Either[String, Unit] =
    val names = environments.flatMap(_.name)
    if environments.sizeIs > 1 && names.sizeIs < environments.size then
      Left("environments need names when there are several")
    else if names.distinct.sizeIs < names.size then Left("environment names are repeated")
    else Right(())
