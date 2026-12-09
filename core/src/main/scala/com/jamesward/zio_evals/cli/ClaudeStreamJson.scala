package com.jamesward.zio_evals
package cli

import java.time.{ Duration, Instant }
import scala.util.Try
import zio.json.EncoderOps
import zio.json.ast.Json
import zio.schema.*
import zio.schema.annotation.{directDynamicMapping, fieldName}

// Typed parser for `claude -p --output-format stream-json --verbose` JSONL.
// Known protocol envelopes/blocks are Schema-derived records; arbitrary tool
// payloads/results use Schema `DynamicValue` with direct JSON mapping. `Json`
// remains only at the public structured-output boundary required by AgentLoop.
object ClaudeStreamJson:

  // Arbitrary tool payload/result/structured-output JSON, encoded and decoded
  // as natural JSON instead of the `DynamicValue` ADT representation.
  private given rawJsonSchema: Schema[DynamicValue] =
    Schema.dynamicValue.annotate(directDynamicMapping())

  final case class FinalResult(
      result:           String,
      numTurns:         Int,
      durationMs:       Long,
      inputTokens:      Long,
      outputTokens:     Long,
      totalCostUsd:     Double,
      isError:          Boolean,
      errorDetail:      Option[String],
      structuredOutput: Option[Json],
      cacheReadTokens:     Long = 0,
      cacheCreationTokens: Long = 0,
      sessionId:           Option[String] = None,
  )

  // `offsetsMs`: when each event's line arrived, in ms since the run started
  // (`startedAt`), when the lines were read as they arrived (see `parseLines`).
  // `model`: the model the run used, from its `system` `init` line.
  final case class Parsed(
      events:      List[TranscriptEvent],
      finalResult: Option[FinalResult],
      offsetsMs:   Option[Vector[Long]] = None,
      startedAt:   Option[Instant] = None,
      model:       Option[String] = None,
  ):
    // What the run used: the result line's totals, or, for a run still going
    // (no result line yet), the sum of its LLM calls so far.
    def usage: RunUsage = finalResult.fold(events.collect { case TranscriptEvent.LlmCall(u) => u }.foldLeft(RunUsage.zero)(_ + _))(r =>
      RunUsage(r.inputTokens, r.outputTokens, r.cacheReadTokens, r.cacheCreationTokens, r.totalCostUsd)
    )

    // When the events happened, when the run's start and every event's time are known.
    def timeline: Option[Timeline] = startedAt.zip(offsetsMs).map(Timeline(_, _))

  private final case class WireIteration(
      @fieldName("input_tokens") inputTokens:                         Option[Long],
      @fieldName("cache_read_input_tokens") cacheReadInputTokens:     Option[Long],
      @fieldName("cache_creation_input_tokens") cacheCreatedTokens:   Option[Long],
      @fieldName("output_tokens") outputTokens:                       Option[Long],
  ) derives Schema

  // `iterations` (on the result line): each API call's usage, in order.
  private final case class WireUsage(
      @fieldName("input_tokens") inputTokens:                         Option[Long],
      @fieldName("cache_read_input_tokens") cacheReadInputTokens:     Option[Long],
      @fieldName("cache_creation_input_tokens") cacheCreatedTokens:   Option[Long],
      @fieldName("output_tokens") outputTokens:                       Option[Long],
      iterations:                                                     Option[List[WireIteration]] = None,
  ) derives Schema

  private final case class WireBlock(
      @fieldName("type") kind:       String,
      text:                          Option[String],
      thinking:                      Option[String],
      name:                          Option[String],
      input:                         Option[DynamicValue],
      content:                       Option[DynamicValue],
      @fieldName("is_error") isError: Option[Boolean],
      id:                            Option[String] = None,
      @fieldName("tool_use_id") toolUseId: Option[String] = None,
  ) derives Schema

  // One API message; its content blocks may come in several lines, each with the message's id and usage.
  private final case class WireMessage(
      content: List[WireBlock],
      id:      Option[String] = None,
      usage:   Option[WireUsage] = None,
  ) derives Schema

  private final case class WireLine(
      @fieldName("type") kind:                         String,
      subtype:                                         Option[String],
      message:                                         Option[WireMessage],
      result:                                          Option[String],
      @fieldName("num_turns") numTurns:                Option[Int],
      @fieldName("duration_ms") durationMs:             Option[Long],
      @fieldName("is_error") isError:                  Option[Boolean],
      usage:                                            Option[WireUsage],
      @fieldName("total_cost_usd") totalCostUsd:        Option[Double],
      @fieldName("structured_output") structuredOutput: Option[DynamicValue],
      @fieldName("session_id") sessionId:               Option[String],
      timestamp:                                        Option[String] = None,
      model:                                            Option[String] = None,
  ) derives Schema

  private def rawJson(value: DynamicValue): String =
    EvalCodecs.encode(value)

  private def renderContent(value: DynamicValue): String =
    value match
      case DynamicValue.Primitive(text: String, _) => text
      case DynamicValue.Sequence(values) =>
        values.toList.map {
          case record @ DynamicValue.Record(_, fields) =>
            fields.collectFirst {
              case ("text", DynamicValue.Primitive(text: String, _)) => text
            }.getOrElse(rawJson(record))
          case other => rawJson(other)
        }.mkString("\n")
      case other => rawJson(other)

  // A tool result is named for its tool use (by id), so it matches its call.
  private def blockEvent(toolNames: Map[String, String])(block: WireBlock): List[TranscriptEvent] =
    block.kind match
      case "text" =>
        block.text.filter(_.nonEmpty).map(TranscriptEvent.AgentMessage.apply).toList
      case "thinking" =>
        block.thinking.filter(_.nonEmpty).map(TranscriptEvent.Thinking.apply).toList
      case "redacted_thinking" =>
        List(TranscriptEvent.Thinking("(redacted)"))
      case "tool_use" | "server_tool_use" | "mcp_tool_use" =>
        List(TranscriptEvent.ToolCall(block.name.getOrElse("(tool)"), block.input.map(rawJson).getOrElse("{}")))
      case "tool_result" | "web_search_tool_result" =>
        val name = block.toolUseId.flatMap(toolNames.get).getOrElse("(result)")
        List(TranscriptEvent.ToolResult(name, block.content.map(renderContent).getOrElse(""), block.isError.contains(true)))
      case _ => Nil

  private def lineEvents(toolNames: Map[String, String])(line: WireLine): List[TranscriptEvent] =
    line.kind match
      case "assistant" | "user" => line.message.toList.flatMap(_.content.flatMap(blockEvent(toolNames)))
      case _                      => Nil

  // ATIF's (and AgentRunResult's) input tokens include both cache counts; Claude's leave them out.
  private def runUsage(input: Option[Long], cacheRead: Option[Long], cacheCreation: Option[Long], output: Option[Long]): RunUsage =
    val read = cacheRead.getOrElse(0L)
    val created = cacheCreation.getOrElse(0L)
    RunUsage(input.getOrElse(0L) + read + created, output.getOrElse(0L), read, created)

  private def runUsage(usage: WireUsage): RunUsage =
    runUsage(usage.inputTokens, usage.cacheReadInputTokens, usage.cacheCreatedTokens, usage.outputTokens)

  private def runUsage(usage: WireIteration): RunUsage =
    runUsage(usage.inputTokens, usage.cacheReadInputTokens, usage.cacheCreatedTokens, usage.outputTokens)

  // An assistant line's usage is as of the message's start (its output tokens
  // are a few); the result line's `iterations` are each call's in full. They
  // replace the lines' when there is one per call.
  private def withIterations(events: List[(TranscriptEvent, Option[Long])], result: Option[WireLine]): List[(TranscriptEvent, Option[Long])] =
    val iterations = result.flatMap(_.usage).flatMap(_.iterations).getOrElse(Nil)
    val calls = events.count { case (TranscriptEvent.LlmCall(_), _) => true; case _ => false }
    if iterations.isEmpty || iterations.length != calls then events
    else
      events.foldLeft((List.empty[(TranscriptEvent, Option[Long])], iterations)) {
        case ((done, next :: rest), (TranscriptEvent.LlmCall(_), at)) => (done :+ (TranscriptEvent.LlmCall(runUsage(next)) -> at), rest)
        case ((done, rest), event)                                     => (done :+ event, rest)
      }._1

  // The line's events, then, on the last line of an API message, that LLM call's usage.
  private def eventsOf(toolNames: Map[String, String])(line: WireLine, next: Option[WireLine]): List[TranscriptEvent] =
    def messageId(l: WireLine) = Option.when(l.kind == "assistant")(l.message.flatMap(_.id)).flatten
    val ended = messageId(line).filter(id => !next.flatMap(messageId).contains(id))
    lineEvents(toolNames)(line) ++ ended.flatMap(_ => line.message.flatMap(_.usage)).map(u => TranscriptEvent.LlmCall(runUsage(u)))

  private def finalResult(line: WireLine): FinalResult =
    val usage = line.usage
    val input = usage.flatMap(_.inputTokens).getOrElse(0L) +
      usage.flatMap(_.cacheReadInputTokens).getOrElse(0L) +
      usage.flatMap(_.cacheCreatedTokens).getOrElse(0L)
    val rawError = line.isError.contains(true)
    val failed   = rawError || line.subtype.exists(_ != "success")
    FinalResult(
      result           = line.result.getOrElse(""),
      numTurns         = line.numTurns.getOrElse(0),
      durationMs       = line.durationMs.getOrElse(0L),
      inputTokens      = input,
      outputTokens     = usage.flatMap(_.outputTokens).getOrElse(0L),
      totalCostUsd     = line.totalCostUsd.getOrElse(0.0),
      isError          = failed,
      errorDetail      = if failed then line.result.orElse(line.subtype) else None,
      structuredOutput = line.structuredOutput
                           .flatMap(value => Json.decoder.decodeJson(rawJson(value)).toOption)
                           .collect { case obj: Json.Obj => obj },
      cacheReadTokens     = usage.flatMap(_.cacheReadInputTokens).getOrElse(0L),
      cacheCreationTokens = usage.flatMap(_.cacheCreatedTokens).getOrElse(0L),
      sessionId           = line.sessionId,
    )

  def parse(stdout: String, startedAt: Option[Instant] = None): Parsed =
    parseLines(stdout.linesIterator.map(_ -> None).toList, startedAt)

  // Lines, each with when it arrived (ms since the run started at `startedAt`)
  // when they were read as they arrived. A line's own `timestamp` (Claude's
  // message lines have one) is its time when the run's start is known.
  def parseLines(lines: List[(String, Option[Long])], startedAt: Option[Instant] = None): Parsed =
    def own(line: WireLine): Option[Long] =
      startedAt.zip(line.timestamp.flatMap(t => Try(Instant.parse(t)).toOption)).map((start, at) => Duration.between(start, at).toMillis)
    val decoded = lines
      .map((line, at) => (line.trim, at))
      .filter(_._1.nonEmpty)
      .flatMap((line, at) => EvalCodecs.decode[WireLine](line).toOption.map(wire => wire -> own(wire).orElse(at)))
    val toolNames = (for
      (line, _) <- decoded
      block     <- line.message.toList.flatMap(_.content)
      id        <- block.id
      name      <- block.name
    yield id -> name).toMap
    val nexts = decoded.drop(1).map(next => Some(next._1)) :+ None
    val resultLine = decoded.map(_._1).reverse.find(_.kind == "result")
    val timed = withIterations(
      decoded.zip(nexts).flatMap { case ((line, at), next) => eventsOf(toolNames)(line, next).map(_ -> at) },
      resultLine,
    )
    Parsed(
      events      = timed.map(_._1),
      finalResult = resultLine.map(finalResult),
      offsetsMs   = timed.foldRight[Option[List[Long]]](Some(Nil))((event, acc) => event._2.flatMap(at => acc.map(at :: _))).map(_.toVector),
      startedAt   = startedAt,
      model       = decoded.map(_._1).find(l => l.kind == "system" && l.subtype.contains("init")).flatMap(_.model),
    )
