package com.jamesward.zio_evals
package cli

import zio.schema.*
import zio.schema.annotation.{directDynamicMapping, fieldName}

// Parses the ACP events emitted by `kiro-cli chat --output-format stream-json`.
// Tool calls are upserts keyed by `toolCallId`: the first tool event becomes a
// backend-neutral ToolCall and the first terminal update becomes its ToolResult.
object KiroStreamJson:

  private given rawJsonSchema: Schema[DynamicValue] =
    Schema.dynamicValue.annotate(directDynamicMapping())

  // `offsetsMs`: when each event's line arrived, in ms since the run started
  // (`startedAt`), when the lines were read as they arrived (see `parseLines`).
  final case class Parsed(
      events:     List[TranscriptEvent],
      finalText:  String,
      durationMs: Option[Long],
      offsetsMs:  Option[Vector[Long]] = None,
      startedAt:  Option[java.time.Instant] = None,
  )

  private type Timed = (TranscriptEvent, Option[Long])

  private final case class WireKiroMeta(
      toolName: Option[String]
  ) derives Schema

  private final case class WireMeta(
      kiro: Option[WireKiroMeta]
  ) derives Schema

  private final case class WireUpdate(
      sessionUpdate: String,
      toolCallId:    Option[String],
      name:          Option[String],
      title:         Option[String],
      status:        Option[String],
      rawInput:      Option[DynamicValue],
      rawOutput:     Option[DynamicValue],
      content:       Option[DynamicValue],
      @fieldName("_meta") meta: Option[WireMeta],
  ) derives Schema

  private final case class WireData(
      finalText:      Option[String],
      status:         Option[String],
      message:        Option[String],
      update:         Option[WireUpdate],
      turnDurationMs: Option[Long],
  ) derives Schema

  private final case class WireLine(
      @fieldName("type") kind: String,
      data: WireData,
  ) derives Schema

  private final case class ToolState(
      name:      Option[String] = None,
      rawInput:  Option[DynamicValue] = None,
      rawOutput: Option[DynamicValue] = None,
      content:   Option[DynamicValue] = None,
  ):
    def merge(update: WireUpdate): ToolState =
      ToolState(
        update.meta.flatMap(_.kiro).flatMap(_.toolName).orElse(update.name).orElse(name),
        update.rawInput.orElse(rawInput),
        update.rawOutput.orElse(rawOutput),
        update.content.orElse(content),
      )

  private def rawJson(value: DynamicValue): String =
    EvalCodecs.encode(value)

  private def renderContent(value: DynamicValue): String =
    value match
      case DynamicValue.Primitive(text: String, _) => text
      case DynamicValue.Sequence(values)           => values.toList.map(renderContent).filter(_.nonEmpty).mkString("\n")
      case record @ DynamicValue.Record(_, fields) =>
        fields.collectFirst {
          case ("text", DynamicValue.Primitive(text: String, _)) => text
          case ("content", nested)                               => renderContent(nested)
        }.getOrElse(rawJson(record))
      case other => rawJson(other)

  // A run of chunks is one event, at its first chunk's time.
  private def coalesceChunks(events: List[Timed]): List[Timed] =
    events.foldRight(List.empty[Timed]) {
      case ((TranscriptEvent.AgentMessage(left), at), (TranscriptEvent.AgentMessage(right), _) :: tail) =>
        (TranscriptEvent.AgentMessage(left + right) -> at) :: tail
      case ((TranscriptEvent.Thinking(left), at), (TranscriptEvent.Thinking(right), _) :: tail) =>
        (TranscriptEvent.Thinking(left + right) -> at) :: tail
      case (event, tail) => event :: tail
    }

  private def streamEvents(timedUpdates: List[(WireUpdate, Option[Long])]): List[Timed] =
    val updates = timedUpdates.map(_._1)
    val identifiedTools = updates.zipWithIndex.collect {
      case (update, index) if update.sessionUpdate == "tool_call" || update.sessionUpdate == "tool_call_update" =>
        update.toolCallId.getOrElse(s"(tool-$index)") -> update
    }
    val finalStates = identifiedTools.foldLeft(Map.empty[String, ToolState]) { case (states, (id, update)) =>
      states.updated(id, states.getOrElse(id, ToolState()).merge(update))
    }

    val (_, _, _, events) = timedUpdates.zipWithIndex.foldLeft(
      (Set.empty[String], Set.empty[String], 0, List.empty[Timed])
    ) {
      case ((called, completed, anonymousIndex, events), ((update, at), index)) =>
        update.sessionUpdate match
          case "agent_message_chunk" =>
            val chunk = update.content.map(renderContent).filter(_.nonEmpty).map(t => TranscriptEvent.AgentMessage(t) -> at).toList
            (called, completed, anonymousIndex, events ++ chunk)
          case "agent_thought_chunk" =>
            val chunk = update.content.map(renderContent).filter(_.nonEmpty).map(t => TranscriptEvent.Thinking(t) -> at).toList
            (called, completed, anonymousIndex, events ++ chunk)
          case "tool_call" | "tool_call_update" =>
            val id    = update.toolCallId.getOrElse(s"(tool-$index)")
            val state = finalStates(id)
            val name  = state.name.getOrElse("(tool)")
            val callEvents =
              if called(id) then Nil
              else List(TranscriptEvent.ToolCall(name, state.rawInput.map(rawJson).getOrElse("{}")) -> at)
            val terminal = update.status.exists(s => s == "completed" || s == "failed")
            val resultEvents =
              if !terminal || completed(id) then Nil
              else
                val text = state.rawOutput.orElse(state.content).map(renderContent).getOrElse("")
                List(TranscriptEvent.ToolResult(name, text, update.status.contains("failed")) -> at)
            (called + id, if terminal then completed + id else completed, anonymousIndex + 1, events ++ callEvents ++ resultEvents)
          case _ => (called, completed, anonymousIndex, events)
    }
    coalesceChunks(events)

  def parse(stdout: String): Either[String, Parsed] =
    parseLines(stdout.linesIterator.map(_ -> None).toList)

  // Lines, each with when it arrived (ms since the run started) when they were read as they arrived.
  def parseLines(rawLines: List[(String, Option[Long])]): Either[String, Parsed] =
    val timedLines = rawLines
      .map((line, at) => (line.trim, at))
      .filter(_._1.nonEmpty)
      .flatMap((line, at) => EvalCodecs.decode[WireLine](line).toOption.map(_ -> at))
    val lines = timedLines.map(_._1)

    val terminal = lines.reverse.collectFirst {
      case line if line.kind == "runFinished" && line.data.status.contains("success") =>
        line.data.finalText.filter(_.nonEmpty).toRight("kiro-cli runFinished contained no finalText")
      case line if line.kind == "runError" =>
        Left(line.data.message.getOrElse("kiro-cli reported runError"))
    }.getOrElse(Left("kiro-cli stream-json contained no runFinished/runError event"))

    terminal.map { answer =>
      val streamed = streamEvents(timedLines.flatMap((line, at) => line.data.update.map(_ -> at)))
      val streamedAnswer = streamed.collect { case (TranscriptEvent.AgentMessage(text), _) => text }.mkString
      val events =
        if streamedAnswer == answer then streamed
        else streamed :+ (TranscriptEvent.AgentMessage(answer) -> timedLines.lastOption.flatMap(_._2))
      val durationMs = lines.reverseIterator.flatMap(_.data.turnDurationMs).nextOption()
      val offsets = events.foldRight[Option[List[Long]]](Some(Nil))((event, acc) => event._2.flatMap(at => acc.map(at :: _)))
      Parsed(events.map(_._1), answer, durationMs, offsets.map(_.toVector))
    }

  // Compatibility helper for callers that only need the terminal answer.
  def finalText(stdout: String): Either[String, String] =
    parse(stdout).map(_.finalText)
