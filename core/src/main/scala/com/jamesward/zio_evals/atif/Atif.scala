package com.jamesward.zio_evals.atif

import zio.json.JsonEncoder
import zio.json.ast.Json
import zio.schema.Schema
import zio.schema.codec.JsonCodec
import com.jamesward.zio_evals.atif.v1.V1

// A read ATIF document: a trajectories document (consolidated, and what v1
// documents upgrade to) or an events document (a runtime stream).
type AtifDocument = TrajectoriesDocument | EventsDocument

// Reads and writes ATIF v2 documents (https://github.com/harbor-framework/atif, spec/v2.0/SPEC.md):
// newline-delimited JSON whose line 1 is a `meta` record.
object Atif:

  private val recordEncoder: JsonEncoder[AtifRecord] = JsonCodec.jsonEncoder(AtifJson.config)(Schema[AtifRecord])

  // An ATIF v2 document, checked against the spec: a `Right` is a valid document.
  def read(text: String): Checked[AtifDocument] = AtifReader.read(text)

  // Any ATIF file, by the spec's format detection (ATIF v1.x to v2.0 Migration):
  // a v2 document, or a v1 trajectory upgraded to a v2 trajectories document.
  // `trajectoryId` names a v1 trajectory that has neither `trajectory_id` nor `session_id`.
  def readAny(text: String, trajectoryId: Option[TrajectoryId] = None): Checked[AtifDocument] =
    detect(text) match
      case Format.V2 => read(text)
      case Format.V1 =>
        V1.decode(text).flatMap(V1Upgrade.upgrade(_, trajectoryId)) match
          case Right(document) => Checked(Right(document), Nil)
          case Left(error)     => Checked(Left(zio.NonEmptyChunk(AtifViolation("", error))), Nil)

  // A trajectories document from any ATIF file (an events document isn't consolidated here).
  def decode(text: String): Either[String, TrajectoriesDocument] =
    readAny(text).result.left.map(_.map(_.render).mkString("; ")).flatMap {
      case document: TrajectoriesDocument => Right(document)
      case _: EventsDocument              => Left("an events document, not a trajectories document")
    }

  private enum Format derives CanEqual:
    case V1, V2

  // Line 1 a JSON object with `type` (`meta`, or `event` for a headerless stream) is v2; anything else is v1.
  private def detect(text: String): Format =
    import zio.json.*
    text.linesIterator.find(!_.isBlank).flatMap(_.fromJson[Json.Obj].toOption) match
      case Some(first) => if first.fields.exists(_._1 == "type") then Format.V2 else Format.V1
      case None        => if text.isBlank then Format.V2 else Format.V1

  def encode(document: TrajectoriesDocument): String =
    val meta = AtifRecord.Meta(DocumentMeta(document.schemaVersion, DocumentType.Trajectories, document.createTime,
      document.manifest, document.extensions))
    val sessions = document.sessions.map(s => AtifRecord.Session(s.id, s.session))
    val trajectories = document.trajectories.flatMap { t =>
      AtifRecord.Trajectory(t.sessionId, t.id, t.trajectory) :: t.steps.map(AtifRecord.Step(t.sessionId, t.id, _))
    }
    lines(meta :: sessions ++ trajectories ++ document.extensionRecords.map(extensionRecord))

  def encode(document: EventsDocument): String =
    val meta = AtifRecord.Meta(DocumentMeta(document.schemaVersion, DocumentType.Events, document.createTime,
      None, document.extensions))
    lines(meta :: document.records.map {
      case EventsRecord.Event(EventScope.OfSession(s), event)       => AtifRecord.Event(Some(s), None, event)
      case EventsRecord.Event(EventScope.OfTrajectory(t, s), event) => AtifRecord.Event(s, Some(t), event)
      case EventsRecord.Extension(entry)                            => extensionRecord(entry)
    })

  private def extensionRecord(entry: ExtensionEntry): AtifRecord =
    AtifRecord.Extension(entry.sessionId, entry.trajectoryId, entry.extension)

  private def lines(records: List[AtifRecord]): String =
    records.map(r => recordEncoder.encodeJson(r, None).toString).mkString("", "\n", "\n")
