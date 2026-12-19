package com.jamesward.zio_evals.atif

import zio.schema.{ derived, Schema }
import zio.schema.annotation.{ caseName, discriminatorName, fieldName, rejectExtraFields }
import AtifJson.given

// `ATIF-v2.<minor>`. This library models v2.0; a document of a later minor
// version is read when it uses only v2.0's names.
opaque type SchemaVersion = Int

object SchemaVersion:
  val V2_0: SchemaVersion = 0

  private val Pattern = "ATIF-v2\\.(0|[1-9][0-9]*)".r

  def parse(wire: String): Either[String, SchemaVersion] = wire match
    case Pattern(minor) => minor.toIntOption.toRight(s"'$wire' has too large a minor version")
    case _              => Left(s"'$wire' is not ATIF-v2.<minor>")

  extension (v: SchemaVersion)
    def minor: Int     = v
    def wire: String   = s"ATIF-v2.$v"

  given Schema[SchemaVersion]                  = Schema[String].transformOrFail(parse, v => Right(v.wire))
  given CanEqual[SchemaVersion, SchemaVersion] = CanEqual.derived

// A trajectories document: consolidated sessions, trajectories (each with its
// steps), and out-of-band extension records. A reader accepts records in any
// valid order; `Atif.encode` writes sessions first, then each trajectory
// followed by its steps, then the extension records.
final case class TrajectoriesDocument(
    trajectories: List[TrajectoryEntry],
    sessions: List[SessionEntry] = Nil,
    extensionRecords: List[ExtensionEntry] = Nil,
    createTime: Option[Timestamp] = None,
    manifest: Option[DocumentManifest] = None,
    extensions: Option[Extensions] = None,
    schemaVersion: SchemaVersion = SchemaVersion.V2_0,
) derives CanEqual:
  def trajectory(id: TrajectoryId): Option[TrajectoryEntry] = trajectories.find(_.id == id)

  // Trajectories with no parent in this document.
  def roots: List[TrajectoryEntry] =
    trajectories.filter(_.trajectory.parentTrajectoryId.forall(p => trajectory(p).isEmpty))

  def children(id: TrajectoryId): List[TrajectoryEntry] =
    trajectories.filter(_.trajectory.parentTrajectoryId.contains(id))

final case class TrajectoryEntry(
    id: TrajectoryId,
    trajectory: Trajectory,
    steps: List[Step] = Nil,
    sessionId: Option[SessionId] = None,
) derives CanEqual

final case class SessionEntry(id: SessionId, session: Session) derives CanEqual

final case class ExtensionEntry(
    extension: ExtensionPayload,
    sessionId: Option[SessionId] = None,
    trajectoryId: Option[TrajectoryId] = None,
) derives CanEqual

// An events document: the append-only stream a running agent emits, in order.
final case class EventsDocument(
    records: List[EventsRecord],
    createTime: Option[Timestamp] = None,
    extensions: Option[Extensions] = None,
    schemaVersion: SchemaVersion = SchemaVersion.V2_0,
) derives CanEqual

enum EventsRecord derives CanEqual:
  case Event(scope: EventScope, event: TrajectoryEvent)
  case Extension(entry: ExtensionEntry)

// Which session or trajectory an event belongs to: a `{ session }` patch names only its session.
enum EventScope derives CanEqual:
  case OfSession(sessionId: SessionId)
  case OfTrajectory(trajectoryId: TrajectoryId, sessionId: Option[SessionId] = None)

// A head-of-file preview of the document's sessions and trajectories.
final case class DocumentManifest(
    sessions: List[ManifestSession] = Nil,
    trajectories: List[ManifestTrajectoryEntry] = Nil,
) derives CanEqual

final case class ManifestSession(id: SessionId, session: Session) derives CanEqual

final case class ManifestTrajectoryEntry(
    id: TrajectoryId,
    trajectory: ManifestTrajectory,
    sessionId: Option[SessionId] = None,
) derives CanEqual

object DocumentManifest:
  @discriminatorName("type")
  private enum SessionWire derives Schema:
    @caseName("session") @rejectExtraFields case Session(
        @fieldName("session_id") sessionId: SessionId,
        session: com.jamesward.zio_evals.atif.Session,
    )

  @discriminatorName("type")
  private enum TrajectoryWire derives Schema:
    @caseName("trajectory") @rejectExtraFields case Trajectory(
        @fieldName("session_id") sessionId: Option[SessionId] = None,
        @fieldName("trajectory_id") trajectoryId: TrajectoryId,
        trajectory: ManifestTrajectory,
    )

  @rejectExtraFields
  private final case class Wire(sessions: List[SessionWire] = Nil, trajectories: List[TrajectoryWire] = Nil)
      derives Schema

  given Schema[DocumentManifest] = Schema[Wire].transform(
    w =>
      DocumentManifest(
        w.sessions.map { case SessionWire.Session(id, s) => ManifestSession(id, s) },
        w.trajectories.map { case TrajectoryWire.Trajectory(sid, id, t) => ManifestTrajectoryEntry(id, t, sid) },
      ),
    m =>
      Wire(
        m.sessions.map(s => SessionWire.Session(s.id, s.session)),
        m.trajectories.map(t => TrajectoryWire.Trajectory(t.sessionId, t.id, t.trajectory)),
      ),
  )

// A document's line 1.
@rejectExtraFields
private[atif] final case class DocumentMeta(
    @fieldName("schema_version") schemaVersion: SchemaVersion,
    @fieldName("document_type") documentType: DocumentType,
    @fieldName("create_time") createTime: Option[Timestamp] = None,
    manifest: Option[DocumentManifest] = None,
    extensions: Option[Extensions] = None,
) derives Schema

// One NDJSON line.
@discriminatorName("type")
private[atif] enum AtifRecord derives Schema:
  @caseName("meta") @rejectExtraFields case Meta(meta: DocumentMeta)
  @caseName("event") @rejectExtraFields case Event(
      @fieldName("session_id") sessionId: Option[SessionId] = None,
      @fieldName("trajectory_id") trajectoryId: Option[TrajectoryId] = None,
      event: TrajectoryEvent,
  )
  @caseName("session") @rejectExtraFields case Session(
      @fieldName("session_id") sessionId: SessionId,
      session: com.jamesward.zio_evals.atif.Session,
  )
  @caseName("trajectory") @rejectExtraFields case Trajectory(
      @fieldName("session_id") sessionId: Option[SessionId] = None,
      @fieldName("trajectory_id") trajectoryId: TrajectoryId,
      trajectory: com.jamesward.zio_evals.atif.Trajectory,
  )
  @caseName("step") @rejectExtraFields case Step(
      @fieldName("session_id") sessionId: Option[SessionId] = None,
      @fieldName("trajectory_id") trajectoryId: TrajectoryId,
      step: com.jamesward.zio_evals.atif.Step,
  )
  @caseName("extension") @rejectExtraFields case Extension(
      @fieldName("session_id") sessionId: Option[SessionId] = None,
      @fieldName("trajectory_id") trajectoryId: Option[TrajectoryId] = None,
      extension: ExtensionPayload,
  )
