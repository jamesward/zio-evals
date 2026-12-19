package com.jamesward.zio_evals.atif

import zio.NonEmptyChunk
import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.{ fieldName, rejectExtraFields }
import AtifJson.given

// An extension namespace: a reverse-DNS domain ("com.example.tool") or an
// RFC 3986 URI ("https://example.com/ext"). The TCK's reading (its AMB-109):
// two or more dot-separated labels of letters, digits, `-` and `_`, starting
// with a letter; or a scheme, `:` and at least one URI character.
opaque type Namespace = String

object Namespace:
  private val ReverseDns = "[A-Za-z][A-Za-z0-9_-]*(\\.[A-Za-z0-9_-]+)+".r
  private val Uri        = "[A-Za-z][A-Za-z0-9+.-]*:[A-Za-z0-9._~:/?#\\[\\]@!$&'()*+,;=%-]+".r

  def from(value: String): Either[String, Namespace] =
    Either.cond(ReverseDns.matches(value) || Uri.matches(value), value,
      s"'$value' is not a reverse-DNS or URI namespace")

  extension (ns: Namespace) def value: String = ns

  given Schema[Namespace]              = Schema[String].transformOrFail(from, ns => Right(ns))
  given CanEqual[Namespace, Namespace] = CanEqual.derived

// Namespaced extension payloads, each a JSON object.
type Extensions = Map[Namespace, Json.Obj]

// How an object's own fields were truncated, offloaded or redacted, by local field path ("text", "arguments.api_key").
type ModifiedFields = Map[String, FieldModification]

@rejectExtraFields
final case class Principal(
    identifier: Option[NonEmptyString] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class ErrorInfo(
    code: Option[String] = None,
    message: Option[String] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// Where a blob is: by its digest, at a URI, or both.
enum BlobLocation derives CanEqual:
  case Digest(digest: Sha256Urn)
  case Uri(uri: NonEmptyString)
  case Both(digest: Sha256Urn, uri: NonEmptyString)

  def digestOption: Option[Sha256Urn] = this match
    case Digest(d)  => Some(d)
    case Uri(_)     => None
    case Both(d, _) => Some(d)

  def uriOption: Option[NonEmptyString] = this match
    case Digest(_)  => None
    case Uri(u)     => Some(u)
    case Both(_, u) => Some(u)

object BlobLocation:
  def of(digest: Option[Sha256Urn], uri: Option[NonEmptyString]): Either[String, BlobLocation] =
    (digest, uri) match
      case (Some(d), Some(u)) => Right(Both(d, u))
      case (Some(d), None)    => Right(Digest(d))
      case (None, Some(u))    => Right(Uri(u))
      case (None, None)       => Left("a blob reference needs digest or uri")

// A payload stored outside the document.
final case class BlobReference(
    location: BlobLocation,
    mediaType: MediaType,
    sizeBytes: Option[Bytes] = None,
    filename: Option[String] = None,
) derives CanEqual

object BlobReference:
  @rejectExtraFields
  private final case class Wire(
      digest: Option[Sha256Urn] = None,
      uri: Option[NonEmptyString] = None,
      @fieldName("media_type") mediaType: MediaType,
      @fieldName("size_bytes") sizeBytes: Option[Bytes] = None,
      filename: Option[String] = None,
  ) derives Schema

  given Schema[BlobReference] = Schema[Wire].transformOrFail(
    w => BlobLocation.of(w.digest, w.uri).map(BlobReference(_, w.mediaType, w.sizeBytes, w.filename)),
    b => Right(Wire(b.location.digestOption, b.location.uriOption, b.mediaType, b.sizeBytes, b.filename)),
  )

// The file behind a media content part.
final case class MediaSource(
    location: BlobLocation,
    mediaType: MediaType,
    sizeBytes: Option[Bytes] = None,
    filename: Option[String] = None,
    durationSec: Option[Seconds] = None,
) derives CanEqual

object MediaSource:
  @rejectExtraFields
  private final case class Wire(
      digest: Option[Sha256Urn] = None,
      uri: Option[NonEmptyString] = None,
      @fieldName("media_type") mediaType: MediaType,
      @fieldName("size_bytes") sizeBytes: Option[Bytes] = None,
      filename: Option[String] = None,
      @fieldName("duration_sec") durationSec: Option[Seconds] = None,
  ) derives Schema

  given Schema[MediaSource] = Schema[Wire].transformOrFail(
    w => BlobLocation.of(w.digest, w.uri).map(MediaSource(_, w.mediaType, w.sizeBytes, w.filename, w.durationSec)),
    m => Right(Wire(m.location.digestOption, m.location.uriOption, m.mediaType, m.sizeBytes, m.filename, m.durationSec)),
  )

@rejectExtraFields
final case class TruncationInfo(
    @fieldName("original_bytes") originalBytes: Option[Bytes] = None,
    strategy: Option[TruncationStrategy] = None,
    blob: Option[BlobReference] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class RedactionInfo(
    strategy: Option[RedactionStrategy] = None,
    reason: Option[RedactionReason] = None,
    code: Option[String] = None,
    count: Option[PositiveCount] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// What happened to one field: at least one of truncation, redactions or extensions.
enum FieldModification derives CanEqual:
  case Truncated(truncation: TruncationInfo, redactions: Option[NonEmptyChunk[RedactionInfo]], extensions: Option[Extensions])
  case Redacted(redactions: NonEmptyChunk[RedactionInfo], extensions: Option[Extensions])
  case Extended(extensions: Extensions)

object FieldModification:
  @rejectExtraFields
  private final case class Wire(
      truncation: Option[TruncationInfo] = None,
      redactions: Option[NonEmptyChunk[RedactionInfo]] = None,
      extensions: Option[Extensions] = None,
  ) derives Schema

  given Schema[FieldModification] = Schema[Wire].transformOrFail(
    {
      case Wire(Some(t), r, e)   => Right(Truncated(t, r, e))
      case Wire(None, Some(r), e) => Right(Redacted(r, e))
      case Wire(None, None, Some(e)) => Right(Extended(e))
      case Wire(None, None, None) => Left("a field modification sets truncation, redactions or extensions")
    },
    {
      case Truncated(t, r, e) => Right(Wire(Some(t), r, e))
      case Redacted(r, e)     => Right(Wire(None, Some(r), e))
      case Extended(e)        => Right(Wire(None, None, Some(e)))
    },
  )

@rejectExtraFields
final case class ReasoningContent(
    text: Option[String] = None,
    summarized: Option[Boolean] = None,
    signature: Option[String] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class Citation(
    uri: Option[String] = None,
    title: Option[String] = None,
    @fieldName("cited_text") citedText: Option[String] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// A step that compacts, truncates or injects context.
@rejectExtraFields
final case class CompactionInfo(
    trigger: Option[CompactionTrigger] = None,
    boundary: Option[CompactionBoundary] = None,
    @fieldName("event_id_start") eventIdStart: Option[String] = None,
    @fieldName("event_id_end") eventIdEnd: Option[String] = None,
    @fieldName("step_id_start") stepIdStart: Option[StepId] = None,
    @fieldName("step_id_end") stepIdEnd: Option[StepId] = None,
    summary: Option[String] = None,
    @fieldName("tokens_before") tokensBefore: Option[Tokens] = None,
    @fieldName("tokens_after") tokensAfter: Option[Tokens] = None,
    @fieldName("compaction_trajectory_id") compactionTrajectoryId: Option[String] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

@rejectExtraFields
final case class ApprovalInfo(
    decision: ApprovalDecision,
    authority: ApprovalAuthority,
    reason: Option[String] = None,
    reviewer: Option[String] = None,
    @fieldName("decision_time") decisionTime: Option[Timestamp] = None,
    extensions: Option[Extensions] = None,
) derives Schema, CanEqual

// An out-of-band record (`extension` lines): data in a namespace's schema.
@rejectExtraFields
final case class ExtensionPayload(namespace: Namespace, data: Json.Obj) derives Schema, CanEqual
