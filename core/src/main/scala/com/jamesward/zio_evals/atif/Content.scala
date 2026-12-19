package com.jamesward.zio_evals.atif

import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.{ caseName, fieldName, rejectExtraFields }
import AtifJson.given

// One block of a step's `content`: what the model or user produced, or a
// marker where an action of the step was invoked. An action's `output` has
// only `OutputPart`s.
sealed trait ContentPart:
  def modifiedFields: Option[ModifiedFields]
  def extensions: Option[Extensions]

enum MediaKind derives CanEqual:
  case Image, Audio, Video, Document

  // A media part's `source.media_type` fits its kind: `image/*`, `audio/*`, `video/*`, anything else for a document.
  def fits(mediaType: MediaType): Boolean =
    val m = mediaType.value.toLowerCase(java.util.Locale.ROOT)
    def under(prefix: String) = m.startsWith(prefix)
    this match
      case Image    => under("image/")
      case Audio    => under("audio/")
      case Video    => under("video/")
      case Document => !(under("image/") || under("audio/") || under("video/"))

object MediaKind:
  def of(mediaType: MediaType): MediaKind = values.find(k => k != Document && k.fits(mediaType)).getOrElse(Document)

enum OutputPart extends ContentPart derives CanEqual:
  case Text(text: String, modifiedFields: Option[ModifiedFields] = None, extensions: Option[Extensions] = None)
  case Reasoning(
      reasoning: ReasoningContent,
      modifiedFields: Option[ModifiedFields] = None,
      extensions: Option[Extensions] = None,
  )
  case Data(data: Json.Obj, modifiedFields: Option[ModifiedFields] = None, extensions: Option[Extensions] = None)
  case Media(
      kind: MediaKind,
      source: MediaSource,
      modifiedFields: Option[ModifiedFields] = None,
      extensions: Option[Extensions] = None,
  )

// Where in a step's content one of its actions was invoked.
final case class ActionMarker(
    actionId: ActionId,
    modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) extends ContentPart derives CanEqual

object ContentPart:
  given CanEqual[ContentPart, ContentPart] = CanEqual.derived

  // Consolidated parts (trajectories documents) carry `type`.
  val consolidatedSchema: Schema[ContentPart] = schema(typeRequired = true)

  // Parts of events documents may leave `type` out: it's inferred from the payload.
  val eventSchema: Schema[ContentPart] = schema(typeRequired = false)

  private def schema(typeRequired: Boolean): Schema[ContentPart] =
    Schema[PartWire].transformOrFail(_.toPart(typeRequired, output = false), w => Right(PartWire.of(w)))

// Which schema a model uses depends on its document type, so neither is a
// given here: each model's companion picks one.
object OutputPart:
  val consolidatedSchema: Schema[OutputPart] = schema(typeRequired = true)

  val eventSchema: Schema[OutputPart] = schema(typeRequired = false)

  private def schema(typeRequired: Boolean): Schema[OutputPart] =
    Schema[PartWire].transformOrFail(
      _.toPart(typeRequired, output = true).flatMap {
        case part: OutputPart => Right(part)
        case _: ActionMarker  => Left("action parts are not allowed in Action.output")
      },
      p => Right(PartWire.of(p)),
    )

private enum PartType derives Schema, CanEqual:
  @caseName("text") case Text
  @caseName("reasoning") case Reasoning
  @caseName("data") case Data
  @caseName("image") case Image
  @caseName("audio") case Audio
  @caseName("video") case Video
  @caseName("document") case Document
  @caseName("action") case Action

@rejectExtraFields
private final case class PartWire(
    `type`: Option[PartType] = None,
    text: Option[String] = None,
    reasoning: Option[ReasoningContent] = None,
    data: Option[Json.Obj] = None,
    source: Option[MediaSource] = None,
    @fieldName("action_id") actionId: Option[ActionId] = None,
    @fieldName("modified_fields") modifiedFields: Option[ModifiedFields] = None,
    extensions: Option[Extensions] = None,
) derives Schema:

  // Exactly one payload, matching `type` when it's given.
  def toPart(typeRequired: Boolean, output: Boolean): Either[String, ContentPart] =
    val mf = modifiedFields
    val ex = extensions
    val payloads: List[(List[PartType], () => Either[String, ContentPart])] = List(
      text.map(t => (List(PartType.Text), () => Right(OutputPart.Text(t, mf, ex)))),
      reasoning.map(r => (List(PartType.Reasoning), () => Right(OutputPart.Reasoning(r, mf, ex)))),
      data.map(d => (List(PartType.Data), () => Right(OutputPart.Data(d, mf, ex)))),
      source.map(s =>
        (List(PartType.Image, PartType.Audio, PartType.Video, PartType.Document), () => media(s, mf, ex))
      ),
      actionId.map(id => (List(PartType.Action), () => Right(ActionMarker(id, mf, ex)))),
    ).flatten
    if output && (actionId.isDefined || `type`.contains(PartType.Action)) then
      Left("action parts are not allowed in Action.output")
    else
      payloads match
        case List((types, part)) =>
          `type` match
            case None if typeRequired               => Left("content parts in trajectories documents need 'type'")
            case Some(t) if !types.contains(t)      => Left(s"type '$t' does not match the part's payload")
            case _                                  => part()
        case Nil => Left("a content part needs one of text, reasoning, data, source or action_id")
        case _   => Left("a content part has exactly one of text, reasoning, data, source or action_id")

  private def media(source: MediaSource, mf: Option[ModifiedFields], ex: Option[Extensions]): Either[String, ContentPart] =
    val kind = `type` match
      case Some(PartType.Image) => MediaKind.Image
      case Some(PartType.Audio) => MediaKind.Audio
      case Some(PartType.Video) => MediaKind.Video
      case Some(PartType.Document) => MediaKind.Document
      case _ => MediaKind.of(source.mediaType)
    Either.cond(kind.fits(source.mediaType), OutputPart.Media(kind, source, mf, ex),
      s"media type '${source.mediaType.value}' does not fit a ${kind.toString.toLowerCase} part")

private object PartWire:
  def of(part: ContentPart): PartWire = part match
    case OutputPart.Text(text, mf, ex)      => PartWire(Some(PartType.Text), text = Some(text), modifiedFields = mf, extensions = ex)
    case OutputPart.Reasoning(r, mf, ex)    => PartWire(Some(PartType.Reasoning), reasoning = Some(r), modifiedFields = mf, extensions = ex)
    case OutputPart.Data(data, mf, ex)      => PartWire(Some(PartType.Data), data = Some(data), modifiedFields = mf, extensions = ex)
    case OutputPart.Media(kind, s, mf, ex)  =>
      val t = kind match
        case MediaKind.Image    => PartType.Image
        case MediaKind.Audio    => PartType.Audio
        case MediaKind.Video    => PartType.Video
        case MediaKind.Document => PartType.Document
      PartWire(Some(t), source = Some(s), modifiedFields = mf, extensions = ex)
    case ActionMarker(id, mf, ex) => PartWire(Some(PartType.Action), actionId = Some(id), modifiedFields = mf, extensions = ex)
