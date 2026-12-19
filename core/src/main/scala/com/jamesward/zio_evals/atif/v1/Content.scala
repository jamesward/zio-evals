package com.jamesward.zio_evals.atif.v1

import zio.json.ast.Json
import zio.schema.{ derived, Schema }
import zio.schema.annotation.{ caseName, caseNameAliases, discriminatorName, fieldName, rejectExtraFields }
import com.jamesward.zio_evals.atif.AtifJson
import com.jamesward.zio_evals.atif.AtifJson.given

// A step's `message` or an observation result's `content`: plain text, or
// (v1.6+) a list of text, image and audio parts.
enum Content derives CanEqual:
  case Text(text: String)
  case Parts(parts: List[ContentPart])

  // As text: the text, or the parts' texts a line each, an image or audio part as `[image <path>]`.
  def asText: String = this match
    case Text(text)   => text
    case Parts(parts) => parts.map {
        case ContentPart.Text(text)    => text
        case ContentPart.Image(source) => s"[image ${source.path}]"
        case ContentPart.Audio(source) => s"[audio ${source.path}]"
      }.mkString("\n")

object Content:
  def apply(text: String): Content = Text(text)

  given Schema[Content] = AtifJson.untagged(
    Text(_),
    {
      case arr: Json.Arr => AtifJson.fromJson[List[ContentPart]](arr).map(Parts(_))
      case _             => Left("expected a string or an array of content parts")
    },
    {
      case Text(text)   => Right(Json.Str(text))
      case Parts(parts) => AtifJson.toJson(parts)
    },
  )

@discriminatorName("type")
enum ContentPart derives Schema, CanEqual:
  @caseName("text") @rejectExtraFields case Text(text: String)
  @caseName("image") @rejectExtraFields case Image(source: ImageSource)
  @caseName("audio") @rejectExtraFields case Audio(source: AudioSource)

@rejectExtraFields
final case class ImageSource(@fieldName("media_type") mediaType: ImageMediaType, path: String)
    derives Schema, CanEqual

enum ImageMediaType derives Schema, CanEqual:
  @caseName("image/jpeg") case Jpeg
  @caseName("image/png") case Png
  @caseName("image/gif") case Gif
  @caseName("image/webp") case Webp

@rejectExtraFields
final case class AudioSource(
    @fieldName("media_type") mediaType: AudioMediaType,
    path: String,
    @fieldName("duration_sec") durationSec: Option[Double] = None,
) derives Schema, CanEqual

// Readers accept the spellings providers write (Gemini's `audio/mp3`, say)
// and keep the canonical type, as the spec asks.
enum AudioMediaType derives Schema, CanEqual:
  @caseName("audio/wav") @caseNameAliases("audio/x-wav", "audio/wave", "audio/vnd.wave") case Wav
  @caseName("audio/mpeg") @caseNameAliases("audio/mp3", "audio/mpga", "audio/x-mpeg") case Mpeg
  @caseName("audio/mp4") @caseNameAliases("audio/x-m4a", "audio/m4a") case Mp4
  @caseName("audio/aac") @caseNameAliases("audio/x-aac") case Aac
  @caseName("audio/ogg") case Ogg
  @caseName("audio/flac") @caseNameAliases("audio/x-flac") case Flac
  @caseName("audio/webm") case Webm
  @caseName("audio/aiff") @caseNameAliases("audio/x-aiff") case Aiff
