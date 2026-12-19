package com.jamesward.zio_evals.atif

import zio.NonEmptyChunk
import zio.json.*
import zio.json.ast.Json
import zio.schema.Schema
import zio.schema.codec.JsonCodec

// A broken ATIF rule. `pointer` is an RFC 6901 JSON Pointer that starts with
// the record's 1-based line (`/3/step/content/0`), or empty for the whole document.
final case class AtifViolation(pointer: String, message: String) derives CanEqual:
  def render: String = if pointer.isEmpty then message else s"$pointer: $message"

// A read document, or every violation found; and the warnings (consistency
// checks that don't make a document invalid) either way.
final case class Checked[+A](result: Either[NonEmptyChunk[AtifViolation], A], warnings: List[AtifViolation]):
  def map[B](f: A => B): Checked[B] = Checked(result.map(f), warnings)

// One parsed NDJSON line of a v2 document.
private[atif] final case class Line(number: Int, json: Json.Obj, record: AtifRecord):
  def pointer: String = s"/$number"

private[atif] object AtifReader:
  private val recordDecoder: JsonDecoder[AtifRecord] = JsonCodec.jsonDecoder(AtifJson.config)(Schema[AtifRecord])

  def read(text: String): Checked[AtifDocument] =
    lines(text) match
      case Left(violations) => Checked(Left(violations), Nil)
      case Right(parsed)    => records(parsed)

  // Every non-blank line is one JSON object (a trailing CR is ignored).
  private def lines(text: String): Either[NonEmptyChunk[AtifViolation], List[(Int, String, Json.Obj)]] =
    val numbered = text.split("\n", -1).toList.zipWithIndex.map((l, i) => (i + 1, l.stripSuffix("\r")))
      .filterNot(_._2.isBlank)
    if numbered.isEmpty then Left(NonEmptyChunk(AtifViolation("", "the document is empty")))
    else
      val parsed = numbered.map { (n, l) =>
        l.fromJson[Json] match
          case Right(obj: Json.Obj) => Right((n, l, obj))
          case Right(_)             => Left(AtifViolation(s"/$n", "a record is a JSON object"))
          case Left(error)          => Left(AtifViolation(s"/$n", s"not a JSON line: $error"))
      }
      NonEmptyChunk.fromIterableOption(parsed.collect { case Left(v) => v }).toLeft(parsed.collect { case Right(p) => p })

  private def records(lines: List[(Int, String, Json.Obj)]): Checked[AtifDocument] =
    val (first, firstText, _) = lines.head
    val meta = recordDecoder.decodeJson(firstText) match
      case Right(AtifRecord.Meta(meta)) => Right(meta)
      case Right(_)                     => Left(AtifViolation(s"/$first", "line 1 must be a meta record"))
      case Left(error) =>
        val isMeta = lines.head._3.fields.exists {
          case ("type", Json.Str("meta")) => true
          case _                          => false
        }
        if isMeta then
          Left(AtifViolation(s"/$first", error))
        else Left(AtifViolation(s"/$first", "line 1 must be a meta record"))
    meta match
      case Left(v) => Checked(Left(NonEmptyChunk(v)), Nil)
      case Right(meta) if meta.documentType == DocumentType.Events && meta.manifest.isDefined =>
        Checked(Left(NonEmptyChunk(AtifViolation(s"/$first/meta/manifest", "manifest is for trajectories documents"))), Nil)
      case Right(meta) =>
        val body = lines.tail.map { (n, text, obj) =>
          recordDecoder.decodeJson(text).left.map(e => AtifViolation(s"/$n", e)).flatMap {
            case _: AtifRecord.Meta => Left(AtifViolation(s"/$n", "only line 1 is a meta record"))
            case record             => allowed(meta.documentType, n, record).map(Line(n, obj, _))
          }
        }
        NonEmptyChunk.fromIterableOption(body.collect { case Left(v) => v }) match
          case Some(violations) => Checked(Left(violations), Nil)
          case None =>
            val parsed = body.collect { case Right(l) => l }
            meta.documentType match
              case DocumentType.Trajectories => TrajectoriesRules.check(meta, parsed)
              case DocumentType.Events       => EventsRules.check(meta, parsed)

  private def allowed(documentType: DocumentType, line: Int, record: AtifRecord): Either[AtifViolation, AtifRecord] =
    val ok = (documentType, record) match
      case (_, _: AtifRecord.Extension) => true
      case (DocumentType.Events, _: AtifRecord.Event) => true
      case (DocumentType.Trajectories, _: AtifRecord.Session | _: AtifRecord.Trajectory | _: AtifRecord.Step) => true
      case _ => false
    Either.cond(ok, record, AtifViolation(s"/$line", s"this record type is not allowed in a ${documentTypeName(documentType)} document"))

  private def documentTypeName(t: DocumentType): String = t match
    case DocumentType.Events       => "events"
    case DocumentType.Trajectories => "trajectories"

  def violations(vs: List[AtifViolation]): Option[NonEmptyChunk[AtifViolation]] = NonEmptyChunk.fromIterableOption(vs)
