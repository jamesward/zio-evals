package com.jamesward.zio_evals.atif

import scala.util.Try
import zio.json.ast.Json
import zio.schema.Schema
import zio.schema.codec.JsonCodec
import zio.schema.codec.json.schemaJson

// The JSON settings ATIF documents use, and the schemas for the parts of ATIF
// whose shape is open (`extra`, tool `arguments`) or an untagged union
// (`string | array`, `string | number`).
object AtifJson:

  // ATIF leaves out absent optional fields (the reference implementation
  // writes with `exclude_none`) and empty optional arrays.
  val config: JsonCodec.Configuration =
    JsonCodec.Configuration(explicitNulls = JsonCodec.ExplicitConfig(encoding = false, decoding = false))

  given Schema[Json] = schemaJson

  // ATIF's numbers are JSON numbers. zio-json's own decoders also read a number
  // written as a string ("2", " 10"), so these read the JSON value and accept
  // only a number. An integer may be written with a zero fraction (`1.0`), as
  // JSON Schema's "integer" allows.
  given Schema[Int]    = number("an integer", n => integral(n).flatMap(i => Try(i.intValueExact).toOption), Json.Num(_))
  given Schema[Long]   = number("an integer", n => integral(n).flatMap(i => Try(i.longValueExact).toOption), Json.Num(_))
  given Schema[Double] = number("a number", n => Some(n.doubleValue), Json.Num(_))

  private def integral(n: java.math.BigDecimal): Option[java.math.BigInteger] =
    Try(n.toBigIntegerExact).toOption

  private def number[A](expected: String, read: java.math.BigDecimal => Option[A], write: A => Json): Schema[A] =
    schemaJson.transformOrFail(
      {
        case Json.Num(n) => read(n).toRight(s"expected $expected, got $n")
        case json        => Left(s"expected $expected, got ${kind(json)}")
      },
      a => Right(write(a)),
    )

  private def kind(json: Json): String = json match
    case Json.Str(s)  => s"the string \"$s\""
    case _: Json.Bool => "a boolean"
    case _: Json.Arr  => "an array"
    case _: Json.Obj  => "an object"
    case Json.Null    => "null"
    case _: Json.Num  => "a number"

  given Schema[Json.Obj] = schemaJson.transformOrFail(
    {
      case obj: Json.Obj => Right(obj)
      case _             => Left("expected a JSON object")
    },
    obj => Right(obj),
  )

  // A typed value written to, or read from, an `extra` object.
  def toObj[A](a: A)(using schema: Schema[A]): Either[String, Json.Obj] =
    toJson(a).flatMap:
      case obj: Json.Obj => Right(obj)
      case _             => Left("expected the value to encode as a JSON object")

  def fromObj[A](obj: Json.Obj)(using schema: Schema[A]): Either[String, A] =
    JsonCodec.jsonDecoder(config)(schema).fromJsonAST(obj)

  // JSON has no tag for `string | X`, so these values are read as JSON and
  // dispatched on its kind.
  private[atif] def untagged[A](
      fromString: String => A,
      other: Json => Either[String, A],
      write: A => Either[String, Json],
  ): Schema[A] =
    schemaJson.transformOrFail(
      {
        case Json.Str(s) => Right(fromString(s))
        case json        => other(json)
      },
      write,
    )

  def toJson[A](a: A)(using schema: Schema[A]): Either[String, Json] =
    JsonCodec.jsonEncoder(config)(schema).toJsonAST(a)

  def fromJson[A](json: Json)(using schema: Schema[A]): Either[String, A] =
    JsonCodec.jsonDecoder(config)(schema).fromJsonAST(json)
