package com.jamesward.zio_evals.atif

import zio.Chunk
import zio.json.ast.Json
import zio.schema.Schema
import zio.schema.codec.json.schemaJson
import AtifJson.given

// What a canonical action is: one semantic variant (with the MCP tool behind
// it, if any), or only an MCP tool (`type: "mcp_tool"`).
enum CanonicalTarget[+V] derives CanEqual:
  case Semantic(variant: V, mcp: Option[CanonicalMcpProvenance] = None)
  case McpTool(mcp: CanonicalMcpProvenance)

// A harness-agnostic reading of an action (`Action.canonical`), beside its raw name, arguments and output.
final case class CanonicalAction(
    target: CanonicalTarget[CanonicalVariant],
    reason: Option[String] = None,
    extensions: Option[Extensions] = None,
) derives CanEqual

object CanonicalAction:
  // Consolidated canonical actions (trajectories documents) carry `type`.
  given Schema[CanonicalAction] = schema(typeRequired = true)

  // Inside a partial `multi` (events documents) `type` may be left out.
  lazy val lenientSchema: Schema[CanonicalAction] = schema(typeRequired = false)

  private def schema(typeRequired: Boolean): Schema[CanonicalAction] =
    Schema.defer(schemaJson.transformOrFail(read(typeRequired), write))

  private[atif] def read(typeRequired: Boolean)(json: Json): Either[String, CanonicalAction] =
    CanonicalWire.read(json, typeRequired)(
      CanonicalVariants.decode,
      CanonicalWire.multi(required = true)(read(typeRequired)).andThen(_.map(CanonicalMulti(_))),
    ).map(CanonicalAction(_, _, _))

  private def write(action: CanonicalAction): Either[String, Json] =
    val variant: Option[Either[String, (CanonicalActionType, Json)]] = action.target match
      case CanonicalTarget.Semantic(m: CanonicalMulti, _) =>
        Some(CanonicalWire.writeMulti(m.actions)(write).map((CanonicalActionType.Multi, _)))
      case CanonicalTarget.Semantic(v, _) => Some(CanonicalVariants.encode(v))
      case CanonicalTarget.McpTool(_)     => None
    CanonicalWire.write(action.target, variant, action.reason, action.extensions)

// An action's canonical reading in an events document: its fields may come in several events.
final case class CanonicalPatch(
    target: CanonicalTarget[CanonicalVariantPatch],
    reason: Option[String] = None,
    extensions: Option[Extensions] = None,
) derives CanEqual

object CanonicalPatch:
  given Schema[CanonicalPatch] = Schema.defer(schemaJson.transformOrFail(read, write))

  private def read(json: Json): Either[String, CanonicalPatch] =
    CanonicalWire.read(json, typeRequired = false)(
      CanonicalVariants.decodePatch,
      CanonicalWire.multi(required = false)(CanonicalAction.read(typeRequired = false))
        .andThen(_.map(CanonicalMultiPatch(_))),
    ).map(CanonicalPatch(_, _, _))

  private def write(patch: CanonicalPatch): Either[String, Json] =
    val variant: Option[Either[String, (CanonicalActionType, Json)]] = patch.target match
      case CanonicalTarget.Semantic(m: CanonicalMultiPatch, _) =>
        Some(CanonicalWire.writeMulti(m.actions)(a => AtifJson.toJson(a)).map((CanonicalActionType.Multi, _)))
      case CanonicalTarget.Semantic(v, _) => Some(CanonicalVariants.encodePatch(v))
      case CanonicalTarget.McpTool(_)     => None
    CanonicalWire.write(patch.target, variant, patch.reason, patch.extensions)

// The wire form: `type`, the populated variant's key, `mcp`, `reason` and `extensions`.
// JSON has no tag for which variant key is present, so it's read as JSON and dispatched on its keys.
private object CanonicalWire:
  private val variantKeys: List[CanonicalActionType] =
    CanonicalActionType.values.toList.filterNot(_ == CanonicalActionType.McpTool)
  private val fixedKeys = Set("type", "reason", "mcp", "extensions")
  private val allKeys   = fixedKeys ++ variantKeys.map(_.wire)

  private def isNull(json: Json): Boolean = json match
    case Json.Null => true
    case _         => false

  def read[V](json: Json, typeRequired: Boolean)(
      variant: (CanonicalActionType, Json) => Either[String, V],
      multi: Json => Either[String, V],
  ): Either[String, (CanonicalTarget[V], Option[String], Option[Extensions])] =
    json match
      case Json.Obj(fields) =>
        val present = fields.filterNot(f => isNull(f._2)).toMap
        val unknown = fields.map(_._1).filterNot(allKeys.contains)
        val here    = variantKeys.filter(k => present.contains(k.wire))
        for
          _ <- unknown.headOption.toLeft(()).left.map(k => s"'$k' is not a field of a canonical action")
          mcp <- present.get("mcp").fold(Right(None))(AtifJson.fromJson[CanonicalMcpProvenance](_).map(Some(_)))
          kind <- here match
            case List(k)              => Right(k)
            case Nil if mcp.isDefined => Right(CanonicalActionType.McpTool)
            case Nil                  => Left("a canonical action needs a variant (or mcp)")
            case ks                   => Left(s"a canonical action has one variant, found ${ks.map(_.wire).mkString(", ")}")
          _ <- present.get("type") match
            case None if typeRequired => Left("consolidated canonical actions need 'type'")
            case None                 => Right(())
            case Some(Json.Str(t)) =>
              CanonicalActionType.from(t) match
                case None                => Left(s"'$t' is not a canonical action type")
                case Some(k) if k != kind => Left(s"type '$t' does not match variant '${kind.wire}'")
                case Some(_)             => Right(())
            case Some(_) => Left("type must be a string")
          reason     <- present.get("reason").fold(Right(None))(AtifJson.fromJson[String](_).map(Some(_)))
          extensions <- present.get("extensions").fold(Right(None))(AtifJson.fromJson[Extensions](_).map(Some(_)))
          target <- (kind, mcp) match
            case (CanonicalActionType.McpTool, Some(m)) => Right(CanonicalTarget.McpTool(m))
            case (CanonicalActionType.Multi, _) =>
              multi(present(kind.wire)).map(CanonicalTarget.Semantic(_, mcp))
            case (k, _) => variant(k, present(k.wire)).map(CanonicalTarget.Semantic(_, mcp))
        yield (target, reason, extensions)
      case _ => Left("a canonical action is a JSON object")

  // `{ "actions": [...] }`: required in consolidated documents.
  def multi(required: Boolean)(action: Json => Either[String, CanonicalAction])(json: Json)
      : Either[String, List[CanonicalAction]] =
    json match
      case Json.Obj(fields) =>
        val present = fields.filterNot(f => isNull(f._2))
        present.map(_._1).find(_ != "actions") match
          case Some(k) => Left(s"'$k' is not a field of multi")
          case None =>
            present.find(_._1 == "actions").map(_._2) match
              case Some(Json.Arr(items)) =>
                items.foldLeft[Either[String, List[CanonicalAction]]](Right(Nil))((acc, item) =>
                  acc.flatMap(as => action(item).map(as :+ _))
                )
              case Some(_)             => Left("multi.actions is an array")
              case None if required    => Left("multi requires 'actions'")
              case None                => Right(Nil)
      case _ => Left("multi is a JSON object")

  def writeMulti(actions: List[CanonicalAction])(write: CanonicalAction => Either[String, Json]): Either[String, Json] =
    actions.foldLeft[Either[String, Chunk[Json]]](Right(Chunk.empty))((acc, a) => acc.flatMap(js => write(a).map(js :+ _)))
      .map(js => Json.Obj("actions" -> Json.Arr(js)))

  def write[V](
      target: CanonicalTarget[V],
      variant: Option[Either[String, (CanonicalActionType, Json)]],
      reason: Option[String],
      extensions: Option[Extensions],
  ): Either[String, Json] =
    val mcp = target match
      case CanonicalTarget.Semantic(_, mcp) => mcp
      case CanonicalTarget.McpTool(mcp)     => Some(mcp)
    for
      v   <- variant.fold(Right(None))(_.map(Some(_)))
      m   <- mcp.fold(Right(None))(AtifJson.toJson(_).map(Some(_)))
      ext <- extensions.fold(Right(None))(AtifJson.toJson(_).map(Some(_)))
    yield
      val kind = v.fold(CanonicalActionType.McpTool)(_._1)
      Json.Obj(Chunk.from(
        List(Some("type" -> Json.Str(kind.wire)), reason.map(r => "reason" -> Json.Str(r)), m.map("mcp" -> _),
          v.map((k, json) => k.wire -> json), ext.map("extensions" -> _)).flatten
      ))
