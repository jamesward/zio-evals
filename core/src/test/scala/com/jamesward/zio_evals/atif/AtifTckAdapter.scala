package com.jamesward.zio_evals.atif

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }
import scala.io.StdIn
import scala.util.Try
import zio.json.*
import zio.json.ast.Json
import com.jamesward.zio_evals.ZioEvalsBuildInfo
import com.jamesward.zio_evals.atif.v1.V1

// A conformance adapter for the ATIF TCK (https://github.com/jamesward/atif-tck):
// its JSON-lines protocol (protocol/adapter-protocol.md) over stdin and stdout,
// validating with `Atif.read` (v2) and `V1.decode` (v1). Run it with
// `core/src/test/atif-tck/run.sh`.
object AtifTckAdapter:

  final case class Request(id: Int, op: String, path: Option[String] = None) derives JsonDecoder

  final case class Violation(rule: Option[String], pointer: Option[String], message: String) derives JsonEncoder

  final case class ValidateResult(valid: Boolean, violations: List[Violation], warnings: List[Violation])
      derives JsonEncoder

  final case class Capabilities(
      name: String,
      version: String,
      description: String,
      spec_versions: List[String],
      roles: List[String],
      ops: List[String],
      profiles: List[String],
      reports_rule_ids: Boolean,
      interpretations: Map[String, String],
  ) derives JsonEncoder

  final case class Ok[A](id: Int, ok: Boolean, result: A) derives JsonEncoder
  final case class Failed(id: Option[Int], ok: Boolean, error: String) derives JsonEncoder

  // How zio-evals answers each open question (spec/ambiguities.md, spec/v2.0/ambiguities.md).
  val interpretations: Map[String, String] = Map(
    // v1 (V1.decode)
    "AMB-001" -> "reject",                  // @rejectExtraFields on every model
    "AMB-002" -> "reject",                  // system and user steps have no agent fields
    "AMB-003" -> "none",                    // tool_call_id uniqueness is not checked
    "AMB-004" -> "aliases",                 // @caseNameAliases: the listed aliases, exact case
    "AMB-005" -> "ignore",                  // embedded refs are not resolved
    "AMB-006" -> "n/a",
    "AMB-007" -> "latest",                  // every v1 version is read with v1.8's model
    "AMB-008" -> "reject",                  // steps: NonEmptyChunk
    "AMB-009" -> "java-time",               // OffsetDateTime | LocalDateTime | LocalDate parse
    "AMB-010" -> "accept",                  // integers may be written as 1.0
    "AMB-011" -> "1.0",
    "AMB-012" -> "llm-call-count-duration", // only llm_call_count and duration_sec are checked
    "AMB-013" -> "null-is-absent",          // explicitNulls decoding = false
    "AMB-015" -> "contiguous",
    "AMB-016" -> "reject",                  // zio-json fails on a duplicate key
    "AMB-017" -> "reject",
    // v2 (Atif.read)
    "AMB-101" -> "absent",                  // explicitNulls decoding = false: null is an omitted field
    "AMB-102" -> "accept",                  // AtifJson's integer schemas accept 1.0
    "AMB-103" -> "reject",                  // and only JSON numbers
    "AMB-104" -> "reject",                  // MediaKind.fits
    "AMB-105" -> "strict",                  // @rejectExtraFields and closed enums, whatever the minor version
    "AMB-106" -> "warn",                    // EventsRules.dedupe
    "AMB-107" -> "step",                    // Phase2: markers resolve in their own logical step
    "AMB-108" -> "reject",                  // Environments.check
    "AMB-109" -> "rdns-or-uri",             // Namespace
    "AMB-110" -> "reject",                  // TrajectoriesRules.stepRules
  )

  val capabilities: Capabilities = Capabilities(
    name = "zio-evals",
    version = ZioEvalsBuildInfo.version,
    description = s"com.jamesward::zio-evals:${ZioEvalsBuildInfo.version} Atif.read (v2) and V1.decode (v1)",
    spec_versions = List("1.0", "1.1", "1.2", "1.3", "1.4", "1.5", "1.6", "1.7", "1.8", "2.0"),
    roles = List("validator"),
    ops = List("capabilities", "validate", "shutdown"),
    // Media paths are read, but the files they name are not checked.
    profiles = List("core", "multimodal", "audio", "subagents", "v2-events", "v2-trajectories"),
    reports_rule_ids = false,
    interpretations = interpretations,
  )

  def validate(path: String): ValidateResult =
    val p = Path.of(path)
    val file = if Files.isDirectory(p) then p.resolve("trajectory.json") else p
    val text = Files.readString(file, StandardCharsets.UTF_8)
    if file.getFileName.toString.endsWith(".jsonl") then
      val checked = Atif.read(text)
      def entry(v: AtifViolation) = Violation(None, Option.when(v.pointer.nonEmpty)(v.pointer), v.message)
      ValidateResult(checked.result.isRight, checked.result.left.toOption.toList.flatMap(_.toList).map(entry),
        checked.warnings.map(entry))
    else
      V1.decode(text) match
        case Right(_)    => ValidateResult(valid = true, Nil, Nil)
        case Left(error) => ValidateResult(valid = false, List(Violation(None, None, error)), Nil)

  def respond(line: String): Option[String] =
    line.fromJson[Request] match
      case Left(error) => Some(Failed(None, ok = false, s"bad request: $error").toJson)
      case Right(r) =>
        r.op match
          case "capabilities" => Some(Ok(r.id, ok = true, capabilities).toJson)
          case "validate" =>
            r.path match
              case Some(path) =>
                Some(Try(validate(path)).fold(t => Failed(Some(r.id), ok = false, t.toString).toJson,
                  v => Ok(r.id, ok = true, v).toJson))
              case None => Some(Failed(Some(r.id), ok = false, "validate needs a path").toJson)
          case "shutdown" => None
          case other      => Some(Failed(Some(r.id), ok = false, s"unsupported op '$other'").toJson)

  // `roundtrip <path>`: the document as zio-evals writes it back after reading it; a v1 file as the v2
  // document it upgrades to.
  def roundtrip(path: String): Either[String, String] =
    val p = Path.of(path)
    val file = if Files.isDirectory(p) then p.resolve("trajectory.json") else p
    Atif.readAny(Files.readString(file, StandardCharsets.UTF_8), TrajectoryId.from("upgraded").toOption).result
      .left.map(_.toList.map(_.render).mkString("; "))
      .map {
        case d: TrajectoriesDocument => Atif.encode(d)
        case d: EventsDocument       => Atif.encode(d)
      }

  def main(args: Array[String]): Unit = args.toList match
    case List("roundtrip", path) =>
      roundtrip(path).fold(e => { System.err.println(e); sys.exit(1) }, print)
    case _ => serve()

  def serve(): Unit =
    Iterator.continually(StdIn.readLine()).takeWhile(_ != null).map(_.trim).filter(_.nonEmpty).foreach { line =>
      respond(line).foreach { response =>
        println(response)
        System.out.flush()
      }
    }
