package com.jamesward.zio_evals

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.time.Instant
import zio.*
import zio.schema.{ derived, Schema }
import zio.test.*

object EvalRecordsSpec extends ZIOSpecDefault:

  final case class Sample(at: Instant, task: String, label: Option[String], passed: Boolean, checks: Map[String, Boolean])
      derives Schema, CanEqual

  // A reader's view: only the fields it compares.
  final case class Outcome(label: Option[String], passed: Boolean) derives Schema, CanEqual

  private val at = Instant.parse("2026-12-08T10:00:00Z")

  private def temp = ZIO.attemptBlocking(Files.createTempDirectory("eval-records"))

  def spec = suite("EvalRecords")(
    test("records are appended a line each, and read back whole or by the fields a reader wants") {
      val first  = Sample(at, "katas", Some("before"), passed = true, Map("compiles" -> true, "tests pass" -> true))
      val second = Sample(at.plusSeconds(1), "katas", None, passed = false, Map("compiles" -> false))
      for
        dir     <- temp
        _       <- EvalRecords.append("tasks", first, dir)
        _       <- EvalRecords.append("tasks", List(second), dir)
        lines   <- ZIO.attemptBlocking(Files.readAllLines(EvalRecords.file("tasks", dir), UTF_8))
        all     <- EvalRecords.read[Sample]("tasks", dir)
        outcome <- EvalRecords.read[Outcome]("tasks", dir)
      yield assertTrue(
        lines.size == 2,
        lines.get(0) ==
          """{"at":"2026-12-08T10:00:00Z","task":"katas","label":"before","passed":true,"checks":{"compiles":true,"tests pass":true}}""",
        !lines.get(1).contains("label"),
        all == List(first, second),
        outcome == List(Outcome(Some("before"), passed = true), Outcome(None, passed = false)),
      )
    },
    test("an eval with no records has none; a line that isn't a record fails the read with where it is") {
      for
        dir   <- temp
        none  <- EvalRecords.read[Outcome]("tasks", dir)
        _     <- ZIO.attemptBlocking(Files.writeString(EvalRecords.file("tasks", dir),
                   """{"label":null,"passed":true,"latencyMs":5}""" + "\n\n" + """{"label":"x"}""" + "\n"))
        error <- EvalRecords.read[Outcome]("tasks", dir).flip
      yield assertTrue(
        none.isEmpty,
        error match
          case EvalRecords.Malformed(file, line, _) => file.toString == EvalRecords.file("tasks", dir).toString && line == 3
          case _                                    => false,
      )
    },
  )
