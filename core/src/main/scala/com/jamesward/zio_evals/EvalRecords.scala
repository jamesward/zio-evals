package com.jamesward.zio_evals

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{ Files, Path, StandardOpenOption }
import scala.jdk.CollectionConverters.*
import zio.*
import zio.schema.Schema

// An eval's records, a JSON line each in `<dir>/<eval>.jsonl`, appended as its
// samples finish, so runs can be compared across changes: a record is what the
// eval measured of one sample, a typed model of the host's (`derives Schema`).
// Absent optional fields are left out, as `EvalCodecs` writes them.
object EvalRecords:

  // Where an eval's records go by default.
  val DefaultDir: Path = Path.of("target", "evals")

  final case class Malformed(file: Path, line: Int, error: String)
      extends RuntimeException(s"$file:$line: not a record: $error")

  def file(eval: String, dir: Path = DefaultDir): Path = dir.resolve(s"$eval.jsonl")

  // `records`, appended in one write: records of parallel samples don't interleave.
  def append[A: Schema](eval: String, records: List[A], dir: Path): Task[Unit] =
    ZIO.attemptBlocking {
      Files.createDirectories(dir)
      Files.writeString(file(eval, dir), records.map(EvalCodecs.encode(_) + "\n").mkString, UTF_8,
        StandardOpenOption.CREATE, StandardOpenOption.APPEND)
    }.when(records.nonEmpty).unit

  def append[A: Schema](eval: String, record: A, dir: Path = DefaultDir): Task[Unit] =
    append(eval, List(record), dir)

  // The eval's records, oldest first; none when it has no file. `A` needs only
  // the fields the reader wants: a record's other fields are ignored. A line
  // that isn't an `A` fails the read with `Malformed`.
  def read[A: Schema](eval: String, dir: Path = DefaultDir): Task[List[A]] =
    val path = file(eval, dir)
    ZIO.attemptBlocking(if Files.exists(path) then Files.readAllLines(path, UTF_8).asScala.toList else Nil).flatMap { lines =>
      ZIO.foreach(lines.zipWithIndex.filter(_._1.trim.nonEmpty)) { (line, i) =>
        ZIO.fromEither(EvalCodecs.decode[A](line)).mapError(Malformed(path, i + 1, _))
      }
    }
