package com.jamesward.zio_evals

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path, StandardCopyOption }
import zio.*
import zio.schema.{ derived, Schema }
import zio.schema.annotation.fieldName
import com.jamesward.zio_evals.atif.{ Atif, Extra, ModelMetadata, TrajectoriesDocument, TrajectoryEntry, TrajectoryId }

// Run results as ATIF v2 trajectories documents, one per sample (or workspace
// attempt): `<dir>/<arm>/<model>/sample-<n>.atif.jsonl`
// (`sample-<n>-attempt-<k>.atif.jsonl`), for the trajectory inspector or any
// ATIF tool. Each trajectory's id is its file's path without the extension,
// and its zio-evals extension holds the outcome its run had (`outcome`).
object TrajectoryFiles:

  // The directory the inspector reads by default.
  val DefaultDir: Path = Path.of("target", "trajectories")

  final case class EvalOutcome(
      arm: String,
      @fieldName("model_id") modelId: String,
      sample: Int,
      answer: String,
      attempt: Option[Int] = None,
      verdict: Option[EvalVerdict] = None,
      passed: Option[Boolean] = None,
      rationale: Option[String] = None,
  ) derives Schema

  // The trajectory's zio-evals extension.
  final case class Outcome(outcome: Option[EvalOutcome] = None) derives Schema

  // Each sample's trajectory, by its file's path relative to the directory.
  def trajectories(result: ArmResult): Either[String, List[(Path, TrajectoryEntry)]] =
    traverse(result.samples.zipWithIndex) { (sample, i) =>
      val outcome = EvalOutcome(sample.arm, sample.modelId, i + 1, sample.answer, verdict = Some(sample.verdict),
        rationale = Some(sample.rationale))
      val path = samplePath(sample.arm, sample.modelId, i + 1)
      sample.trajectory.flatMap(withOutcome(path, _, outcome)).map(path -> _)
    }

  // Each attempt's trajectory, by its file's path relative to the directory.
  def trajectories(result: WorkspaceSampleResult): Either[String, List[(Path, TrajectoryEntry)]] =
    traverse(result.attempts) { attempt =>
      val outcome = EvalOutcome(result.arm, result.modelId, result.sample, attempt.answer, attempt = Some(attempt.attempt),
        passed = Some(attempt.verification.passed), rationale = attempt.error)
      val path = attemptPath(result.arm, result.modelId, result.sample, attempt.attempt)
      attempt.trajectory
        .map(t => t.copy(trajectory = t.trajectory.copy(agent = t.trajectory.agent.copy(model = Some(ModelMetadata(name = Some(result.modelId)))))))
        .flatMap(withOutcome(path, _, outcome))
        .map(path -> _)
    }

  def write(dir: Path, results: List[ArmResult]): Task[List[Path]] =
    ZIO.foreach(results)(r => writeAll(dir, trajectories(r))).map(_.flatten)

  def writeWorkspace(dir: Path, results: List[WorkspaceSampleResult]): Task[List[Path]] =
    ZIO.foreach(results)(r => writeAll(dir, trajectories(r))).map(_.flatten)

  // Writes each arm's trajectories as the arm completes. A failed write is
  // logged and doesn't stop the run.
  def observer(dir: Path = DefaultDir): EvalObserver =
    new EvalObserver:
      override def armCompleted(result: ArmResult): UIO[Unit] =
        write(dir, List(result)).unit.catchAllCause(c =>
          ZIO.logWarningCause(s"writing trajectories failed arm=${result.arm.name} model=${result.modelId} dir=$dir", c)
        )

  // The trajectory, with its file's id and its run's outcome.
  private def withOutcome(path: Path, entry: TrajectoryEntry, outcome: EvalOutcome): Either[String, TrajectoryEntry] =
    for
      id         <- TrajectoryId.from(path.toString.stripSuffix(Extension).replace('\\', '/'))
      extensions <- Extra.add(Outcome(Some(outcome)), entry.trajectory.extensions)
    yield entry.copy(id = id, trajectory = entry.trajectory.copy(extensions = extensions))

  // The outcome a trajectory written here records.
  def outcome(entry: TrajectoryEntry): Either[String, Option[EvalOutcome]] =
    Extra.read[Outcome](entry.trajectory.extensions).map(_.outcome)

  private def writeAll(dir: Path, files: Either[String, List[(Path, TrajectoryEntry)]]): Task[List[Path]] =
    ZIO.fromEither(files).mapError(RuntimeException(_)).flatMap(ZIO.foreach(_) { (relative, trajectory) =>
      val path = dir.resolve(relative)
      writeAtomically(path, trajectory).as(path)
    })

  // `trajectory` as the ATIF trajectories document `path`, replaced whole:
  // written beside it and moved into place, so a reader (the inspector, a
  // watcher) never sees half a file. For a trajectory rewritten as its run goes on, too.
  def writeAtomically(path: Path, trajectory: TrajectoryEntry): Task[Unit] =
    ZIO.attemptBlocking {
      Files.createDirectories(path.toAbsolutePath.getParent)
      val temporary = path.resolveSibling(s".${path.getFileName}.tmp")
      Files.writeString(temporary, Atif.encode(TrajectoriesDocument(List(trajectory))), StandardCharsets.UTF_8)
      Files.move(temporary, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    }.unit

  // ATIF v2 trajectories documents' file extension.
  val Extension: String = ".atif.jsonl"

  // A sample's file, relative to the directory: `<arm>/<model>/sample-<n>.atif.jsonl`.
  def samplePath(arm: String, modelId: String, sample: Int): Path =
    file(arm, modelId, s"sample-$sample")

  // A workspace attempt's file, relative to the directory: `<arm>/<model>/sample-<n>-attempt-<k>.atif.jsonl`.
  // For a host writing an attempt's trajectory itself (a live one, as the attempt runs) where the inspector looks.
  def attemptPath(arm: String, modelId: String, sample: Int, attempt: Int): Path =
    file(arm, modelId, s"sample-$sample-attempt-$attempt")

  private def file(arm: String, modelId: String, name: String): Path =
    Path.of(segment(arm), segment(modelId), s"$name$Extension")

  // A name safe as a path segment: an arm or model id may hold `/` or `:`.
  private def segment(name: String): String =
    val safe = name.replaceAll("[^A-Za-z0-9._-]", "_")
    if safe.isEmpty || safe == "." || safe == ".." then "_" else safe

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
