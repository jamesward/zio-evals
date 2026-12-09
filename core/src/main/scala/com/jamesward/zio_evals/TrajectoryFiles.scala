package com.jamesward.zio_evals

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path, StandardCopyOption }
import zio.*
import zio.schema.{ derived, Schema }
import zio.schema.annotation.fieldName
import com.jamesward.zio_evals.atif.{ Atif, AtifJson, Trajectory }

// Run results as ATIF trajectory files, one per sample (or workspace attempt):
// `<dir>/<arm>/<model>/sample-<n>.json` (`sample-<n>-attempt-<k>.json`), for the
// trajectory inspector or any ATIF tool. Each file's root `extra` holds, under
// `zio_evals`, the outcome its run had.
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

  private[zio_evals] final case class RootExtra(@fieldName("zio_evals") zioEvals: EvalOutcome) derives Schema

  // Each sample's trajectory, by its file's path relative to the directory.
  def trajectories(result: ArmResult): Either[String, List[(Path, Trajectory)]] =
    traverse(result.samples.zipWithIndex) { (sample, i) =>
      val outcome = EvalOutcome(sample.arm, sample.modelId, i + 1, sample.answer, verdict = Some(sample.verdict),
        rationale = Some(sample.rationale))
      sample.trajectory.flatMap(withOutcome(_, outcome)).map(samplePath(sample.arm, sample.modelId, i + 1) -> _)
    }

  // Each attempt's trajectory, by its file's path relative to the directory.
  def trajectories(result: WorkspaceSampleResult): Either[String, List[(Path, Trajectory)]] =
    traverse(result.attempts) { attempt =>
      val outcome = EvalOutcome(result.arm, result.modelId, result.sample, attempt.answer, attempt = Some(attempt.attempt),
        passed = Some(attempt.verification.passed), rationale = attempt.error)
      attempt.trajectory
        .map(t => t.copy(agent = t.agent.copy(modelName = Some(result.modelId))))
        .flatMap(withOutcome(_, outcome))
        .map(attemptPath(result.arm, result.modelId, result.sample, attempt.attempt) -> _)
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

  private def withOutcome(trajectory: Trajectory, outcome: EvalOutcome): Either[String, Trajectory] =
    AtifJson.toObj(RootExtra(outcome)).map(extra => trajectory.copy(extra = Some(extra)))

  private def writeAll(dir: Path, files: Either[String, List[(Path, Trajectory)]]): Task[List[Path]] =
    ZIO.fromEither(files).mapError(RuntimeException(_)).flatMap(ZIO.foreach(_) { (relative, trajectory) =>
      val path = dir.resolve(relative)
      writeAtomically(path, trajectory).as(path)
    })

  // `trajectory` as the ATIF file `path`, replaced whole: written beside it and
  // moved into place, so a reader (the inspector, a watcher) never sees half a
  // file. For a trajectory rewritten as its run goes on, too.
  def writeAtomically(path: Path, trajectory: Trajectory, indent: Option[Int] = Some(2)): Task[Unit] =
    ZIO.attemptBlocking {
      Files.createDirectories(path.toAbsolutePath.getParent)
      val temporary = path.resolveSibling(s".${path.getFileName}.tmp")
      Files.writeString(temporary, Atif.encode(trajectory, indent), StandardCharsets.UTF_8)
      Files.move(temporary, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    }.unit

  // A sample's file, relative to the directory: `<arm>/<model>/sample-<n>.json`.
  def samplePath(arm: String, modelId: String, sample: Int): Path =
    file(arm, modelId, s"sample-$sample")

  // A workspace attempt's file, relative to the directory: `<arm>/<model>/sample-<n>-attempt-<k>.json`.
  // For a host writing an attempt's trajectory itself (a live one, as the attempt runs) where the inspector looks.
  def attemptPath(arm: String, modelId: String, sample: Int, attempt: Int): Path =
    file(arm, modelId, s"sample-$sample-attempt-$attempt")

  private def file(arm: String, modelId: String, name: String): Path =
    Path.of(segment(arm), segment(modelId), s"$name.json")

  // A name safe as a path segment: an arm or model id may hold `/` or `:`.
  private def segment(name: String): String =
    val safe = name.replaceAll("[^A-Za-z0-9._-]", "_")
    if safe.isEmpty || safe == "." || safe == ".." then "_" else safe

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
