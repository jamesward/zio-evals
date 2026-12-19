package com.jamesward.zio_evals

import java.nio.file.{ Files, Path }
import zio.*
import zio.test.*
import com.jamesward.zio_evals.atif.Atif

object TrajectoryFilesSpec extends ZIOSpecDefault:
  import TrajectoryFixtures.*

  def spec = suite("trajectory files")(
    test("TrajectoryFiles writes each sample as an ATIF v2 document with its outcome") {
      for
        dir   <- ZIO.attemptBlocking(Files.createTempDirectory("trajectories"))
        paths <- TrajectoryFiles.write(dir, List(arm))
        text  <- ZIO.attemptBlocking(Files.readString(paths.head))
      yield
        val trajectory = Atif.decode(text).map(_.trajectories.head)
        assertTrue(
          paths.map(_.toString) == List(dir.resolve("tools/m_1/sample-1.atif.jsonl").toString),
          trajectory.map(_.steps.length) == Right(5),
          trajectory.map(_.id.value) == Right("tools/m_1/sample-1"),
          trajectory.flatMap(TrajectoryFiles.outcome).map(_.flatMap(_.verdict)) == Right(Some(EvalVerdict.Pass)),
        )
    },
    test("a trajectory file is replaced whole: written beside it, then moved into place") {
      for
        dir    <- ZIO.attemptBlocking(Files.createTempDirectory("trajectories"))
        t       = sample.trajectory.toOption.get
        path    = dir.resolve("a/b.atif.jsonl")
        _      <- TrajectoryFiles.writeAtomically(path, t)
        _      <- TrajectoryFiles.writeAtomically(path, t.copy(trajectory = t.trajectory.copy(notes = Some("again"))))
        text   <- ZIO.attemptBlocking(Files.readString(path))
        listed <- ZIO.attemptBlocking(Files.list(path.getParent).toArray.toList.map(_.toString))
      yield assertTrue(
        Atif.decode(text).map(_.trajectories.map(_.trajectory.notes)) == Right(List(Some("again"))),
        listed == List(path.toString),
      )
    },
    test("a sample's and an attempt's file, with names made safe as path segments") {
      assertTrue(
        TrajectoryFiles.samplePath("arm/x", "m:1", 2).toString == Path.of("arm_x", "m_1", "sample-2.atif.jsonl").toString,
        TrajectoryFiles.attemptPath("arm/x", "m:1", 2, 3).toString ==
          Path.of("arm_x", "m_1", "sample-2-attempt-3.atif.jsonl").toString,
        TrajectoryFiles.attemptPath("..", "", 1, 1).toString == Path.of("_", "_", "sample-1-attempt-1.atif.jsonl").toString,
      )
    },
  ) @@ TestAspect.timeout(60.seconds)
