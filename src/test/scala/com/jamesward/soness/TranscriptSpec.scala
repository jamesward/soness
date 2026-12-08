package com.jamesward.soness

import com.jamesward.soness.Activity.Event.*
import com.jamesward.soness.dev.{TrajectoryView, Watch}
import com.jamesward.soness.trajectory.Trajectories
import zio.*
import zio.json.ast.Json
import zio.test.*

import java.nio.file.{Files, Path}
import java.time.Instant

/** soness's trajectories read back as turns, diagnosed; and followed as they're written. */
object TranscriptSpec extends ZIOSpecDefault:

  val S1 = "11111111-aaaa-4bbb-8ccc-000000000001"
  val S2 = "22222222-aaaa-4bbb-8ccc-000000000002"
  private def at(s: Int) = Instant.parse("2026-10-18T06:00:00Z").plusSeconds(s)
  private def in(session: String, s: Int, loop: Option[String] = None) = Activity.Context(at(s), Some(session), loop)

  private val part = Some("11111111/task-1/scenario2 (again)")

  /** Two sessions' tasks interleaved: one with an unapplied patch, a failure, a repeat, a multi-line answer; one failed. */
  val first: List[(Activity.Context, Activity.Event)] = List(
    in(S1, 1) -> TaskStarted(1, "m", "Fix\nthe bug", project = Some("/work/shop")),
    in(S2, 2) -> TaskStarted(1, "m", "Other"),
    in(S1, 3, part) -> Exchange(Activity.Model.Decision, "jev", 300, Json.Obj(), Right(Json.Obj())),
    in(S1, 3, part) -> ToolCallStarted("call-1", "apply_patch", Json.Obj("input" -> Json.Str("*** Begin Patch"))),
    in(S1, 4, part) -> ToolCallEnded("call-1", "apply_patch", 4, Right(Json.Obj("text" -> Json.Str("0 out of 1 operations applied.")))),
    in(S1, 5, part) -> ToolCallStarted("call-2", "read_file", Json.Obj("file_path" -> Json.Str("A.java"))),
    in(S1, 6, part) -> ToolCallEnded("call-2", "read_file", 3, Right(Json.Obj("text" -> Json.Str("L1: class A")))),
    in(S1, 7, part) -> ToolCallStarted("call-3", "read_file", Json.Obj("file_path" -> Json.Str("A.java"))),
    in(S1, 8, part) -> ToolCallEnded("call-3", "read_file", 5, Left("tool 'read_file' failed: offset exceeds file length")),
    in(S1, 9, part) -> Note("INFO", "course correction: rethink after step 3"),
  )

  val rest: List[(Activity.Context, Activity.Event)] = List(
    in(S1, 10, Some("11111111/task-1")) -> Exchange(Activity.Model.Bedrock, "m", 2000, Json.Obj(), Right(Json.Obj())),
    in(S2, 11, Some("22222222/task-1")) -> TaskEnded(1, None, None, Some("java.lang.RuntimeException: boom")),
    in(S1, 13, Some("11111111/task-1")) -> TaskEnded(1, Some("Fixed it.\nIn A.java."),
      Some(Json.Obj("model" -> Json.Str("m"), "ending" -> Json.Str("answered"), "latencyMs" -> Json.Num(12000))), None),
  )

  /** `events` recorded into `dir` as the development build records them, written at once. */
  def record(dir: Path, events: List[(Activity.Context, Activity.Event)]): Trajectories.Recorder => UIO[Unit] =
    recorder => ZIO.succeed(events.foreach((c, e) => recorder.now(c, e))) *> recorder.flush

  def spec = suite("transcripts")(
    test("interleaved sessions; a part named with a space; a patch that applied nothing, a failure, a repeat; a failed task") {
      for
        dir   <- ZIO.attemptBlocking(Files.createTempDirectory("trajectories"))
        _     <- record(dir, first ++ rest)(Trajectories.Recorder.make(dir))
        turns <- TrajectoryView.turns(dir)
      yield
        val one = turns.find(_.session == S1).get
        val two = turns.find(_.session == S2).get
        val found = Transcript.diagnose(one)
        assertTrue(
          turns.size == 2,
          one.request == "Fix\nthe bug", one.project.contains("/work/shop"), two.project.isEmpty,
          one.answer.contains("Fixed it.\nIn A.java."), one.ending == "answered", one.jevCalls == 1, one.llmCalls == 1,
          one.calls.map(_.loop) == Vector.fill(3)(Some("11111111/task-1/scenario2 (again)")),
          one.calls.map(_.ms) == Vector(Some(4L), Some(3L), Some(5L)),
          found.exists(_.startsWith("1 apply_patch calls applied nothing")),
          found.exists(_.contains("read_file ×1 (e.g. tool 'read_file' failed: offset exceeds")),
          found.exists(_.contains("identical calls repeated: read_file ×2")),
          found.exists(_.contains("1 course corrections: rethink after step 3")),
          Transcript.render(one).contains("[scenario2 (again)]"),
          two.ending == "failed", two.calls.isEmpty, Transcript.diagnose(two).head.startsWith("the turn failed"),
        )
    },
    test("trajectories being written: each turn comes when its task ends, once") {
      for
        dir      <- ZIO.attemptBlocking(Files.createTempDirectory("watch"))
        recorder  = Trajectories.Recorder.make(dir)
        ended    <- Queue.unbounded[Transcript.Turn]
        _        <- Watch.endedTurns(dir).runForeach(ended.offer).forkScoped
        _        <- ZIO.sleep(500.millis)
        _        <- record(dir, first)(recorder)
        none     <- ended.take.timeout(1.second)
        _        <- record(dir, rest)(recorder)
        one      <- ended.take.timeout(10.seconds)
        two      <- ended.take.timeout(10.seconds)
        _        <- record(dir, List(in(S1, 20) -> Note("INFO", "later")))(recorder)
        again    <- ended.take.timeout(1.second)
      yield assertTrue(
        none.isEmpty,
        Set(one, two).flatten.map(_.session) == Set(S1, S2),
        (one.toList ++ two).find(_.session == S1).exists(_.calls.size == 3),
        again.isEmpty,
      )
    } @@ TestAspect.withLiveClock,
  ) @@ TestAspect.timeout(60.seconds)
