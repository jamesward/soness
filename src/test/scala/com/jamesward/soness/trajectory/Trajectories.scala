package com.jamesward.soness.trajectory

import com.jamesward.soness.Activity
import com.jamesward.soness.dev.Debugging
import com.jamesward.soness.trajectory.Recording.State
import com.jamesward.zio_decisions.orchestration.ParallelLoop
import com.jamesward.zio_evals.TrajectoryFiles
import zio.*

import java.nio.file.Path
import java.time.{Instant, ZoneId}
import java.time.temporal.ChronoUnit
import java.util.concurrent.atomic.AtomicReference

/**
 * A soness process's sessions recorded as ATIF trajectories, a file a session (`<date-time>-<session8>.json`, when it
 * started, in local time), its tasks embedded in it: every process's in one directory. A file is rewritten whole as its
 * session goes on (at most every [[FlushEvery]], and when a task ends), so it can be read while the process runs.
 * What belongs to no session is only in the debug log.
 */
object Trajectories:

  val FlushEvery: Duration = 1.second

  /** Where the development build's processes write theirs: `target/trajectories` next to `target/logs`. */
  lazy val root: Path = Debugging.logsDir.resolveSibling("trajectories")

  /** Where they're written: `SONESS_TRAJECTORIES` when it's set (an eval run collects its own), else [[root]]. */
  def directory: Path =
    sys.env.get("SONESS_TRAJECTORIES").filter(_.trim.nonEmpty).map(Path.of(_).toAbsolutePath).getOrElse(root)

  /** A session's file, named for when it started (in local time) and its id's first 8 characters. */
  def fileName(session: String, startedAt: Instant): String =
    val at = startedAt.atZone(ZoneId.systemDefault).toLocalDateTime.truncatedTo(ChronoUnit.SECONDS).toString.replace(':', '-')
    s"$at-${session.take(8)}.json"

  private val currentRecorder = AtomicReference(Option.empty[Recorder])

  /** A session of this process's trajectory file, once [[layer]] records them: the evidence of the session's work. */
  def fileOf(session: String): Option[Path] = currentRecorder.get.flatMap(_.fileOf(session))

  /** The recorder: the recording so far, and the sessions changed since they were last written. */
  final case class Recorder(dir: Path, state: AtomicReference[(State, Set[String])]) extends Activity.Recorder:

    def record(context: Activity.Context, event: Activity.Event): UIO[Unit] =
      ZIO.succeed(now(context, event)) *> (event match
        case _: Activity.Event.TaskEnded => flush
        case _                           => ZIO.unit)

    /** Records at once (a logger can't wait). */
    def now(context: Activity.Context, event: Activity.Event): Unit =
      state.updateAndGet: (s, dirty) =>
        val (next, session) = Recording.step(s, context, event)
        (next, dirty ++ session)
      ()

    def recording: State = state.get._1

    /** `session`'s file, once it's been seen. */
    def fileOf(session: String): Option[Path] =
      recording.sessions.get(session).map(o => dir.resolve(fileName(session, o.startedAt)))

    /** Writes the trajectories that changed; a write that fails is logged, and tried again with the next change. */
    def flush: UIO[Unit] = ZIO.suspendSucceed:
      // taken when the flush runs, not when it's built: the periodic flush is built once
      val (s, dirty) = state.getAndUpdate((s, _) => (s, Set.empty))
      ZIO.foreachDiscard(dirty)(session => ZIO.foreachDiscard(Rendering.session(s, session))(t =>
        TrajectoryFiles.writeAtomically(dir.resolve(fileName(session, s.sessions(session).startedAt)), t, indent = None)))
        .catchAllCause(c => ZIO.succeed(state.updateAndGet((s, d) => (s, d ++ dirty))) *>
          ZIO.logWarningCause(s"writing trajectories to $dir failed", c))

  object Recorder:
    def make(dir: Path): Recorder = Recorder(dir, AtomicReference((State(), Set.empty[String])))

  /** What soness logs at info level and above, as notes of the trajectory it's logged in (a course correction, a warning). */
  private def notes(recorder: Recorder): ZLogger[String, Unit] =
    new ZLogger[String, Unit]:
      def apply(trace: Trace, fiberId: FiberId, logLevel: LogLevel, message: () => String, cause: Cause[Any],
          context: FiberRefs, spans: List[LogSpan], annotations: Map[String, String]): Unit =
        if logLevel >= LogLevel.Info then
          val text = message() + (if cause.isEmpty then "" else s"\n${cause.prettyPrint}")
          val loop = context.get(ParallelLoop.currentLoop).flatten
          recorder.now(Activity.Context(Instant.now, annotations.get("session"), loop), Activity.Event.Note(logLevel.label, text))

  /** Records the program's activity into `dir` (in a `bootstrap`, the whole process's), written until it ends. */
  def layer(dir: Path): ZLayer[Any, Nothing, Unit] =
    ZLayer.scoped:
      val recorder = Recorder.make(dir)
      for
        _ <- ZIO.succeed(currentRecorder.set(Some(recorder)))
        _ <- ZIO.addFinalizer(recorder.flush)
        _ <- recorder.flush.repeat(Schedule.spaced(FlushEvery)).forkScoped
        _ <- Activity.recorder.locallyScoped(Some(recorder))
        _ <- ZIO.withLoggerScoped(notes(recorder))
        _ <- ZIO.logInfo(s"trajectories: $dir")
      yield ()

  /** [[layer]] in the [[directory]]. */
  val default: ZLayer[Any, Nothing, Unit] = ZLayer.suspend(layer(directory))
