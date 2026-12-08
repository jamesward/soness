package com.jamesward.soness.trajectory

import com.jamesward.soness.Activity
import com.jamesward.soness.dev.Debugging
import com.jamesward.soness.trajectory.Recording.{Key, State}
import com.jamesward.zio_decisions.orchestration.ParallelLoop
import com.jamesward.zio_evals.atif.Atif
import zio.*

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption}
import java.time.Instant
import java.util.concurrent.atomic.AtomicReference

/**
 * A soness process's activity recorded as ATIF trajectories, a file each, in a directory of the process's own: each
 * task's (`<session8>-task-N.json`), each session's events outside its tasks (`<session8>-session.json`), and the
 * process's (`process-<pid>.json`, with the ACP messages: processes sharing a directory, `SONESS_TRAJECTORIES`, keep
 * theirs apart). A file is rewritten as its trajectory changes (at most every
 * [[FlushEvery]], and when its task ends), whole, so it can be read while the process runs.
 */
object Trajectories:

  val FlushEvery: Duration = 1.second

  /** Where the development build's processes write theirs: `target/trajectories` next to `target/logs`. */
  lazy val root: Path = Debugging.logsDir.resolveSibling("trajectories")

  /**
   * The directory of a process named `name`: `SONESS_TRAJECTORIES` when it's set (the evals collect every run's under
   * one), else one named for the process and when it started in [[root]].
   */
  def directory(name: String): Path =
    sys.env.get("SONESS_TRAJECTORIES").filter(_.trim.nonEmpty).map(Path.of(_).toAbsolutePath).getOrElse:
      val at = java.time.LocalDateTime.now.truncatedTo(java.time.temporal.ChronoUnit.SECONDS).toString.replace(':', '-')
      root.resolve(s"$name-$at")

  def fileName(key: Key): String = key match
    case Key.Process          => s"process-${ProcessHandle.current.pid}.json"
    case Key.Session(s)       => s"${s.take(8)}-session.json"
    case Key.Task(s, task)    => s"${s.take(8)}-task-$task.json"

  private val currentDir = AtomicReference(Option.empty[Path])

  /** This process's trajectories, once [[layer]] has set them up: what self-improvement takes as evidence of its work. */
  def current: Option[Path] = currentDir.get

  /** The recorder: the recording so far, and the trajectories changed since they were last written. */
  final case class Recorder(dir: Path, state: AtomicReference[(State, Set[Key])]) extends Activity.Recorder:

    def record(context: Activity.Context, event: Activity.Event): UIO[Unit] =
      ZIO.succeed(now(context, event)) *> (event match
        case _: Activity.Event.TaskEnded => flush
        case _                           => ZIO.unit)

    /** Records at once (a logger can't wait). */
    def now(context: Activity.Context, event: Activity.Event): Unit =
      state.updateAndGet: (s, dirty) =>
        val (next, key) = Recording.step(s, context, event)
        (next, dirty + key)
      ()

    def recording: State = state.get._1

    /** Writes the trajectories that changed; a write that fails is logged, and tried again with the next change. */
    def flush: UIO[Unit] = ZIO.suspendSucceed:
      // taken when the flush runs, not when it's built: the periodic flush is built once
      val (s, dirty) = state.getAndUpdate((s, _) => (s, Set.empty))
      ZIO.foreachDiscard(dirty)(key => ZIO.foreachDiscard(Rendering.trajectory(s, key))(t => write(dir.resolve(fileName(key)), Atif.encode(t))))
        .catchAllCause(c => ZIO.succeed(state.updateAndGet((s, d) => (s, d ++ dirty))) *>
          ZIO.logWarningCause(s"writing trajectories to $dir failed", c))

    private def write(file: Path, text: String): Task[Unit] =
      ZIO.attemptBlocking:
        Files.createDirectories(file.getParent)
        val temporary = file.resolveSibling(s".${file.getFileName}.tmp")
        Files.writeString(temporary, text, UTF_8)
        Files.move(temporary, file, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
      .unit

  object Recorder:
    def make(dir: Path): Recorder = Recorder(dir, AtomicReference((State(), Set.empty[Key])))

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
        _ <- ZIO.succeed(currentDir.set(Some(dir)))
        _ <- ZIO.addFinalizer(recorder.flush)
        _ <- recorder.flush.repeat(Schedule.spaced(FlushEvery)).forkScoped
        _ <- Activity.recorder.locallyScoped(Some(recorder))
        _ <- ZIO.withLoggerScoped(notes(recorder))
        _ <- ZIO.logInfo(s"trajectories: $dir")
      yield ()

  /** [[layer]] for a process named `name`, in its [[directory]]. */
  def named(name: String): ZLayer[Any, Nothing, Unit] = ZLayer.suspend(layer(directory(name)))
