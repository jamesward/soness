package com.jamesward.soness.dev

import com.jamesward.soness.*
import com.jamesward.soness.trajectory.Rendering
import com.jamesward.zio_evals.atif.*
import com.jamesward.zio_evals.atif.AtifJson.given
import zio.*
import zio.json.*
import zio.schema.Schema

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.Instant
import scala.jdk.CollectionConverters.*

/**
 * soness's ATIF trajectories (the development build's `--debug` records them, a task a file) read back as
 * [[Transcript.Turn]]s, with zio-evals' ATIF model and the `extra` soness writes ([[Rendering]]'s). A task's calls
 * are its own and its parts' (embedded subagents); its Jev and LLM exchanges, notes and metrics are in `extra`. A file
 * that isn't valid ATIF, or whose `extra` isn't what soness writes, fails to read: soness wrote it.
 */
object TrajectoryView:

  /** Whether `file` is a task's trajectory, by its name (`<session8>-task-N.json`). */
  def isTask(file: Path): Boolean = file.getFileName.toString.matches("""[0-9a-f]{8}-task-\d+\.json""")

  /** The task trajectories at `path`: the file, or the ones under the directory (a process's, or their parent), oldest first. */
  def files(path: Path): zio.Task[List[Path]] =
    ZIO.attemptBlocking:
      if Files.isRegularFile(path) then List(path)
      else if !Files.isDirectory(path) then Nil
      else
        val walk = Files.walk(path, 2)
        try walk.iterator.asScala.filter(p => Files.isRegularFile(p) && isTask(p)).toList finally walk.close()
    .map(_.sortBy(p => Files.getLastModifiedTime(p).toMillis))

  def trajectory(file: Path): zio.Task[Trajectory] =
    ZIO.attemptBlocking(Files.readString(file, UTF_8)).flatMap(text =>
      ZIO.fromEither(Atif.decode(text)).mapError(e => IllegalArgumentException(s"$file isn't an ATIF trajectory: $e")))

  /** A task's turn, from its trajectory file. */
  def read(file: Path): zio.Task[Transcript.Turn] =
    trajectory(file).flatMap(t => ZIO.fromEither(turn(t)).mapError(e => IllegalArgumentException(s"$file: $e")))

  /** Every task's turn at `path`. */
  def turns(path: Path): zio.Task[Vector[Transcript.Turn]] =
    files(path).flatMap(ZIO.foreach(_)(read)).map(_.toVector)

  private def extra[A: Schema](obj: Option[zio.json.ast.Json.Obj], what: String): Either[String, Option[A]] =
    obj.fold(Right(None))(o => AtifJson.fromObj[A](o).map(Some(_)).left.map(e => s"$what: $e"))

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))

  private def instant(text: String, what: String): Either[String, Instant] =
    scala.util.Try(Instant.parse(text)).toEither.left.map(_ => s"$what: not an instant: $text")

  private def text(content: Content): String = content match
    case Content.Text(text)   => text
    case Content.Parts(parts) => parts.map {
        case ContentPart.Text(text)    => text
        case ContentPart.Image(source) => s"[image ${source.path}]"
        case ContentPart.Audio(source) => s"[audio ${source.path}]"
      }.mkString("\n")

  private def at(step: Step): Either[String, Instant] =
    step.timestamp.flatMap(_.toInstant).toRight(s"step ${step.stepId} has no timestamp")

  /** What one trajectory (the task's own, or a part's) holds. */
  private final case class Read(calls: List[Transcript.Call], notes: List[Transcript.Event],
      exchanges: List[Rendering.ExchangeExtra], times: List[Instant])

  private def readSteps(loop: Option[String], t: Trajectory): Either[String, Read] =
    traverse(t.steps.toList)(step => readStep(loop, step)).map(rs =>
      Read(rs.flatMap(_.calls), rs.flatMap(_.notes), rs.flatMap(_.exchanges), rs.flatMap(_.times)))

  private def readStep(loop: Option[String], step: Step): Either[String, Read] =
    step match
      case _: Step.User => at(step).map(a => Read(Nil, Nil, Nil, List(a)))
      case s: Step.System =>
        for
          a    <- at(s)
          note <- extra[Rendering.NoteExtra](s.extra, s"step ${s.stepId}")
          warn  = note.exists(n => n.level == "WARN" || n.level == "ERROR")
        yield Read(Nil, List(Transcript.Event(a, loop, (if warn then "WARN " else "") + Transcript.cut(text(s.message), 300))), Nil, List(a))
      case a: Step.Agent =>
        for
          start     <- at(a)
          stepExtra <- extra[Rendering.StepExtra](a.extra, s"step ${a.stepId}")
          results    = a.observation.toList.flatMap(_.results.toList)
          calls     <- traverse(a.toolCalls)(c => call(loop, start, c, results.find(_.sourceCallId.contains(c.id))))
        yield Read(calls.map(_._1), Nil, stepExtra.toList.flatMap(_.exchanges), start :: calls.flatMap(_._2))

  /** A call and its result, and when its result came. */
  private def call(loop: Option[String], stepAt: Instant, c: ToolCall, result: Option[ObservationResult])
      : Either[String, (Transcript.Call, Option[Instant])] =
    for
      callExtra   <- extra[Rendering.CallExtra](c.extra, s"call ${c.id.value}")
      startedAt   <- callExtra.fold(Right(stepAt))(e => instant(e.timestamp, s"call ${c.id.value}"))
      resultExtra <- result.fold(Right(None))(r => extra[Rendering.ResultExtra](r.extra, s"result of ${c.id.value}"))
      endedAt     <- resultExtra.fold(Right(None))(e => instant(e.timestamp, s"result of ${c.id.value}").map(Some(_)))
    yield
      val content = result.flatMap(_.content).fold("")(text)
      (Transcript.Call(c.id.value, c.functionName, loop, c.arguments.toJson, startedAt, resultExtra.map(_.durationMs),
        result.map(_ => if resultExtra.exists(_.isError) then Left(content) else Right(content))), endedAt)

  /** A task's trajectory as its turn; an error for one that isn't a soness task's. */
  def turn(t: Trajectory): Either[String, Transcript.Turn] =
    for
      root    <- extra[Rendering.RootExtra](t.extra, "the trajectory's extra").flatMap(_.toRight("no extra: not soness's"))
      soness   = root.soness
      session <- soness.session.toRight("no session: not a task's")
      task    <- soness.task.toRight("no task: not a task's")
      user    <- t.steps.collectFirst { case u: Step.User => u }.toRight("no user step")
      started <- at(user)
      parts   <- traverse((None -> t) :: t.subagentTrajectories.map(p => p.trajectoryId.map(_.value) -> p))((loop, p) => readSteps(loop, p))
    yield
      val calls = parts.flatMap(_.calls).sortBy(_.startedAt)
      val exchanges = parts.flatMap(_.exchanges)
      val (decisions, writings) = exchanges.partition(_.kind == Rendering.kindName(Activity.Model.Decision))
      val ended = soness.ending.nonEmpty
      val answer = t.steps.toList.reverse.collectFirst { case a: Step.Agent if text(a.message).nonEmpty => text(a.message) }
      val callEvents = calls.flatMap(c => Transcript.Event(c.startedAt, c.loop, s"${c.id} ${c.tool} ${Transcript.cut(c.arguments, 300)}") ::
        c.result.zip(c.ms).map((r, ms) => Transcript.Event(c.startedAt.plusMillis(ms), c.loop, r.fold(
          e => s"${c.id} ${c.tool} FAILED: ${Transcript.cut(e, 300)}",
          v => s"${c.id} ${c.tool} returned in ${ms}ms: ${Transcript.cut(v, 300)}"))).toList)
      val notes = parts.flatMap(_.notes)
      Transcript.Turn(
        session = session, task = task, request = text(user.message), startedAt = started,
        endedAt = Option.when(ended)(parts.flatMap(_.times).maxOption.getOrElse(started)),
        calls = calls.toVector, events = (callEvents ++ notes).sortBy(_.at).toVector,
        jevCalls = decisions.size, jevMs = decisions.map(_.durationMs).sum,
        llmCalls = writings.size, llmMs = writings.map(_.durationMs).sum,
        warnings = notes.map(_.text).collect { case w if w.startsWith("WARN ") => w.stripPrefix("WARN ") }.toVector,
        answer = answer, metrics = soness.metrics, failure = soness.failure, project = soness.project,
      )

  /** The steps (the task's and its parts') whose ATIF matches `regex`, each as `<trajectory> step N <time>: <step>`. */
  def search(path: Path, regex: java.util.regex.Pattern, only: Option[String], limit: Int = 50): zio.Task[List[String]] =
    files(path).map(_.filter(f => only.forall(s => f.getFileName.toString.startsWith(s)))).flatMap(ZIO.foreach(_)(trajectory)).flatMap: ts =>
      def steps(t: Trajectory): List[(String, Step)] =
        t.steps.toList.map(t.trajectoryId.fold("?")(_.value) -> _) ++ t.subagentTrajectories.flatMap(steps)
      ZIO.fromEither(traverse(ts.flatMap(steps))((id, s) => AtifJson.toJson(s).map(j => (id, s, j.toJson))))
        .mapError(IllegalStateException(_))
        .map(_.filter((_, _, json) => regex.matcher(json).find()).take(limit)
          .map((id, s, json) => s"$id step ${s.stepId} ${s.timestamp.fold("")(_.value)}: ${Transcript.cut(json, 1200)}"))
