package com.jamesward.soness.dev

import com.jamesward.soness.*

import zio.*
import zio.json.*
import zio.json.ast.Json

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.Instant
import scala.jdk.CollectionConverters.*

/**
 * soness's ATIF trajectories (the development build's `--debug` records them, a task a file) read back as
 * [[Transcript.Turn]]s: only the parts soness writes and reads, decoded leniently (another field is ignored), so
 * production soness reads them without the ATIF library the development build writes them with. A task's calls are its
 * own and its parts' (embedded subagents); its Jev and LLM exchanges, notes and metrics are in `extra`.
 */
object TrajectoryView:

  final case class CallExtra(timestamp: Option[String] = None) derives JsonDecoder

  final case class ToolCall(
    @jsonField("tool_call_id") id: String,
    @jsonField("function_name") functionName: String,
    arguments: Option[Json.Obj] = None,
    extra: Option[CallExtra] = None,
  ) derives JsonDecoder

  final case class ResultExtra(
    timestamp: Option[String] = None,
    @jsonField("duration_ms") durationMs: Option[Long] = None,
    @jsonField("is_error") isError: Option[Boolean] = None,
  ) derives JsonDecoder

  final case class Result(@jsonField("source_call_id") sourceCallId: Option[String] = None, content: Option[Json] = None,
      extra: Option[ResultExtra] = None) derives JsonDecoder

  final case class Observation(results: List[Result] = Nil) derives JsonDecoder

  final case class Exchange(kind: String, model: String, @jsonField("duration_ms") durationMs: Long) derives JsonDecoder

  final case class StepExtra(exchanges: Option[List[Exchange]] = None, level: Option[String] = None) derives JsonDecoder

  final case class Step(
    source: String,
    @jsonField("step_id") stepId: Int,
    timestamp: Option[String] = None,
    message: Option[Json] = None,
    @jsonField("tool_calls") toolCalls: Option[List[ToolCall]] = None,
    observation: Option[Observation] = None,
    extra: Option[StepExtra] = None,
  ) derives JsonDecoder:
    def at: Option[Instant] = timestamp.flatMap(instant)
    def text: String = message.fold("")(TrajectoryView.text)
    def calls: List[ToolCall] = toolCalls.getOrElse(Nil)
    def results: List[Result] = observation.toList.flatMap(_.results)
    def exchanges: List[Exchange] = extra.flatMap(_.exchanges).getOrElse(Nil)
    def level: Option[String] = extra.flatMap(_.level)

  final case class Soness(
    session: Option[String] = None,
    task: Option[Int] = None,
    ending: Option[String] = None,
    failure: Option[String] = None,
    metrics: Option[Json.Obj] = None,
    project: Option[String] = None,
  ) derives JsonDecoder

  final case class RootExtra(soness: Option[Soness] = None) derives JsonDecoder

  final case class Trajectory(
    @jsonField("trajectory_id") trajectoryId: Option[String] = None,
    steps: List[Step] = Nil,
    extra: Option[RootExtra] = None,
    @jsonField("subagent_trajectories") subagents: Option[List[Trajectory]] = None,
  ):
    def soness: Option[Soness] = extra.flatMap(_.soness)
    def parts: List[Trajectory] = subagents.getOrElse(Nil)
    /** Whether its task has ended (its root `extra.soness` says how). */
    def ended: Boolean = soness.exists(_.ending.nonEmpty)

  object Trajectory:
    given decoder: JsonDecoder[Trajectory] = DeriveJsonDecoder.gen[Trajectory]

  private def instant(text: String): Option[Instant] = scala.util.Try(Instant.parse(text)).toOption

  /** A message's text: a string, or its parts' texts. */
  private def text(message: Json): String = message match
    case Json.Str(s)   => s
    case Json.Arr(ps)  => ps.flatMap(_.asObject).flatMap(_.get("text")).flatMap(_.asString).mkString("\n")
    case other         => other.toJson

  def decode(json: String): Either[String, Trajectory] = json.fromJson[Trajectory]

  /** Whether `file` is a task's trajectory, by its name (`<session8>-task-N.json`). */
  def isTask(file: Path): Boolean = file.getFileName.toString.matches("""[0-9a-f]{8}-task-\d+\.json""")

  /** The task trajectories at `path`: the file, or the ones under the directory (a process's, or their parent), oldest first. */
  def files(path: Path): Task[List[Path]] =
    ZIO.attemptBlocking:
      if Files.isRegularFile(path) then List(path)
      else if !Files.isDirectory(path) then Nil
      else
        val walk = Files.walk(path, 2)
        try walk.iterator.asScala.filter(p => Files.isRegularFile(p) && isTask(p)).toList finally walk.close()
    .map(_.sortBy(p => Files.getLastModifiedTime(p).toMillis))

  def read(file: Path): Task[Trajectory] =
    ZIO.attemptBlocking(Files.readString(file, UTF_8)).flatMap(text =>
      ZIO.fromEither(decode(text)).mapError(e => IllegalArgumentException(s"$file isn't a soness trajectory: $e")))

  /** Every task's turn at `path`. */
  def turns(path: Path): Task[Vector[Transcript.Turn]] =
    files(path).flatMap(ZIO.foreach(_)(read)).map(_.flatMap(turn).toVector)

  /** A task's trajectory as a turn; none for one that isn't a task's. */
  def turn(t: Trajectory): Option[Transcript.Turn] =
    for
      soness  <- t.soness
      session <- soness.session
      task    <- soness.task
      user    <- t.steps.find(_.source == "user")
      started <- user.at
    yield
      val all = (None -> t) :: t.parts.map(p => p.trajectoryId -> p)
      val calls = all.flatMap((loop, part) => part.steps.flatMap(s => s.calls.map(c => call(loop, s, c)))).sortBy(_.startedAt)
      val notes = all.flatMap((loop, part) => part.steps.filter(_.source == "system").flatMap(s =>
        s.at.map(at => (at, loop, s.level.filter(l => l == "WARN" || l == "ERROR").fold("")(_ => "WARN ") + Transcript.cut(s.text, 300)))))
      val exchanges = all.flatMap(_._2.steps.flatMap(_.exchanges))
      val decisions = exchanges.filter(_.kind == "decision")
      val writings = exchanges.filter(_.kind != "decision")
      val times = all.flatMap(_._2.steps.flatMap(s => s.at.toList ++ s.results.flatMap(_.extra.flatMap(_.timestamp)).flatMap(instant)))
      val answer = t.steps.reverse.find(s => s.source == "agent" && s.text.nonEmpty).map(_.text)
      val events = (calls.flatMap(c => (c.startedAt, c.loop, s"${c.id} ${c.tool} ${Transcript.cut(c.arguments, 300)}") ::
        c.result.zip(c.ms).map((r, ms) => (c.startedAt.plusMillis(ms), c.loop, r.fold(
          e => s"${c.id} ${c.tool} FAILED: ${Transcript.cut(e, 300)}",
          v => s"${c.id} ${c.tool} returned in ${ms}ms: ${Transcript.cut(v, 300)}"))).toList) ++ notes)
        .sortBy(_._1).map((at, loop, text) => Transcript.Event(at, loop, text))
      Transcript.Turn(
        session = session, task = task, request = user.text, startedAt = started,
        endedAt = Option.when(t.ended)(times.maxOption.getOrElse(started)),
        calls = calls.toVector, events = events.toVector,
        jevCalls = decisions.size, jevMs = decisions.map(_.durationMs).sum,
        llmCalls = writings.size, llmMs = writings.map(_.durationMs).sum,
        warnings = notes.collect { case (_, _, text) if text.startsWith("WARN ") => text.stripPrefix("WARN ") }.toVector,
        answer = answer, metrics = soness.metrics, failure = soness.failure, project = soness.project,
      )

  private def call(loop: Option[String], step: Step, c: ToolCall): Transcript.Call =
    val result = step.results.find(_.sourceCallId.contains(c.id))
    val startedAt = c.extra.flatMap(_.timestamp).flatMap(instant).orElse(step.at).getOrElse(Instant.EPOCH)
    Transcript.Call(c.id, c.functionName, loop, c.arguments.getOrElse(Json.Obj()).toJson, startedAt,
      result.flatMap(_.extra.flatMap(_.durationMs)),
      result.map(r => (r.content.fold("")(text), r.extra.flatMap(_.isError).contains(true))).map((content, failed) =>
        if failed then Left(content) else Right(content)))

  /** The steps (the task's and its parts') whose JSON matches `regex`, each as `<trajectory> step N <time>: <step>`. */
  def search(path: Path, regex: java.util.regex.Pattern, only: Option[String], limit: Int = 50): Task[List[String]] =
    files(path).map(_.filter(f => only.forall(s => f.getFileName.toString.startsWith(s)))).flatMap: fs =>
      ZIO.foreach(fs)(f => ZIO.attemptBlocking(Files.readString(f, UTF_8)).map(_.fromJson[Json.Obj].toOption)).map: docs =>
        def steps(doc: Json.Obj): List[(String, Json.Obj)] =
          val id = doc.get("trajectory_id").flatMap(_.asString).getOrElse("?")
          doc.get("steps").flatMap(_.asArray).toList.flatten.flatMap(_.asObject).map(id -> _) ++
            doc.get("subagent_trajectories").flatMap(_.asArray).toList.flatten.flatMap(_.asObject).flatMap(steps)
        docs.flatten.iterator.flatMap(steps).map((id, s) => (id, s, s.toJson)).filter((_, _, text) => regex.matcher(text).find())
          .take(limit).map((id, s, text) =>
            s"$id step ${s.get("step_id").map(_.toJson).getOrElse("?")} ${s.get("timestamp").flatMap(_.asString).getOrElse("")}: " +
              Transcript.cut(text, 1200)).toList
