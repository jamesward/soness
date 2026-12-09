package com.jamesward.soness.dev.tools

import com.jamesward.soness.Transcript
import com.jamesward.soness.dev.TrajectoryView
import com.jamesward.zio_evals.atif.AtifJson
import zio.*
import zio.json.ast.Json
import zio.schema.Schema

import java.nio.file.Path

/**
 * Tools for iterating on soness, on what its runs recorded: the trajectories the development build and the evals write
 * (`target/trajectories`, `target/evals/logs/<label>/`) and the evals' records (`target/evals/<eval>.jsonl`).
 * `./sbta "tools <command> <args>"` (`Test/runMain com.jamesward.soness.dev.tools.Tools`):
 *
 *   - `diagnose <path>`: each task's diagnosis (`Transcript.diagnose`): failures, repeats, course corrections, time
 *   - `summary <label-prefix>`: the parallel-tasks eval's runs by label and task: parts passed, time, Jev and LLM calls
 *   - `capture-behavior …`: a Bedrock exchange as an LLM behavior fixture ([[CaptureBehavior]])
 *   - `capture-decisions <out.jsonl> <path>…`: Jev decisions as labelled fixtures ([[CaptureDecisions]])
 *   - `capture-writings <out.jsonl> [--per-file N] <path>…`: a writer's writings ([[CaptureWritings]])
 *
 * A path is a session's trajectory file or a directory of them (an eval run's, or `target/trajectories`).
 */
object Tools extends ZIOAppDefault:

  val Usage: String =
    """usage: tools <command> <args>
      |  diagnose <trajectory-file-or-dir>
      |  summary <label-prefix>
      |  capture-behavior <path> <name> <description> <check>[,<check>…] [--tool T] [--match TEXT] [--first] [--no-call] [--observed TEXT]
      |  capture-decisions <out.jsonl> <path>…
      |  capture-writings <out.jsonl> [--per-file N] <path>…""".stripMargin

  def run: ZIO[ZIOAppArgs, Any, Any] =
    getArgs.flatMap(args => command(args.toList)).flatMap(Console.printLine(_)).tapError(e => Console.printLineError(e.toString).ignore)

  def command(args: List[String]): Task[String] = args match
    case "diagnose" :: path :: Nil          => diagnose(Path.of(path))
    case "summary" :: prefix :: Nil         => RunSummary.report(prefix)
    case "capture-behavior" :: rest         => CaptureBehavior.run(rest)
    case "capture-decisions" :: out :: rest if rest.nonEmpty => CaptureDecisions.run(Path.of(out), rest.map(Path.of(_)))
    case "capture-writings" :: rest         => CaptureWritings.run(rest)
    case _                                  => ZIO.fail(IllegalArgumentException(Usage))

  /** Each task's diagnosis, in the order they started. */
  def diagnose(path: Path): Task[String] =
    TrajectoryView.turns(path).map: turns =>
      if turns.isEmpty then s"no tasks in the session trajectories at $path"
      else turns.sortBy(_.startedAt).map(t =>
        s"${t.id} (${t.ending}): ${Transcript.cut(t.request, 100)}" + Transcript.diagnose(t).map("\n  - " + _).mkString).mkString("\n")

  /** A recorded JSON value (an exchange's request or response) as what the tool reads of it. */
  def as[A: Schema](json: Json, what: String): Either[String, A] =
    json.asObject.toRight(s"$what isn't an object").flatMap(o => AtifJson.fromObj[A](o).left.map(e => s"$what: $e"))

  /** The session trajectory files at each of `paths`, in the order given. */
  def files(paths: List[Path]): Task[List[Path]] = ZIO.foreach(paths)(TrajectoryView.files).map(_.flatten)
