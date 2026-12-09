package com.jamesward.soness.dev.tools

import com.jamesward.soness.dev.TrajectoryView
import com.jamesward.zio_decisions.typesafe.JevDecisionEvalSpec.Fixture
import com.jamesward.zio_evals.atif.AtifJson
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.schema.{Schema, derived}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

/**
 * Jev decisions from trajectories, labelled by what their own content shows, as fixtures `JevDecisionEvalSpec` replays
 * against the real Jev in seconds. Each is one Jev request as soness sent it, with only the question it's about, and the
 * expected answer:
 *   - `part_N` (the draft's judge: did this part's test pass?): the latest run's `scenarioN() PASSED` / `FAILED` line
 *   - `newest_worked` (did this check show the work working?): its outcome's exit code 0 and no `FAILED`
 *   - `shared_cause` (do most parts fail for one cause?): whether most `FAILED` lines are followed by the same cause
 * And `shared_cause` again from the raw output of test runs (`execute_terminal_command`) with 6 or more failures.
 */
object CaptureDecisions:

  /** What the labels read of a Jev request: its questions' instructions. */
  final case class Instructions(part: Option[String] = None, latestTestRun: Option[String] = None,
      outcome: Option[String] = None) derives Schema

  /** A request made of a raw test run, as `JevDecisionEvalSpec` sends it. */
  final case class RunBody(state: String, parts: List[String], run: String) derives Schema

  def run(out: Path, paths: List[Path]): Task[String] =
    for
      files    <- Tools.files(paths)
      requests <- ZIO.foreach(files)(f => TrajectoryView.exchanges(f).map(_.filter(_.kind == "decision").flatMap(_.request.asObject)))
      runs     <- ZIO.foreach(files)(f => TrajectoryView.read(f).map(_.flatMap(_.calls).filter(_.tool == "execute_terminal_command")
                    .flatMap(_.result.flatMap(_.toOption)).map(output)))
      fromRuns <- ZIO.fromEither(traverse(runs.flatten)(fromRun)).mapError(IllegalStateException(_))
      fixtures  = distinct(requests.flatten.flatMap(questions) ++ fromRuns.flatten)
      _        <- ZIO.attemptBlocking:
                    Option(out.toAbsolutePath.getParent).foreach(Files.createDirectories(_))
                    Files.writeString(out, fixtures.map(_.toJson + "\n").mkString, UTF_8)
    yield s"$out: ${fixtures.size} fixtures: " +
      fixtures.groupBy(f => (f.kind, f.expected)).toList.sortBy(_._1.toString).map((k, fs) => s"${k._1} ${k._2}: ${fs.size}").mkString(", ")

  /** Each question of `request` that its content labels, as a fixture of the request with only that question. */
  def questions(request: Json.Obj): List[Fixture] =
    request.get("questions").flatMap(_.asObject).toList.flatMap(_.fields).flatMap: (id, question) =>
      val instructions = question.asObject.flatMap(_.get("instructions")).flatMap(_.asObject)
        .flatMap(i => AtifJson.fromObj[Instructions](i).toOption)
      instructions.flatMap(label(id, _)).map: (kind, expected) =>
        Fixture(kind, id, expected, Json.Obj(request.fields.map((k, v) => if k == "questions" then k -> Json.Obj(id -> question) else k -> v)))

  private val Digits = """(\d+)""".r
  private val ExitCode = """command_exit_code\\*"?:\s*(\d+)""".r
  private val FailedCause = """\(\) FAILED\n\s*(\S[^\n]{0,120})""".r

  def label(id: String, i: Instructions): Option[(String, Boolean)] =
    if id.startsWith("part_") then
      for
        n      <- i.part.flatMap(Digits.findFirstIn)
        run    <- i.latestTestRun
        status <- s"""scenario$n\\(\\) (PASSED|FAILED)""".r.findAllMatchIn(run).map(_.group(1)).toList.lastOption
      yield "draft-judge" -> (status == "PASSED")
    else if id == "newest_worked" then
      for
        outcome <- i.outcome.filter(_.contains("command_exit_code"))
        code    <- ExitCode.findFirstMatchIn(outcome).map(_.group(1))
      yield "check-worked" -> (code == "0" && !outcome.contains("FAILED"))
    else if id == "shared_cause" then
      val causes = i.latestTestRun.toList.flatMap(FailedCause.findAllMatchIn(_).map(_.group(1).replaceAll("\\d+", "N").takeWhile(_ != ':')))
      Option.when(causes.size >= 3)("shared-cause" -> sharedBy(causes))
    else None

  /** Whether most (70%) of `causes` are one. */
  private def sharedBy(causes: List[String]): Boolean =
    causes.groupBy(identity).values.map(_.size).max.toDouble / causes.size >= 0.7

  /** A tool result's text: the string fields of its JSON (a command's output), or the text itself. */
  private def output(result: String): String =
    result.fromJson[Json.Obj].toOption.fold(result)(_.fields.collect { case (_, Json.Str(s)) => s }.mkString("\n"))

  /** A test run with 6 or more failures as a `shared_cause` fixture, labelled by each failure's first line of cause. */
  def fromRun(run: String): Either[String, Option[Fixture]] =
    val lines = run.split('\n').toVector
    val failed = lines.indices.filter(i => """\(\)\s+FAILED""".r.findFirstIn(lines(i)).isDefined).toList
    val firsts = failed.map(i => lines.drop(i + 1).map(_.trim).find(t => t.nonEmpty && !t.startsWith("at ")).getOrElse("?"))
      .map(_.replaceAll("scenario\\d+", "<t>").replaceAll("\\d+", "N").take(100))
    if failed.size < 6 || firsts.exists(f => f.contains("FAILED") || f.contains("PASSED")) then Right(None)
    else
      val parts = """scenario(\d+)\(\)""".r.findAllMatchIn(run).map(_.group(1).toInt).toList.distinct.sorted.map(n => s"scenario$n")
      AtifJson.toObj(RunBody("Implement EasyRacer scenarios in Java 25", parts, run.takeRight(30000)))
        .map(body => Some(Fixture("shared-cause", "shared_cause", sharedBy(firsts), body)))

  /** Each fixture once: a request (its first 4,000 characters) of a kind seen before is left out. */
  private def distinct(fixtures: List[Fixture]): List[Fixture] =
    fixtures.foldLeft((Set.empty[(String, String)], Vector.empty[Fixture])) { case ((seen, out), f) =>
      val key = f.kind -> f.body.toJson.take(4000)
      if seen(key) then (seen, out) else (seen + key, out :+ f)
    }._2.toList

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
