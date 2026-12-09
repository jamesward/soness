package com.jamesward.soness.dev.tools

import com.jamesward.soness.WritingContextEvalSpec.Writing
import com.jamesward.soness.dev.TrajectoryView
import com.jamesward.zio_evals.atif.Extra
import zio.*
import zio.json.*
import zio.schema.{Schema, derived}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

/**
 * An ACP writer's (Kiro's) writings from trajectories, for `WritingContextEvalSpec`: each writing's prompt, the answer it
 * got, its kind (arguments, with the tool's name, or a reply), and its trajectory file. At most N a file (default 12):
 * replies first (a quarter), then arguments spread over the file, so each run's sizes and tools are represented. A
 * run's writings are of its project, so they hold its code: keep the file out of git (`target/writings/`).
 */
object CaptureWritings:

  /** What the writer records of an exchange (`AcpWriter`). */
  final case class Request(prompt: String) derives Schema
  final case class Response(answer: String) derives Schema

  private val ArgumentsFor = """\nWrite the arguments for the tool '([^']+)'""".r

  def run(args: List[String]): Task[String] =
    val (per, rest) = args match
      case out :: "--per-file" :: n :: paths if n.toIntOption.isDefined => (n.toInt, out :: paths)
      case other                                                         => (12, other)
    rest match
      case out :: paths if paths.nonEmpty =>
        for
          files  <- Tools.files(paths.map(Path.of(_)))
          chosen <- ZIO.foreach(files)(f => writings(f).map(ws => f -> choose(ws, per)))
          all     = chosen.flatMap(_._2).zipWithIndex.map((w, i) => w.copy(id = f"w$i%03d"))
          _      <- ZIO.attemptBlocking:
                      Option(Path.of(out).toAbsolutePath.getParent).foreach(Files.createDirectories(_))
                      Files.writeString(Path.of(out), all.map(_.toJson + "\n").mkString, UTF_8)
        yield (chosen.map((f, ws) => s"${f.getFileName}: kept ${ws.size}") :+
          s"$out: ${all.size} writings (${all.count(_.kind == "reply")} replies)").mkString("\n")
      case _ => ZIO.fail(IllegalArgumentException(Tools.Usage))

  /** The writings of `file`'s trajectories that got an answer. */
  def writings(file: Path): Task[List[Writing]] =
    TrajectoryView.exchanges(file).flatMap(es => ZIO.fromEither(traverse(es.filter(_.kind == "writer"))(writing(file, _)))
      .mapBoth(e => IllegalArgumentException(s"$file: $e"), _.flatten))

  private def writing(file: Path, e: Extra.Exchange): Either[String, Option[Writing]] =
    for
      request  <- Tools.as[Request](e.request, "a writer's request")
      response <- e.response.fold(Right(None))(r => Tools.as[Response](r, "a writer's response").map(Some(_)))
    yield
      val tail = request.prompt.takeRight(700)
      val kind = if tail.contains("Answer with only the reply") then Some("reply")
                 else if tail.contains("Answer with only the arguments") then Some("arguments")
                 else None
      for
        k      <- kind
        answer <- response.map(_.answer.trim).filter(_.nonEmpty)
      yield Writing("", k, Option.when(k == "arguments")(ArgumentsFor.findFirstMatchIn(request.prompt).map(_.group(1))).flatten,
        request.prompt, answer, file.getFileName.toString)

  /** At most `per`: a quarter of them replies (at least one), the rest arguments spread over the run. */
  def choose(ws: List[Writing], per: Int): List[Writing] =
    val replies = ws.filter(_.kind == "reply").take(math.max(1, per / 4))
    val arguments = ws.filter(_.kind == "arguments")
    val room = per - replies.size
    val step = math.max(1, arguments.size / math.max(1, room))
    replies ++ (if room > 0 then arguments.zipWithIndex.collect { case (w, i) if i % step == 0 => w }.take(room) else Nil)

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => f(a).flatMap(b => acc.map(b :: _)))
