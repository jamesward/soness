package com.jamesward.soness.dev

import com.jamesward.soness.*
import com.jamesward.zio_decisions.orchestration.ProcessTree
import com.jamesward.zioacp.schema.ToolKind
import zio.*
import zio.json.*
import zio.json.ast.Json

import java.nio.file.{Path, Paths}

/**
 * The development build's transcript tools, for soness working on soness (`on`: a clone of its repository, by
 * default): each task of a session there gets the transcript tools on soness's trajectories ([[TranscriptTools]]) and
 * `watch_trajectories`, a managed watch of a process's trajectories (`/status` shows it, `/stop` ends it). Each turn
 * that ends there (another session's) is judged against the watch's instructions and, when it shows something to act
 * on, worked on as a background task of the session, one at a time, with what the turn shows as its context; that task
 * can't edit the watched turn's files.
 */
final class Transcripts(on: Path => Boolean = Observer.isSoness) extends Extension:

  override val endsTurn: Set[String] = Set(TranscriptTools.WatchTrajectories.name)

  override def tools(task: Extension.Task): Option[Toolset] =
    task.session.cwd.filter(on).map(root => TranscriptTools.toolset(Some(root), Some((file, instructions) => watch(task.session, file, instructions))))

  private def watch(session: Extension.Session, file: Path, instructions: String): zio.Task[String] =
    for
      _       <- ZIO.fail(IllegalArgumentException(s"$file doesn't exist")).unlessZIO(ZIO.attemptBlocking(java.nio.file.Files.exists(file)))
      already <- session.tree.subtree(session.node).map(_.find(n => n.state == ProcessTree.State.Running && n.kind == ProcessTree.Kind.Task &&
                   n.detail.exists(_.startsWith(s"$file: "))))
      out     <- already.fold(start(session, file, instructions))(n =>
                   ZIO.succeed(s"$file is already watched, as process [${n.id}]. This request is done: reply that the watch runs."))
    yield out

  private def start(session: Extension.Session, file: Path, instructions: String): zio.Task[String] =
    for
      // what has ended there now: the watch tells what ends from here, whenever its fiber gets to start
      already <- Watch.endedIds(file)
      started <- Promise.make[Nothing, ProcessTree.Id]
      _       <- session.fork(ZIO.logAnnotate("session", session.id):
                   session.tree.child(Some(session.node), ProcessTree.Kind.Task, s"watch ${file.getFileName}", Some(s"$file: ${Transcripts.short(instructions)}")): id =>
                     started.succeed(id) *> Watch.endedTurns(file, already = Some(already)).filter(_.session != session.id)
                       .mapZIO(turn => react(session, file, instructions, turn)
                         .catchAllCause(c => ZIO.logWarningCause(s"watch of $file: acting on turn ${turn.id} failed", c)))
                       .runDrain
                 .catchAllCause(c => ZIO.logInfoCause(s"watch of $file ended", c)))
      id      <- started.await
      _       <- ZIO.logInfo(s"watching $file as process [$id]: $instructions")
    yield s"Started: $file is watched from now on, in the background, as process [$id]. Each turn that ends there will be " +
      s"judged against the instructions and, when it shows something to act on, worked on in this session, one at a time " +
      s"(this session's replies say so as it happens). /stop $id stops the watch. This request is done: reply that the " +
      "watch runs; nothing else is needed now."

  /** A watched turn that ended: judged against the instructions, and worked on (and waited for) when it shows something. */
  private def react(session: Extension.Session, file: Path, instructions: String, turn: Transcript.Turn): zio.Task[Unit] =
    val seen = Transcript.render(turn, 12000)
    for
      harness <- session.harness
      p       <- harness.judge(s"The instructions: $instructions\n\nA turn just ended in the watched trajectories $file:\n$seen",
                   "Does this turn show something about the agent's own working to act on, as the instructions ask?",
                   "it shows a problem or an improvement the instructions are about: a failure, a wrong, missing or misleading " +
                     "answer, failed or repeated calls, a slow step, work going round in circles",
                   "it went as it should: answered, without failures, repeats or wasted time worth acting on")
                   .catchAllCause(c => ZIO.logWarningCause("judging a watched turn failed; acting on it", c).as(1.0))
      _       <- ZIO.logInfo(f"watch: turn ${turn.id} ended (${turn.ending}); act on it: p $p%.2f")
      _       <- if p < Transcripts.ActOn then session.say(s"Watched turn ${turn.id} ended (${turn.ending}): nothing to act on.")
                 else
                   session.say(s"Watched turn ${turn.id} ended (${turn.ending}); acting on it: ${Transcript.diagnose(turn).headOption.getOrElse("")}") *>
                     work(session, file, instructions, turn, seen)
    yield ()

  /** The watched turn worked on as a background task of the session; done when that task ends. */
  private def work(session: Extension.Session, file: Path, instructions: String, turn: Transcript.Turn, seen: String): zio.Task[Unit] =
    val prompt = Transcripts.prompt(file, instructions, turn)
    val forbidden = turn.calls.flatMap(c => c.arguments.fromJson[Json.Obj].toOption.toList)
      .flatMap(ToolCallView.locations).map(l => Paths.get(l.path).getFileName.toString).toSet
    for
      done    <- Promise.make[Nothing, Unit]
      root     = session.cwd.getOrElse(Paths.get("."))
      // the transcript tools to see the turn whole; no watches of its own: it acts on what it's shown
      toolset  = Transcripts.guarded(WebFetch.combine(session.toolset, TranscriptTools.toolset(Some(root), None)), forbidden)
      _       <- session.background(prompt, Transcripts.Label): bg =>
                   (for
                     (skills, known) <- session.contextOf(root, Nil)
                     harness         <- session.harness
                     context          = (s"What the watched turn shows (from $file):\n$seen" :: known.toList).mkString("\n\n")
                     result          <- harness.run(prompt, bg.reported(toolset), skills, Some(context), bg.steering)
                   yield result.answer).ensuring(done.succeed(()))
      _       <- done.await
    yield ()

object Transcripts:

  /** What marks a watch's tasks' messages and tool calls in the chat. */
  val Label = "watch"

  /** How likely, by Jev, a watched turn must be to show something to act on before it's worked on. */
  val ActOn = 0.6

  def short(text: String): String = if text.length <= 80 then text else text.take(77) + "…"

  def prompt(file: Path, instructions: String, turn: Transcript.Turn): String =
    s"""$instructions
       |
       |A turn of the soness transcript being watched ($file) just ended: turn ${turn.id} ("${Transcript.cut(turn.request, 200)}"),
       |${turn.ending}. That turn was an agent (soness) working on its own user's request in its own project
       |(${turn.project.getOrElse("another directory")}), not this one: don't redo that request's work, and don't edit
       |anything of that project or this project's copies of it (eval fixtures). What matters is how the agent did it: what in its transcript shows the
       |harness (this project) failing, wasting calls or time, going in circles or misleading the user. What it shows
       |is in the context; transcript_turn, transcript_call and transcript_search (path $file, turn ${turn.id}) show
       |it in full. Act on it as the instructions say: find the cause in this project's code, make the change, add or
       |update a test that shows it, and run the relevant tests. When there's nothing in this project's code to
       |change (the cause is the model, or the turn went well), say so and change nothing.""".stripMargin

  /**
   * `toolset` with its edits of files named in `forbidden` refused: a watch's task improves the agent, and the watched
   * turn's files (or this project's copies of them, its eval fixtures) are that turn's work, not this one's.
   */
  def guarded(toolset: Toolset, forbidden: Set[String]): Toolset =
    if forbidden.isEmpty then toolset
    else new Toolset:
      val tools: Chunk[ToolSpec] = toolset.tools
      def call(name: String, arguments: Json.Obj): zio.Task[Json] =
        val annotations = toolset.tools.find(_.name == name).flatMap(_.annotations)
        val touched = ToolCallView.locations(arguments).map(l => Paths.get(l.path).getFileName.toString).filter(forbidden)
        if ToolCallView.kind(name, annotations) != ToolKind.Edit || touched.isEmpty then toolset.call(name, arguments)
        else ZIO.fail(IllegalArgumentException(s"not edited: ${touched.mkString(", ")} is the watched turn's work (its project's " +
          "file, or a copy of it). This task improves the agent that did that turn (this project's harness code), not that work."))
