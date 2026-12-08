package com.jamesward.soness.dev

import com.jamesward.soness.*

import zio.*
import zio.json.ast.Json

import java.nio.file.Path

/**
 * Tools on soness's own transcripts (the trajectories the development build records with `--debug`, a task a file in
 * a process's directory under its build's `target/trajectories`), so a session can see what another did: the turns
 * there, one turn's diagnosis and timeline, one call's arguments and result whole, and a search of the steps. Read-only.
 * And `watch_trajectories`, which starts a managed process that sends the turns there, as they end, through the
 * harness ([[SonessAgent]] supplies what it does).
 */
object TranscriptTools:

  private def schema(required: List[String], properties: (String, String, String)*): Json.Obj =
    Json.Obj(
      "type" -> Json.Str("object"),
      "properties" -> Json.Obj(properties.map((n, t, d) => n -> (Json.Obj("type" -> Json.Str(t), "description" -> Json.Str(d)): Json))*),
      "required" -> Json.Arr(required.map(Json.Str(_))*),
    )

  private val readOnly = Some(Json.Obj("readOnlyHint" -> Json.Bool(true)))
  private val path = ("path", "string",
    "A soness process's trajectories directory (target/trajectories/<process>), or one task's trajectory file")

  val Turns = ToolSpec("transcript_turns", "Lists the turns in soness trajectories: each turn's id (session/task), request, " +
    "ending, time, calls and failed calls, newest last.", schema(List("path"), path), None, readOnly)
  val Turn = ToolSpec("transcript_turn", "Shows one turn of soness trajectories: its request, a diagnosis (what failed, repeated, " +
    "ran slow, was corrected), its answer, and its timeline of tool calls and notes, with times from its start.",
    schema(List("path", "turn"), path, ("turn", "string", "The turn's id (session/task, as transcript_turns lists it), or `last`")),
    None, readOnly)
  val CallTool = ToolSpec("transcript_call", "Shows one tool call of a turn whole: its arguments and its result or error.",
    schema(List("path", "turn", "call"), path, ("turn", "string", "The turn's id, or `last`"), ("call", "string", "The call's id (call-N)")),
    None, readOnly)
  val Search = ToolSpec("transcript_search", "Searches soness trajectories' steps for a regular expression (their messages, " +
    "tool calls and results, and their Jev and LLM exchanges whole): each matching step, cut, with its trajectory and time.",
    schema(List("path", "pattern"), path, ("pattern", "string", "The regular expression (Java syntax)"),
      ("turn", "string", "Only this turn's session")), None, readOnly)

  val WatchTrajectories = ToolSpec("watch_trajectories", "Starts watching a soness process's trajectories (the directory its " +
    "--debug writes under its build's target/trajectories): a managed process that, each time a turn there ends, has " +
    "that turn judged against the instructions and, when it shows something to act on, works on it as a task of this " +
    "session (with the transcript tools). It returns at once and runs until stopped (/stop with its id, or a request to " +
    "stop watching). For requests like \"watch target/trajectories/soness-dev-… and improve soness from what you see\".",
    schema(List("path", "instructions"), path, ("instructions", "string", "What to do with what's seen, in the user's words")),
    None)

  val Reading: Chunk[ToolSpec] = Chunk(Turns, Turn, CallTool, Search)

  /** The transcript tools, and `watch_trajectories` calling `watch(path, instructions)` (when given). */
  def toolset(root: Option[Path], watch: Option[(Path, String) => Task[String]]): Toolset =
    new Toolset:
      val tools: Chunk[ToolSpec] = Reading ++ watch.map(_ => WatchTrajectories)
      def call(name: String, arguments: Json.Obj): Task[Json] =
        def str(k: String) = arguments.get(k).flatMap(_.asString).filter(_.trim.nonEmpty)
        def need(k: String) = ZIO.fromOption(str(k)).orElseFail(IllegalArgumentException(s"$k is required"))
        val file = need("path").map(p => root.fold(Path.of(p))(_.resolve(p)).toAbsolutePath.normalize)
        def turns(f: Path) = TrajectoryView.turns(f)
        def turn(f: Path) = need("turn").flatMap: id =>
          turns(f).flatMap(ts => ZIO.fromOption(if id == "last" then ts.findLast(_.endedAt.isDefined).orElse(ts.lastOption) else ts.find(_.id == id))
            .orElseFail(IllegalArgumentException(s"no turn $id there; transcript_turns lists them")))
        name match
          case "transcript_turns" =>
            file.flatMap(turns).map: ts =>
              Json.Obj("turns" -> Json.Arr(ts.takeRight(50).map(t => Json.Str(
                s"${t.id}: ${t.ending}, ${t.wallMs.fold("running")(ms => s"${ms / 1000}s")}, ${t.calls.size} calls (${t.calls.count(_.failed)} failed): " +
                  Transcript.cut(t.request, 160)))*), "count" -> Json.Num(ts.size))
          case "transcript_turn" => file.flatMap(turn).map(t => Json.Obj("text" -> Json.Str(Transcript.render(t))))
          case "transcript_call" =>
            (file.flatMap(turn) <*> need("call")).flatMap: (t, id) =>
              ZIO.fromOption(t.calls.find(_.id == id)).orElseFail(IllegalArgumentException(s"no $id in turn ${t.id}")).map: c =>
                Json.Obj("tool" -> Json.Str(c.tool), "loop" -> Json.Str(c.loop.getOrElse("")), "arguments" -> Json.Str(c.arguments.take(20000)),
                  "ms" -> c.ms.fold(Json.Null: Json)(Json.Num(_)),
                  "result" -> Json.Str(c.result.fold("(no result: still running)")(_.fold("FAILED: " + _, identity)).take(20000)))
          case "transcript_search" =>
            for
              f     <- file
              p     <- need("pattern")
              regex <- ZIO.attempt(java.util.regex.Pattern.compile(p)).mapError(e => IllegalArgumentException(s"bad pattern: ${e.getMessage}"))
              hits  <- TrajectoryView.search(f, regex, str("turn").map(_.takeWhile(_ != '/')))
            yield Json.Obj("matches" -> Json.Arr(hits.map(Json.Str(_))*), "count" -> Json.Num(hits.size))
          case "watch_trajectories" if watch.isDefined =>
            (file <*> need("instructions")).flatMap((f, i) => watch.get(f, i)).map(text => Json.Obj("text" -> Json.Str(text)))
          case other => ZIO.fail(IllegalArgumentException(s"unknown tool: $other"))
