package com.jamesward.soness

import zio.json.*
import zio.json.ast.Json

import java.time.Instant

/**
 * What a turn of soness did: its request, tool calls with arguments, results and times, Jev and LLM exchanges, course
 * corrections and warnings, its answer and metrics; recorded as the turn runs (the session's shared state), or read
 * back from its trajectory (the development build's `TrajectoryView`); and a diagnosis of it: what failed, repeated, ran slow or went round
 * in circles.
 */
object Transcript:

  /** A tool call of a turn, as it started and ended. */
  final case class Call(id: String, tool: String, loop: Option[String], arguments: String, startedAt: Instant,
      ms: Option[Long] = None, result: Option[Either[String, String]] = None):
    def failed: Boolean = result.exists(_.isLeft)

  /** A line of a turn's timeline. */
  final case class Event(at: Instant, loop: Option[String], text: String)

  final case class Turn(
    session: String,
    task: Int,
    request: String,
    startedAt: Instant,
    endedAt: Option[Instant] = None,
    calls: Vector[Call] = Vector.empty,
    events: Vector[Event] = Vector.empty,
    jevCalls: Int = 0,
    jevMs: Long = 0,
    llmCalls: Int = 0,
    llmMs: Long = 0,
    warnings: Vector[String] = Vector.empty,
    answer: Option[String] = None,
    metrics: Option[Json.Obj] = None,
    failure: Option[String] = None,
    project: Option[String] = None,
  ):
    /** `session8/task-N`: how loops name it, and how tools refer to it. */
    def id: String = s"${session.take(8)}/task-$task"
    def ending: String =
      failure.map(_ => "failed").orElse(metrics.flatMap(_.get("ending")).flatMap(_.asString)).getOrElse(if endedAt.isEmpty then "running" else "?")
    def wallMs: Option[Long] = endedAt.map(e => java.time.Duration.between(startedAt, e).toMillis)

  def cut(text: String, max: Int): String =
    val one = text.replace("\n", "⏎")
    if one.length > max then one.take(max) + "…" else one

  /** What a turn shows went wrong or cost time, most telling first; what's there to see is in its timeline. */
  def diagnose(turn: Turn): List[String] =
    val calls = turn.calls
    val failedByTool = calls.filter(_.failed).groupBy(_.tool).toList.sortBy(-_._2.size)
    val repeats = calls.groupBy(c => (c.tool, c.arguments)).values.filter(_.size > 1).toList.sortBy(-_.size)
    val nothingApplied = calls.filter(c => c.tool == "apply_patch" && c.result.exists(_.fold(_.startsWith("0 out of"), r => r.contains("\"0 out of") || r.trim == "0")))
    val slow = calls.filter(_.ms.exists(_ > 60000)).sortBy(-_.ms.getOrElse(0L))
    val runs = calls.filter(c => ToolCallView.kind(c.tool) == com.jamesward.zioacp.schema.ToolKind.Execute)
    val toolMs = calls.flatMap(_.ms).sum
    def noted(prefix: String) = turn.events.count(e => e.text.startsWith(prefix) || e.text.startsWith("WARN " + prefix))
    List(
      turn.failure.map(f => s"the turn failed: ${cut(f, 400)}"),
      Option.when(turn.endedAt.isEmpty)("the turn hasn't ended"),
      Option.when(Set("unable", "budget_exhausted")(turn.ending))(s"the turn ended ${turn.ending}"),
      Option.when(nothingApplied.nonEmpty)(s"${nothingApplied.size} apply_patch calls applied nothing (${nothingApplied.map(_.id).mkString(", ")})"),
      Option.when(failedByTool.nonEmpty)("failed calls: " + failedByTool.map((t, cs) => s"$t ×${cs.size} (e.g. ${cut(cs.head.result.flatMap(_.left.toOption).getOrElse(""), 160)})").mkString("; ")),
      Option.when(repeats.nonEmpty)(s"identical calls repeated: " + repeats.take(5).map(cs => s"${cs.head.tool} ×${cs.size} (${cs.map(_.id).mkString(", ")})").mkString("; ")),
      Option.when(slow.nonEmpty)("slow calls: " + slow.take(5).map(c => s"${c.id} ${c.tool} ${c.ms.get / 1000}s").mkString(", ")),
      Option.when(noted("course correction") > 0)(s"${noted("course correction")} course corrections: " +
        turn.events.filter(_.text.startsWith("course correction")).map(_.text.stripPrefix("course correction: ")).take(6).mkString("; ")),
      Option.when(noted("the reply read as planning") > 0)(s"${noted("the reply read as planning")} replies rewritten (read as planning)"),
      Option.when(turn.warnings.nonEmpty)(s"${turn.warnings.size} warnings: " + turn.warnings.distinct.take(4).map(cut(_, 160)).mkString("; ")),
      Some(s"time: ${turn.wallMs.fold("?")(ms => s"${ms / 1000}s")} wall; Jev ${turn.jevCalls} calls ${turn.jevMs / 1000}s, LLM ${turn.llmCalls} calls " +
        s"${turn.llmMs / 1000}s, tools ${calls.size} calls ${toolMs / 1000}s (${runs.size} runs ${runs.flatMap(_.ms).sum / 1000}s)"),
    ).flatten

  /**
   * `turn` with `call` added, its start and end in the timeline as a log's would be: a turn recorded as it runs (the
   * session's shared state), not read back from a log.
   */
  def withCall(turn: Turn, call: Call, endedAt: Instant): Turn =
    val end = call.result.map:
      case Right(result) => s"${call.id} ${call.tool} returned in ${call.ms.getOrElse(0L)}ms: ${cut(result, 300)}"
      case Left(error)   => s"${call.id} ${call.tool} FAILED: ${cut(error, 300)}"
    turn.copy(calls = turn.calls :+ call, events = turn.events ++
      (Event(call.startedAt, call.loop, s"${call.id} ${call.tool} ${cut(call.arguments, 300)}") +: end.map(Event(endedAt, call.loop, _)).toVector))

  /** A turn as text: its request, ending, diagnosis and timeline (times from its start), cut to `max` characters. */
  def render(turn: Turn, max: Int = 30000): String =
    def at(i: Instant) = f"+${java.time.Duration.between(turn.startedAt, i).toMillis / 1000.0}%.1fs"
    val head =
      s"""Turn ${turn.id} (session ${turn.session}), ${turn.ending}
         |Project: ${turn.project.getOrElse("?")}
         |Request: ${cut(turn.request, 1500)}
         |Diagnosis:
         |${diagnose(turn).map("- " + _).mkString("\n")}
         |Answer: ${turn.answer.fold("(none)")(cut(_, 1500))}
         |Timeline:""".stripMargin
    val lines = turn.events.map(e => s"${at(e.at)} ${e.loop.map(l => s"[${l.split('/').drop(2).mkString("/")}] ").getOrElse("")}${e.text}")
    val body = lines.mkString("\n")
    val all = head + "\n" + body
    if all.length <= max then all else all.take(max) + s"\n… (cut: ${lines.size} events in all; transcript_call shows any call whole)"
