package com.jamesward.soness.trajectory

import com.jamesward.soness.Activity
import com.jamesward.soness.trajectory.Recording.*
import com.jamesward.zio_evals.atif.*
import com.jamesward.zio_evals.atif.AtifJson.given
import zio.NonEmptyChunk
import zio.json.*
import zio.json.ast.Json
import zio.schema.{Schema, derived}
import zio.schema.annotation.fieldName

import java.time.{Duration, Instant}

/**
 * A [[Recording]] as ATIF trajectories: a task's is its request (the user step), then a step for each of its loop's
 * decisions (the exchanges with its models, the calls they chose and their results), and its answer; its parts are
 * embedded subagents. What ATIF has no field for is in `extra`: each exchange whole (request and response, for the
 * replays), the calls' and results' times, the turn's metrics, and the process's ACP messages.
 */
object Rendering:

  /** One exchange with a model, in an agent step's `extra.exchanges`. */
  final case class ExchangeExtra(
    kind: String,
    model: String,
    timestamp: String,
    @fieldName("duration_ms") durationMs: Long,
    request: Json,
    response: Option[Json] = None,
    error: Option[String] = None,
    @fieldName("input_tokens") inputTokens: Option[Long] = None,
    @fieldName("output_tokens") outputTokens: Option[Long] = None,
  ) derives Schema

  final case class StepExtra(
    @fieldName("message_timestamp") messageTimestamp: Option[String] = None,
    exchanges: List[ExchangeExtra] = Nil,
  ) derives Schema

  final case class NoteExtra(level: String) derives Schema

  final case class CallExtra(timestamp: String) derives Schema

  final case class ResultExtra(
    timestamp: String,
    @fieldName("duration_ms") durationMs: Long,
    @fieldName("is_error") isError: Boolean,
    @fieldName("tool_name") toolName: String,
  ) derives Schema

  final case class MetricsExtra(timestamp: String) derives Schema

  final case class AcpExtra(timestamp: String, peer: String, sent: Boolean, message: String) derives Schema

  /** A trajectory's own `extra.soness`. */
  final case class Soness(
    session: Option[String] = None,
    task: Option[Int] = None,
    label: Option[String] = None,
    ending: Option[String] = None,
    failure: Option[String] = None,
    metrics: Option[Json.Obj] = None,
    project: Option[String] = None,
    acp: List[AcpExtra] = Nil,
  ) derives Schema

  final case class RootExtra(soness: Soness) derives Schema

  val AgentName = "soness"

  private val version: String = Option(getClass.getPackage.getImplementationVersion).getOrElse("dev")

  private def obj[A: Schema](a: A): Option[Json.Obj] = AtifJson.toObj(a).toOption

  /** `key`'s trajectory, when it has anything. */
  def trajectory(state: State, key: Key): Option[Trajectory] = key match
    case k: Key.Task => state.tasks.get(k).map(task)
    case Key.Process | _: Key.Session => state.outside.get(key).map(outside(key, _))

  private def task(t: Task): Trajectory =
    val id = s"${t.session.take(8)}/task-${t.task}"
    val user = Step.User(1, Content(t.request), Some(Timestamp(t.startedAt)))
    val failed = t.end.flatMap(_.failure).map(f => Draft.Note(t.end.fold(t.startedAt)(_.at), "ERROR", s"the task failed: $f"))
    val drafts = t.loop(None).drafts ++ failed
    val ending = t.end.flatMap(_.metrics).flatMap(_.get("ending")).flatMap(_.asString)
    val root = trajectoryOf(id, t.model, user +: steps(drafts, 2), Soness(Some(t.session), Some(t.task), t.label,
      ending.orElse(t.end.map(_ => if failed.nonEmpty then "failed" else "ended")), t.end.flatMap(_.failure), t.end.flatMap(_.metrics), t.project))
    val parts = t.loops.collect { case (Some(name), loop) if loop.drafts.nonEmpty =>
      trajectoryOf(s"$id/$name", t.model, steps(loop.drafts, 1), Soness(Some(t.session), Some(t.task)))
    }
    root.copy(sessionId = Some(SessionId(t.session)), finalMetrics = t.end.flatMap(_.metrics).map(finalMetrics(_, root.steps.size)),
      subagentTrajectories = parts.toList)

  private def outside(key: Key, o: Outside): Trajectory =
    val (id, session) = key match
      case Key.Session(s)          => (s"${s.take(8)}/session", Some(s))
      case Key.Process | _: Key.Task => ("process", None)
    val start = Step.System(1, Content(session.fold("soness started")(s => s"session $s")), Some(Timestamp(o.startedAt)))
    val acp = o.acp.map(m => AcpExtra(m.at.toString, m.peer, m.sent, m.message)).toList
    trajectoryOf(id, None, start +: steps(o.loop.drafts, 2), Soness(session, acp = acp))
      .copy(sessionId = session.map(SessionId(_)))

  private def trajectoryOf(id: String, model: Option[String], steps: Vector[Step], soness: Soness): Trajectory =
    Trajectory(
      agent = Agent(AgentName, version, model),
      steps = NonEmptyChunk.fromIterableOption(steps).getOrElse(NonEmptyChunk(Step.System(1, Content(id)))),
      trajectoryId = Some(TrajectoryId(id)),
      extra = obj(RootExtra(soness)),
    )

  private def finalMetrics(metrics: Json.Obj, steps: Int): FinalMetrics =
    def num(key: String) = metrics.get(key).flatMap(_.asNumber).map(_.value.longValue)
    def sum(a: String, b: String) = (num(a) ++ num(b)).reduceOption(_ + _)
    FinalMetrics(sum("llmInputTokens", "jevInputTokens"), sum("llmOutputTokens", "jevOutputTokens"),
      totalSteps = Some(steps), extra = Some(metrics))

  private def steps(drafts: Vector[Draft], first: Int): Vector[Step] =
    drafts.zipWithIndex.map((d, i) => step(d, first + i))

  private def step(draft: Draft, id: Int): Step = draft match
    case Draft.Note(at, level, text) => Step.System(id, Content(text), Some(Timestamp(at)), extra = obj(NoteExtra(level)))
    case Draft.Agent(at, exchanges, calls, message) =>
      val writers = exchanges.filter(e => e.kind != Activity.Model.Decision)
      val in = exchanges.flatMap(tokens(_)._1)
      val out = exchanges.flatMap(tokens(_)._2)
      val results = calls.flatMap(c => c.ended.map(e => ObservationResult(
        Some(ToolCallId(c.id)),
        Some(Content(e.result.fold(identity, _.toJson))),
        extra = obj(ResultExtra(e.at.toString, e.ms, e.result.isLeft, c.tool)),
      )))
      Step.Agent(
        stepId = id,
        message = Content(message.fold("")(_._2)),
        timestamp = Some(Timestamp(at)),
        modelName = writers.lastOption.map(_.model),
        toolCalls = calls.map(c => ToolCall(ToolCallId(c.id), c.tool, c.arguments, obj(CallExtra(c.at.toString)))).toList,
        observation = NonEmptyChunk.fromIterableOption(results).map(Observation(_)),
        metrics = Option.when(in.nonEmpty || out.nonEmpty)(Metrics(Option.when(in.nonEmpty)(in.sum), Option.when(out.nonEmpty)(out.sum),
          extra = exchanges.lastOption.flatMap(e => obj(MetricsExtra(e.at.toString))))),
        llmCallCount = Option.when(exchanges.nonEmpty)(exchanges.size),
        extra = obj(StepExtra(message.map(_._1.toString), exchanges.map(exchangeExtra).toList)),
      )

  private def exchangeExtra(e: Exchange): ExchangeExtra =
    val (in, out) = tokens(e)
    ExchangeExtra(kindName(e.kind), e.model, e.at.minus(Duration.ofMillis(e.ms)).toString, e.ms, e.request,
      e.response.toOption, e.response.left.toOption, in, out)

  def kindName(kind: Activity.Model): String = kind match
    case Activity.Model.Decision => "decision"
    case Activity.Model.Bedrock  => "bedrock"
    case Activity.Model.Writer   => "writer"
    case Activity.Model.Search   => "search"

  /** An exchange's tokens: as told, else its response's `usage` (Bedrock's Converse and Mantle's, Jev's). */
  private def tokens(e: Exchange): (Option[Long], Option[Long]) =
    val usage = e.response.toOption.flatMap(_.asObject).flatMap(_.get("usage")).flatMap(_.asObject)
    def num(keys: String*) = usage.flatMap(u => keys.flatMap(k => u.get(k).flatMap(_.asNumber).map(_.value.longValue)).headOption)
    (e.inputTokens.orElse(num("inputTokens", "prompt_tokens", "input_tokens")),
      e.outputTokens.orElse(num("outputTokens", "completion_tokens", "output_tokens")))
