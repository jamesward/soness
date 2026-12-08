package com.jamesward.soness

import com.jamesward.zio_decisions.orchestration.ParallelLoop
import zio.*
import zio.json.ast.Json

import java.time.Instant

/**
 * What soness does, as it happens, for a build that records it. Production soness records nothing; the development
 * build and the tests record each task as an ATIF trajectory (test code: zio-evals is a test dependency). Each event is
 * told with where it happened: its session (the `session` log annotation) and loop (`ParallelLoop.currentLoop`,
 * `<session8>/task-N`, with a part's name after it).
 */
object Activity:

  /** An exchange with a model: Jev (or another decision model), Bedrock, an ACP writer (Kiro) or its web search. */
  enum Model derives CanEqual:
    case Decision, Bedrock, Writer, Search

  enum Event derives CanEqual:
    /**
     * A task started on `request` with `model` (none for a background task, whose `label` says whose it is), in its
     * session's `project` directory.
     */
    case TaskStarted(task: Int, model: String, request: String, label: Option[String] = None, project: Option[String] = None)
    /** A tool call of the task's, with its arguments. */
    case ToolCallStarted(id: String, tool: String, arguments: Json.Obj)
    /** A tool call's result (what soness returned to the loop), or its failure. */
    case ToolCallEnded(id: String, tool: String, ms: Long, result: Either[String, Json])
    /**
     * An exchange with a model, request and response whole (a writer's prompt and answer as strings); its tokens when
     * it reports them.
     */
    case Exchange(kind: Model, model: String, ms: Long, request: Json, response: Either[String, Json],
        inputTokens: Option[Long] = None, outputTokens: Option[Long] = None)
    /** An ACP message soness sent to (or received from) `peer` (`client`), as it went over the wire. */
    case Acp(peer: String, sent: Boolean, message: String)
    /** Something soness said in its log at info level or above (a course correction, a warning). */
    case Note(level: String, text: String)
    /** The task ended: its answer, its metrics ([[TurnMetrics]]), or why it failed. */
    case TaskEnded(task: Int, answer: Option[String], metrics: Option[Json.Obj], failure: Option[String])

  /** Where and when an event happened. */
  final case class Context(at: Instant, session: Option[String], loop: Option[String])

  /** What a build records events with. */
  trait Recorder:
    def record(context: Context, event: Event): UIO[Unit]

  /** The recorder of this fiber (and those it forks): none, unless a build installs one ([[layer]]). */
  val recorder: FiberRef[Option[Recorder]] = Unsafe.unsafely(FiberRef.unsafe.make(Option.empty[Recorder]))

  /** `recorder` for the program (in a `bootstrap`, for the whole process). */
  def layer(recorder: Recorder): ZLayer[Any, Nothing, Unit] = ZLayer.scoped(this.recorder.locallyScoped(Some(recorder)))

  /** Records `event`, when there's a recorder; otherwise does nothing, `event` not even built. */
  def apply(event: => Event): UIO[Unit] =
    recorder.get.flatMap: installed =>
      ZIO.foreachDiscard(installed): r =>
        for
          at      <- Clock.instant
          session <- ZIO.logAnnotations.map(_.get("session"))
          loop    <- ParallelLoop.currentLoop.get
          _       <- r.record(Context(at, session, loop), event)
        yield ()

  /** What a failed exchange's cause says: its failure, else the whole cause. */
  def failure(cause: Cause[Any]): String = cause.failureOption.map(_.toString).getOrElse(cause.prettyPrint)

  /** `transport` with each message in and out recorded as an [[Event.Acp]] with `peer`. */
  def observed(peer: String, transport: com.jamesward.zioacp.Transport): com.jamesward.zioacp.Transport =
    transport.copy(
      incoming = transport.incoming.tap(line => apply(Event.Acp(peer, sent = false, line))),
      send = line => apply(Event.Acp(peer, sent = true, line)) *> transport.send(line),
    )
