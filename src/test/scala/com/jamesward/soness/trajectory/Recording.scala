package com.jamesward.soness.trajectory

import com.jamesward.soness.Activity
import com.jamesward.soness.Activity.Event
import zio.json.*
import zio.json.ast.Json

import java.time.Instant

/**
 * What a soness process's sessions did, as it's told it ([[Activity]]): each session's events outside its tasks (its
 * ACP messages among them), and each task's loops and what happened in them. What belongs to no session (startup, the
 * client's `initialize` and `session/list`) isn't recorded: the debug log has it. Pure: [[step]] folds one event at a
 * time, so a spec feeds it events and the recorder a running process's.
 */
object Recording:

  /** Where in a session an event belongs: the session's own steps, or one of its tasks. */
  enum Key derives CanEqual:
    case Session(id: String)
    case Task(session: String, task: Int)

    def sessionId: String = this match
      case Key.Session(id) => id
      case Key.Task(s, _)  => s

  final case class Exchange(at: Instant, kind: Activity.Model, model: String, ms: Long, request: Json,
      response: Either[String, Json], inputTokens: Option[Long], outputTokens: Option[Long])

  final case class Call(id: String, tool: String, arguments: Json.Obj, at: Instant, ended: Option[Ended] = None)

  final case class Ended(at: Instant, ms: Long, result: Either[String, Json])

  /** What becomes one ATIF step: an agent's (its model exchanges, then the calls they chose, then a message), or a note. */
  enum Draft derives CanEqual:
    case Agent(at: Instant, exchanges: Vector[Exchange] = Vector.empty, calls: Vector[Call] = Vector.empty,
        message: Option[(Instant, String)] = None)
    case Note(at: Instant, level: String, text: String)

  /** A loop's drafts, in order. */
  final case class Loop(drafts: Vector[Draft] = Vector.empty):
    /** The agent draft events go to: the last one, unless its calls have been made (the next exchange starts another). */
    private def openAt(exchange: Boolean): Option[Int] =
      drafts.zipWithIndex.reverseIterator.collectFirst { case (a: Draft.Agent, i) => (a, i) }
        .collect { case (a, i) if a.message.isEmpty && !(exchange && a.calls.nonEmpty) => i }

    private def updateOpen(at: Instant, exchange: Boolean)(f: Draft.Agent => Draft.Agent): Loop =
      openAt(exchange) match
        case Some(i) => drafts(i) match
          case a: Draft.Agent => Loop(drafts.updated(i, f(a)))
          case _: Draft.Note  => this
        case None => Loop(drafts :+ f(Draft.Agent(at)))

    def exchange(e: Exchange): Loop = updateOpen(e.at.minusMillis(e.ms), exchange = true)(a => a.copy(exchanges = a.exchanges :+ e))
    def call(c: Call): Loop = updateOpen(c.at, exchange = false)(a => a.copy(calls = a.calls :+ c))
    def note(n: Draft.Note): Loop = Loop(drafts :+ n)
    def message(at: Instant, text: String): Loop = updateOpen(at, exchange = false)(a => a.copy(message = Some(at -> text)))

    /** The call `id`'s end, in whichever draft has it. */
    def ended(id: String, end: Ended): Option[Loop] =
      drafts.indexWhere:
        case a: Draft.Agent => a.calls.exists(_.id == id)
        case _: Draft.Note  => false
      match
        case -1 => None
        case i => drafts(i) match
          case a: Draft.Agent =>
            Some(Loop(drafts.updated(i, a.copy(calls = a.calls.map(c => if c.id == id then c.copy(ended = Some(end)) else c)))))
          case _: Draft.Note => None

  /** A task: its request, its loops (its own, `None`, and its parts' by name), how it ended. */
  final case class Task(session: String, task: Int, request: String, model: Option[String], label: Option[String],
      project: Option[String], startedAt: Instant, loops: Vector[(Option[String], Loop)] = Vector.empty, end: Option[TaskEnd] = None):
    def loop(name: Option[String]): Loop = loops.find(_._1 == name).fold(Loop())(_._2)
    def withLoop(name: Option[String], f: Loop => Loop): Task =
      val i = loops.indexWhere(_._1 == name)
      copy(loops = if i < 0 then loops :+ (name -> f(Loop())) else loops.updated(i, name -> f(loops(i)._2)))

  final case class TaskEnd(at: Instant, answer: Option[String], metrics: Option[Json.Obj], failure: Option[String])

  final case class Message(at: Instant, peer: String, sent: Boolean, message: String)

  /** A session's events outside its tasks, from when it was first seen. */
  final case class Outside(startedAt: Instant, loop: Loop = Loop(), acp: Vector[Message] = Vector.empty)

  /**
   * An ACP request whose answer is to come: its session's, or (`Left`) held until its answer says the session (the
   * response to `session/new` names it; one that doesn't is no session's, and both are dropped).
   */
  type Pending = Either[Vector[Message], String]

  final case class State(tasks: Map[Key.Task, Task] = Map.empty, sessions: Map[String, Outside] = Map.empty,
      requests: Map[(String, Boolean, String), Pending] = Map.empty)

  private val TaskLoop = """([0-9a-f]{8})/task-(\d+)(?:/(.*))?""".r

  /** Where in its session `context` is, and its loop there (a part's name, or none for the task's own); none outside any session. */
  private def place(state: State, context: Activity.Context): Option[(Key, Option[String])] =
    def known(prefix: String) = context.session.filter(_.startsWith(prefix))
      .orElse(state.tasks.keys.map(_.session).find(_.startsWith(prefix)))
    context.loop.collect { case TaskLoop(prefix, n, part) => (prefix, n.toInt, Option(part).map(_.stripPrefix("main/")).filter(_ != "main")) }
      .flatMap((prefix, n, part) => known(prefix).map(session => (Key.Task(session, n), part)))
      .orElse(context.session.map(s => (Key.Session(s), None)))

  /** `state` with `event` in it, and the session it changed (none for an event of no session's). */
  def step(state: State, context: Activity.Context, event: Event): (State, Option[String]) =
    val at = context.at
    event match
      case Event.TaskStarted(task, model, request, label, project) =>
        context.session.fold((state, None)): session =>
          val key: Key.Task = Key.Task(session, task)
          (seen(state, session, at).copy(tasks = state.tasks.updated(key, Task(session, task, request, Option.when(model.nonEmpty)(model), label, project, at))),
            Some(session))
      case Event.Acp(peer, sent, message) => acp(state, context, Message(at, peer, sent, message))
      case other =>
        place(state, context).fold((state, None)): (key, loop) =>
          val change: Loop => Option[Loop] = other match
            case Event.ToolCallStarted(id, tool, arguments) => l => Some(l.call(Call(id, tool, arguments, at)))
            case Event.ToolCallEnded(id, _, ms, result)     => _.ended(id, Ended(at, ms, result))
            case Event.Exchange(kind, model, ms, request, response, in, out) =>
              l => Some(l.exchange(Exchange(at, kind, model, ms, request, response, in, out)))
            case Event.Note(level, text)                    => l => Some(l.note(Draft.Note(at, level, text)))
            case _: Event.TaskEnded | _: Event.TaskStarted | _: Event.Acp => _ => None
          key match
            case k: Key.Task =>
              state.tasks.get(k).fold((state, None)): task =>
                // a call's end goes to the loop that has its call (a part's call can end after the part moved on)
                val updated = other match
                  case Event.ToolCallEnded(id, _, ms, result) =>
                    task.loops.collectFirst(Function.unlift((name, l) => l.ended(id, Ended(at, ms, result)).map(name -> _)))
                      .fold(task)((name, l) => task.withLoop(name, _ => l))
                  case Event.TaskEnded(_, answer, metrics, failure) =>
                    task.withLoop(None, l => answer.fold(l)(l.message(at, _))).copy(end = Some(TaskEnd(at, answer, metrics, failure)))
                  case _ => task.withLoop(loop, l => change(l).getOrElse(l))
                (state.copy(tasks = state.tasks.updated(k, updated)), Some(k.sessionId))
            case Key.Session(s) =>
              (outside(state, s, at)(o => o.copy(loop = change(o.loop).getOrElse(o.loop))), Some(s))

  /** `state` with `session` known from `at` on (when it isn't already). */
  private def seen(state: State, session: String, at: Instant): State =
    if state.sessions.contains(session) then state else state.copy(sessions = state.sessions.updated(session, Outside(at)))

  private def outside(state: State, session: String, at: Instant)(f: Outside => Outside): State =
    val known = seen(state, session, at)
    known.copy(sessions = known.sessions.updated(session, f(known.sessions(session))))

  /**
   * An ACP message, in the session it's about: the one it's sent or read in (a writer's, in its task), else the
   * client's `sessionId` it names, else its request's (a response names none). A request of no session yet is held
   * until its response says one; what ends up in no session is dropped.
   */
  private def acp(state: State, context: Activity.Context, m: Message): (State, Option[String]) =
    val json = m.message.fromJson[Json.Obj].toOption
    val id = json.flatMap(_.get("id")).filter { case Json.Null => false; case _ => true }.map(_.toJson)
    val isRequest = json.exists(_.get("method").isDefined)
    def named(key: String) = json.flatMap(_.get(key)).flatMap(_.asObject).flatMap(_.get("sessionId")).flatMap(_.asString)
    val own = Option.when(m.peer != "client")(place(state, context)).flatten.map(_._1.sessionId)
      .orElse(context.session).orElse(named("params")).orElse(named("result"))
    // a request is matched with its response by its peer, its direction and its id
    val request = id.map(i => (m.peer, if isRequest then m.sent else !m.sent, i))
    def into(s: State, session: String, ms: Vector[Message]) =
      (outside(s, session, ms.headOption.fold(m.at)(_.at))(o => o.copy(acp = o.acp ++ ms)), Some(session))
    (isRequest, request) match
      case (true, Some(r)) =>
        own.fold((state.copy(requests = state.requests.updated(r, Left(Vector(m)))), None)): session =>
          into(state.copy(requests = state.requests.updated(r, Right(session))), session, Vector(m))
      case (false, Some(r)) =>
        val rest = state.copy(requests = state.requests - r)
        (state.requests.get(r), own) match
          case (Some(Right(session)), _)   => into(rest, session, Vector(m))
          case (Some(Left(held)), Some(s)) => into(rest, s, held :+ m)
          case (None, Some(s))             => into(rest, s, Vector(m))
          case (_, None)                   => (rest, None)
      case _ => own.fold((state, None))(into(state, _, Vector(m)))
