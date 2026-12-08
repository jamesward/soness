package com.jamesward.soness

import com.jamesward.zio_decisions.orchestration.AgentLoop.Document
import com.jamesward.zioacp.{AcpAgent, AcpClient, Transport}
import com.jamesward.zioacp.schema.*
import zio.*
import zio.http.Client
import zio.json.ast.Json
import zio.test.*

import com.jamesward.soness.Activity.Event.*
import com.jamesward.soness.trajectory.Trajectories

import java.nio.file.{Files, Path}
import java.time.Instant

/**
 * A session watching another's transcript: a prompt starts a managed watch of a process's trajectories
 * (`watch_trajectories`); each turn
 * that ends there is judged, and worked on as a task of the session when it shows something to act on.
 */
object WatchAgentSpec extends ZIOSpecDefault:

  /** Starts a watch for "watch …" prompts; records every other prompt with its context; judges by `act`. */
  private final class Watcher(log: String, seen: Ref[Vector[(String, Option[String])]], act: Double) extends Harness:
    def run(prompt: String, toolset: Toolset, documents: Seq[Document], context: Option[String],
        steering: UIO[List[String]]): Task[HarnessResult] =
      if prompt.startsWith("watch") then
        toolset.call("watch_trajectories", Json.Obj("path" -> Json.Str(log), "instructions" -> Json.Str("improve soness from what you see")))
          .map(r => HarnessResult(r.toString, ModelUsage()))
      else
        // a watch's task: an edit of the watched turn's file is refused, one of this project's harness code isn't
        for
          refused <- toolset.call("write_file", Json.Obj("path" -> Json.Str("copy/A.java"), "content" -> Json.Str("x"))).either
          allowed <- toolset.call("write_file", Json.Obj("path" -> Json.Str("Harness.scala"), "content" -> Json.Str("y"))).either
          _       <- seen.update(_ :+ (prompt -> context.map(_ + s"\nREFUSED=${refused.isLeft} ALLOWED=${allowed.isRight}")))
        yield HarnessResult("improved", ModelUsage())
    override def judge(situation: String, question: String, yes: String, no: String): Task[Double] = ZIO.succeed(act)

  private final class Updates(updates: Ref[Vector[SessionUpdate]]) extends com.jamesward.zioacp.Client:
    def sessionUpdate(n: SessionNotification): UIO[Unit] = updates.update(_ :+ n.update)
    def requestPermission(r: RequestPermissionRequest) = ZIO.succeed(RequestPermissionResponse(RequestPermissionOutcome.Cancelled))

  private val Other = "33333333-aaaa-4bbb-8ccc-000000000003"
  private def in(n: Int, loop: Boolean = true) =
    Activity.Context(Instant.parse("2026-10-18T07:00:00Z").plusSeconds(n), Some(Other), Option.when(loop)("33333333/task-1"))
  private val turn: List[(Activity.Context, Activity.Event)] = List(
    in(1, loop = false) -> TaskStarted(1, "m", "Fix the SAVE10 bug"),
    in(2) -> ToolCallStarted("call-1", "apply_patch", Json.Obj("input" -> Json.Str("*** Begin Patch"))),
    in(3) -> ToolCallEnded("call-1", "apply_patch", 4, Right(Json.Obj("text" -> Json.Str("0 out of 1 operations applied.")))),
    in(3) -> ToolCallStarted("call-2", "read_file", Json.Obj("file_path" -> Json.Str("src/A.java"))),
    in(3) -> ToolCallEnded("call-2", "read_file", 2, Right(Json.Obj("text" -> Json.Str("class A")))),
    in(5) -> TaskEnded(1, Some("Done."), Some(Json.Obj("model" -> Json.Str("m"), "ending" -> Json.Str("answered"))), None),
  )

  /** The watched process's trajectories get `turn`, as its recorder writes them. */
  private def written(dir: Path) = TranscriptSpec.record(dir, turn)(Trajectories.Recorder.make(dir))

  private def setup(act: Double) =
    for
      http    <- ZIO.environment[Client]
      dir     <- ZIO.attemptBlocking(Files.createTempDirectory("watching"))
      log      = dir.resolve("trajectories")
      _       <- ZIO.attemptBlocking(Files.createDirectories(log))
      seen    <- Ref.make(Vector.empty[(String, Option[String])])
      updates <- Ref.make(Vector.empty[SessionUpdate])
      parent  <- ZIO.scope
      pipe    <- Transport.pipe
      catalog  = HarnessCatalog.make(List("m" -> Watcher(log.toString, seen, act)), "m").toOption.get
      _       <- AcpAgent.serve(pipe._1)(client => SonessAgent.make(client, http, catalog, parent, List(dev.Transcripts(_ => true)))).forkScoped
      agent   <- AcpClient.connect(pipe._2, Updates(updates))
      _       <- agent.initialize(InitializeRequest(ProtocolVersion.V1, ClientCapabilities()))
      session <- agent.newSession(NewSessionRequest(dir.toString, Nil)).map(_.sessionId)
    yield (agent, session, log, seen, updates)

  private def prompt(agent: com.jamesward.zioacp.AgentConnection, id: SessionId, text: String) =
    agent.prompt(PromptRequest(id, List(ContentBlock.text(text))))

  private def text(us: Vector[SessionUpdate]) = us.collect { case SessionUpdate.AgentMessageChunk(ContentBlock.Text(t, _, _), _, _) => t }.mkString

  def spec = suite("watching a transcript")(
    test("a prompt starts a managed watch; a turn ending there is worked on with what it shows; /stop ends the watch") {
      for
        (agent, id, log, seen, updates) <- setup(act = 0.9)
        _       <- prompt(agent, id, "watch the log and improve soness from what you see")
        status  <- updates.get.map(text)
        _       <- written(log)
        worked  <- seen.get.repeatUntil(_.nonEmpty).timeout(40.seconds)
        _       <- prompt(agent, id, "/status")
        running <- updates.get.map(text)
        pid      = """process \[(\d+)\]""".r.findFirstMatchIn(status).map(_.group(1))
        _       <- prompt(agent, id, s"/stop ${pid.getOrElse("0")}")
        after   <- updates.get.map(text)
      yield
        val (task, context) = worked.flatMap(_.headOption).get
        assertTrue(
          status.contains("is watched from now on"), pid.nonEmpty,
          task.startsWith("improve soness from what you see"), task.contains("turn 33333333/task-1"),
          context.exists(_.contains("1 apply_patch calls applied nothing")), context.exists(_.contains("Fix the SAVE10 bug")),
          running.contains("watch trajectories"), context.exists(_.contains("REFUSED=true ALLOWED=true")),
          after.contains(s"Stopping [${pid.get}]"),
        )
    },
    test("a second watch of the same trajectories isn't started; a watch's own tasks aren't offered watch_trajectories") {
      for
        (agent, id, log, seen, updates) <- setup(act = 0.9)
        _      <- prompt(agent, id, "watch the log")
        _      <- prompt(agent, id, "watch it again")
        said   <- updates.get.map(text)
        _      <- written(log)
        _      <- seen.get.repeatUntil(_.nonEmpty).timeout(40.seconds)
        _      <- prompt(agent, id, "/status")
        status <- updates.get.map(text)
      yield assertTrue(said.contains("is already watched"), "watch trajectories".r.findAllIn(status.split("Started").last).size == 1)
    },
    test("a turn Jev judges fine is noted, not worked on") {
      for
        (agent, id, log, seen, updates) <- setup(act = 0.1)
        _     <- prompt(agent, id, "watch the log")
        _     <- written(log)
        noted <- updates.get.map(text).repeatUntil(_.contains("nothing to act on")).timeout(15.seconds)
        tasks <- seen.get
      yield assertTrue(noted.nonEmpty, tasks.isEmpty)
    },
  ).provideSome[Scope](Client.default) @@ TestAspect.withLiveClock @@ TestAspect.timeout(120.seconds)
