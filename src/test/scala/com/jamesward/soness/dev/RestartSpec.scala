package com.jamesward.soness.dev

import com.jamesward.soness.*
import com.jamesward.zio_decisions.orchestration.AgentLoop.Document
import com.jamesward.zioacp.{AcpAgent, AcpClient, Transport}
import com.jamesward.zioacp.schema.*
import zio.*
import zio.http.Client
import zio.test.*

import java.nio.file.{Files, Path}

/** The development build's `/restart`, and the sessions told once when the staged build they run from is replaced. */
object RestartSpec extends ZIOSpecDefault:

  private object Hello extends Harness:
    def run(prompt: String, toolset: Toolset, documents: Seq[Document], context: Option[String],
        steering: UIO[List[String]]): Task[HarnessResult] = ZIO.succeed(HarnessResult("Hello.", ModelUsage()))

  private final class Updates(updates: Ref[Vector[SessionUpdate]]) extends com.jamesward.zioacp.Client:
    def sessionUpdate(n: SessionNotification): UIO[Unit] = updates.update(_ :+ n.update)
    def requestPermission(r: RequestPermissionRequest) = ZIO.succeed(RequestPermissionResponse(RequestPermissionOutcome.Cancelled))

  private def text(us: Vector[SessionUpdate]) = us.collect { case SessionUpdate.AgentMessageChunk(ContentBlock.Text(t, _, _), _, _) => t }.mkString

  /** `Test / stage`'s rewrite of the staged directory: deleted, then created again. */
  private def restage(dir: Path): Task[Unit] =
    ZIO.attemptBlocking:
      Files.deleteIfExists(dir.resolve("bin/soness-dev"))
      Files.deleteIfExists(dir.resolve("bin"))
      Files.deleteIfExists(dir)
      Files.createDirectories(dir.resolve("bin"))
      Files.writeString(dir.resolve("bin/soness-dev"), "#!/bin/sh\n")
    .unit

  private def occurrences(in: String, of: String) = in.sliding(of.length).count(_ == of)

  /** An agent with [[Restart]] on a staged directory, its exit recorded; a session in a project; its prompt. */
  private def setup =
    for
      http    <- ZIO.environment[Client]
      root    <- ZIO.attemptBlocking(Files.createTempDirectory("restart"))
      staged   = root.resolve("test-stage")
      _       <- restage(staged)
      exited  <- Promise.make[Nothing, Unit]
      updates <- Ref.make(Vector.empty[SessionUpdate])
      parent  <- ZIO.scope
      pipe    <- Transport.pipe
      catalog  = HarnessCatalog.make(List("m" -> Hello), "m").toOption.get
      _       <- AcpAgent.serve(pipe._1)(client =>
                   SonessAgent.make(client, http, catalog, parent, List(Restart(Some(staged), exited.succeed(()).unit)))).forkScoped
      agent   <- AcpClient.connect(pipe._2, Updates(updates))
      _       <- agent.initialize(InitializeRequest(ProtocolVersion.V1, ClientCapabilities()))
      id      <- agent.newSession(NewSessionRequest(root.toString, Nil)).map(_.sessionId)
      say      = (t: String) => agent.prompt(PromptRequest(id, List(ContentBlock.text(t))))
    yield (staged, say, exited, updates)

  def spec = suite("/restart (the development build)")(
    test("/restart answers, then exits the process") {
      for
        (staged, say, exited, updates) <- setup
        _      <- say("/restart")
        answer <- updates.get.map(text)
        early  <- exited.isDone
        _      <- exited.await.timeout(10.seconds)
        done   <- exited.isDone
      yield assertTrue(answer.contains("Restarting soness-dev"), answer.contains(staged.toString), !early, done)
    },
    test("a rebuild of the staged directory is told once, again at the next turn; a later one isn't told again") {
      for
        (staged, say, _, updates) <- setup
        // the watch starts with the session in the background: restaged until it has seen one
        told   <- (restage(staged) *> updates.get.map(text)).repeatUntilZIO(t => ZIO.sleep(200.millis).as(t.contains(Restart.Rebuilt)))
                    .timeout(20.seconds)
        _      <- restage(staged) *> ZIO.sleep(500.millis)
        _      <- say("hello")
        chat   <- updates.get.map(text)
      yield assertTrue(
        told.nonEmpty,
        // said when it happened, and again in the next turn, where a client shows it; not again for the later rebuild
        occurrences(chat, Restart.Rebuilt) == 2, chat.contains("Hello."),
      )
    },
  ).provideSome[Scope](Client.default) @@ TestAspect.withLiveClock @@ TestAspect.timeout(60.seconds)
