package com.jamesward.soness.trajectory

import com.jamesward.soness.*
import com.jamesward.soness.FakeBedrock.Reply
import com.jamesward.zio_bedrock.Bedrock.{ApiKey, Region}
import com.jamesward.zio_decisions.DecisionModel
import com.jamesward.zio_decisions.typesafe.FakeJev
import com.jamesward.zio_evals.{AgentPolicy, McpServerConfig}
import com.jamesward.zio_evals.atif.*
import com.jamesward.zio_evals.inspector.TrajectoryIndex
import zio.*
import zio.http.Client
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.nio.file.Files
import java.time.Instant
import scala.jdk.CollectionConverters.*

/** A soness task recorded as an ATIF trajectory, as it runs: what each step decided, called and cost, and its whole exchanges. */
object TrajectoriesSpec extends ZIOSpecDefault:

  private val session = "c708ba46-45cb-4b57-93c5-8200038c899b"
  private def at(s: Int) = Instant.parse("2026-10-19T15:22:00Z").plusSeconds(s)
  private def in(loop: Option[String], s: Int) = Activity.Context(at(s), Some(session), loop)
  /** Where the client's messages are read: no session's, but the one they name. */
  private def wire(s: Int) = Activity.Context(at(s), None, None)

  private def fold(events: List[(Activity.Context, Activity.Event)]): Recording.State =
    events.foldLeft(Recording.State())((state, e) => Recording.step(state, e._1, e._2)._1)

  def spec = suite("trajectories")(
    test("a session's tasks are embedded in it; a task's decisions are its steps, its parts' its subagents; the session's ACP messages") {
      import Activity.Event.*
      val main = Some("c708ba46/task-1/main")
      val part = Some("c708ba46/task-1/main/scenario 1")
      val recording = fold(List(
        // no session's: dropped (the debug log has them)
        wire(0) -> Acp("client", sent = false, """{"jsonrpc":"2.0","id":1,"method":"initialize"}"""),
        wire(0) -> Acp("client", sent = true, """{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":1}}"""),
        // the session's: its request held until its response names it
        wire(0) -> Acp("client", sent = false, """{"jsonrpc":"2.0","id":2,"method":"session/new","params":{"cwd":"/w"}}"""),
        wire(0) -> Acp("client", sent = true, s"""{"jsonrpc":"2.0","id":2,"result":{"sessionId":"$session"}}"""),
        wire(1) -> Acp("client", sent = false, """{"jsonrpc":"2.0","id":3,"method":"session/list","params":{"cwd":"/w"}}"""),
        wire(1) -> Acp("client", sent = true, s"""{"jsonrpc":"2.0","id":3,"result":{"sessions":[]}}"""),
        wire(1) -> Acp("client", sent = false, s"""{"jsonrpc":"2.0","id":4,"method":"session/prompt","params":{"sessionId":"$session"}}"""),
        in(None, 1) -> TaskStarted(1, "model-a", "fix it"),
        in(main, 2) -> Exchange(Activity.Model.Decision, "jev", 500, Json.Obj("q" -> Json.Num(1)),
          Right(Json.Obj("usage" -> Json.Obj("input_tokens" -> Json.Num(7000), "output_tokens" -> Json.Num(30))))),
        in(main, 3) -> Exchange(Activity.Model.Bedrock, "model-a", 900, Json.Obj("messages" -> Json.Arr()),
          Right(Json.Obj("usage" -> Json.Obj("prompt_tokens" -> Json.Num(70), "completion_tokens" -> Json.Num(10))))),
        in(main, 3) -> ToolCallStarted("call-1", "read_file", Json.Obj("path" -> Json.Str("a"))),
        in(part, 4) -> ToolCallStarted("call-2", "search_text", Json.Obj()),
        in(main, 4) -> Note("INFO", "course correction: read it again"),
        in(main, 5) -> ToolCallEnded("call-1", "read_file", 2000, Right(Json.Obj("text" -> Json.Str("hello")))),
        in(part, 6) -> ToolCallEnded("call-2", "search_text", 2000, Left("no such file")),
        in(main, 7) -> Exchange(Activity.Model.Bedrock, "model-a", 400, Json.Obj(), Right(Json.Obj())),
        in(main, 8) -> TaskEnded(1, Some("fixed"), Some(Json.Obj("ending" -> Json.Str("answered"),
          "llmInputTokens" -> Json.Num(70), "jevInputTokens" -> Json.Num(7000))), None),
      ))
      val whole = Rendering.session(recording, session)
      val task = whole.flatMap(_.subagentTrajectories.headOption)
      val acp = whole.flatMap(_.extra).map(_.toJson).getOrElse("")
      val decoded = task.map(Atif.encode(_)).map(Atif.decode)
      val steps = task.toList.flatMap(_.steps.toList)
      val agents = steps.collect { case a: Step.Agent => a }
      val extra = agents.headOption.flatMap(_.extra).flatMap(e => AtifJson.fromObj[Extra.Step](e).toOption)
      val sub = task.toList.flatMap(_.subagentTrajectories)
      val index = TrajectoryIndex.of(whole.map(Atif.encode(_)).getOrElse(""))
      assertTrue(
        decoded.exists(_.isRight),
        steps.headOption.exists { case u: Step.User => u.message == Content("fix it"); case _ => false },
        // Jev's decision and Bedrock's arguments, then the call they chose and its result: one step
        agents.head.toolCalls.map(_.functionName) == List("read_file"),
        agents.head.observation.exists(_.results.head.content.contains(Content("""{"text":"hello"}"""))),
        agents.head.llmCallCount.contains(2),
        agents.head.metrics.flatMap(_.promptTokens).contains(7070L),
        agents.head.modelName.contains("model-a"),
        extra.exists(_.exchanges.map(e => (e.kind, e.durationMs)) == List("decision" -> Some(500L), "bedrock" -> Some(900L))),
        extra.exists(_.exchanges.head.request.toJson == """{"q":1}"""),
        steps.exists { case s: Step.System => s.message == Content("course correction: read it again"); case _ => false },
        // the reply's writing and the answer
        agents.last.message == Content("fixed"),
        task.flatMap(_.finalMetrics).flatMap(_.totalPromptTokens).contains(7070L),
        sub.flatMap(_.trajectoryId.map(_.value)) == List("c708ba46/task-1/scenario 1"),
        sub.flatMap(_.steps.toList).collect { case a: Step.Agent => a.observation.toList.flatMap(_.results.toList) }.flatten
          .flatMap(_.extra).exists(_.toJson.contains("\"is_error\":true")),
        whole.toList.flatMap(_.subagentTrajectories.map(_.trajectoryId.map(_.value))) == List(Some("c708ba46/task-1")),
        acp.contains("session/new"), acp.contains("session/prompt"), acp.contains("""\"result\":{\"sessionId\""""),
        !acp.contains("initialize"), !acp.contains("session/list"), !acp.contains("sessions"),
        Rendering.session(recording, "someone-else").isEmpty,
        index.summary.problems.isEmpty,
        // each exchange is a row of the inspector's, request and response whole
        index.summary.entries.collect { case e if e.kind == TrajectoryIndex.Kind.Exchange => e.title }.toList ==
          List("decision jev", "bedrock model-a", "bedrock model-a"),
        // the session, its task, the task's part
        index.summary.trajectories.size == 3, index.summary.trajectories(1).prompt.contains("fix it"),
        index.summary.trajectories(1).failedCalls == 0, index.summary.trajectories(2).failedCalls == 1,
      )
    },
    test("a turn of soness, with Jev and Bedrock, is written as it runs: its exchanges whole, its call and its answer") {
      for
        dir     <- ZIO.attemptBlocking(Files.createTempDirectory("trajectories"))
        url     <- OrdersMcpServer.serve
        http    <- ZIO.environment[Client]
        fake    <- FakeJev.make(JevScript.callThenAnswer("list_orders"))
        jev     <- (ZLayer.succeedEnvironment(fake._1) >>> DecisionModel.observed(Logging.jev)).build
        llmUrl  <- FakeBedrock.serveUrl(body =>
                     ZIO.succeed(if FakeBedrock.isArguments(body) then Reply.Text("""{"customerId":"C0046"}""") else Reply.Text("C0046 has orders")))
        llm     <- Soness.connect(Soness.BedrockAccess(true, ApiKey("dev"), Region.UsEast1, Some(llmUrl)), "fake").mapError(RuntimeException(_))
        catalog <- ZIO.fromEither(HarnessCatalog.make(List("fake" -> DecisionHarness(jev, BedrockLlmTransport(llm))), "fake"))
                     .mapError(RuntimeException(_))
        loop     = SonessAgentLoop(client => ZIO.scope.flatMap(parent => SonessAgent.make(client, http, catalog, parent)))
        result  <- loop.run("List customer C0046's orders.", "fake", List(McpServerConfig("orders", url)), AgentPolicy.default)
                     .provideSomeLayer[Client & Scope](Trajectories.layer(dir))
        files   <- ZIO.attemptBlocking(Files.list(dir).toList.asScala.toList.map(_.getFileName.toString))
        text    <- ZIO.attemptBlocking(Files.readString(dir.resolve(files.head)))
      yield
        val trajectory = Atif.decode(text).map(_.subagentTrajectories.head)
        val agents = trajectory.toOption.toList.flatMap(_.steps.toList).collect { case a: Step.Agent => a }
        val exchanges = agents.flatMap(_.extra).flatMap(e => AtifJson.fromObj[Extra.Step](e).toOption).flatMap(_.exchanges)
        assertTrue(
          result.answer == "C0046 has orders",
          trajectory.isRight,
          agents.flatMap(_.toolCalls.map(_.functionName)) == List("list_orders"),
          agents.flatMap(_.observation.toList.flatMap(_.results.toList)).exists(_.content.exists(_.toString.contains("O10460"))),
          agents.last.message == Content("C0046 has orders"),
          exchanges.map(_.kind).toSet == Set("decision", "bedrock"),
          // the request whole, for the replays: Bedrock's had the call's schema
          exchanges.filter(_.kind == "bedrock").exists(_.request.toJson.contains("customerId")),
          exchanges.filter(_.kind == "decision").forall(_.inputTokens.contains(10L)),
          trajectory.toOption.flatMap(_.finalMetrics).flatMap(_.extra).exists(_.toJson.contains("\"ending\":\"answered\"")),
          // one file, the session's: when it started, and its id
          files.size == 1, files.forall(f => f.matches("""\d{4}-\d\d-\d\dT\d\d-\d\d-\d\d-[0-9a-f]{8}\.json""")),
        )
    } @@ TestAspect.withLiveClock,
    test("what isn't a task's end is written too, within FlushEvery; what's no session's isn't written") {
      for
        dir   <- ZIO.attemptBlocking(Files.createTempDirectory("trajectories"))
        files <- ZIO.scoped(
                   (Activity(Activity.Event.Acp("client", sent = false, """{"jsonrpc":"2.0","method":"initialized"}""")) *>
                     ZIO.logInfo("soness started") *>
                     ZIO.logAnnotate("session", session)(ZIO.logInfo("the session's tools")) *> ZIO.sleep(Trajectories.FlushEvery * 3) *>
                     ZIO.attemptBlocking(Files.list(dir).toList.asScala.toList.map(f => f.getFileName.toString -> Files.readString(f))))
                     .provideSomeLayer[Scope](Trajectories.layer(dir)))
      yield assertTrue(files.size == 1, files.head._1.endsWith(s"-${session.take(8)}.json"),
        files.head._2.contains("the session's tools"), !files.head._2.contains("soness started"), !files.head._2.contains("initialized"))
    } @@ TestAspect.withLiveClock,
  ).provideSome[Scope](Client.default) @@ TestAspect.timeout(120.seconds)
