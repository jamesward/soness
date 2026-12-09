package com.jamesward.soness.dev.tools

import com.jamesward.soness.{Activity, TranscriptSpec}
import com.jamesward.soness.Activity.Event.*
import com.jamesward.soness.dev.{Improve, TrajectoryView}
import com.jamesward.soness.trajectory.Trajectories
import com.jamesward.soness.WritingContextEvalSpec.Writing
import com.jamesward.zio_decisions.typesafe.JevDecisionEvalSpec.Fixture
import com.jamesward.zio_evals.EvalCodecs
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.test.*

import java.nio.file.{Files, Path}
import java.time.Instant

object ToolsSpec extends ZIOSpecDefault:

  private val S = "33333333-aaaa-4bbb-8ccc-000000000003"
  private def in(s: Int) = Activity.Context(Instant.parse("2026-12-08T06:00:00Z").plusSeconds(s), Some(S), Some("33333333/task-1"))

  private def writer(prompt: String, answer: String) =
    Exchange(Activity.Model.Writer, "kiro", 100, Json.Obj("session" -> Json.Str("s"), "prompt" -> Json.Str(prompt)),
      Right(Json.Obj("answer" -> Json.Str(answer))))

  private val bedrockRequest = """{"system":[{"text":"be brief"}],"messages":[{"role":"user","content":[{"text":"write the patch"}]},
    {"role":"assistant","content":[{"text":"ok"}]}],"inferenceConfig":{"maxTokens":4096,"temperature":0.0},
    "toolConfig":{"tools":[{"toolSpec":{"name":"apply_patch","description":"a patch","inputSchema":{"json":{"type":"object"}}}}]}}"""
  private val prose = """{"output":{"message":{"content":[{"text":"I would patch it."}]}}}"""

  private val failures = (1 to 6).map(n => s"scenario$n() FAILED\n    java.net.ConnectException: refused\n    at A.b").mkString("\n")

  private val events: List[(Activity.Context, Activity.Event)] = List(
    in(1) -> TaskStarted(1, "m", "Implement the scenarios"),
    in(2) -> Exchange(Activity.Model.Decision, "jev", 300, Json.Obj("state" -> Json.Str("s"), "questions" -> Json.Obj(
      "part_2" -> Json.Obj("instructions" -> Json.Obj("part" -> Json.Str("scenario 2"),
        "latestTestRun" -> Json.Str("scenario1() FAILED\nscenario2() PASSED"))),
      "other" -> Json.Obj("instructions" -> Json.Str("not labelled")))), Right(Json.Obj())),
    in(3) -> Exchange(Activity.Model.Bedrock, "gpt", 900, bedrockRequest.fromJson[Json].toOption.get, Right(prose.fromJson[Json].toOption.get)),
    in(4) -> writer("Write the arguments for the call.\nWrite the arguments for the tool 'read_file'.\nAnswer with only the arguments.", """{"path":"A"}"""),
    in(5) -> writer("Write the reply.\nAnswer with only the reply.", "Done."),
    in(6) -> ToolCallStarted("call-1", "execute_terminal_command", Json.Obj("command" -> Json.Str("./test.sh"))),
    in(7) -> ToolCallEnded("call-1", "execute_terminal_command", 1000,
      Right(Json.Obj("command_exit_code" -> Json.Num(1), "command_output" -> Json.Str(failures)))),
    in(8) -> Note("INFO", "course correction: rethink after step 2"),
    in(9) -> TaskEnded(1, Some("Done."), Some(Json.Obj("ending" -> Json.Str("answered"))), None),
  )

  private val recorded = ZIO.attemptBlocking(Files.createTempDirectory("tools")).tap(dir =>
    TranscriptSpec.record(dir, events)(Trajectories.Recorder.make(dir)))

  private def lines(file: Path) = ZIO.attemptBlocking(Files.readAllLines(file).toArray.toList.map(_.toString))

  def spec = suite("tools")(
    test("diagnose: each task's diagnosis, from its trajectory") {
      for
        dir <- recorded
        out <- Tools.command(List("diagnose", dir.toString))
      yield assertTrue(out.startsWith("33333333/task-1 (answered): Implement the scenarios"), out.contains("course correction"))
    },
    test("capture-writings: each writing with its kind and tool") {
      for
        dir <- recorded
        out  = dir.resolve("w/writings.jsonl")
        _   <- Tools.command(List("capture-writings", out.toString, dir.toString))
        ws  <- lines(out).map(_.flatMap(_.fromJson[Writing].toOption))
      yield assertTrue(ws.map(w => (w.id, w.kind, w.tool, w.answer)) == List(("w000", "reply", None, "Done."),
        ("w001", "arguments", Some("read_file"), """{"path":"A"}""")))
    },
    test("capture-decisions: a labelled question with only itself, and a test run's shared cause") {
      for
        dir <- recorded
        out  = dir.resolve("decisions.jsonl")
        _   <- Tools.command(List("capture-decisions", out.toString, dir.toString))
        fs  <- lines(out).map(_.flatMap(_.fromJson[Fixture].toOption))
      yield assertTrue(
        fs.map(f => (f.kind, f.question, f.expected)) == List(("draft-judge", "part_2", true), ("shared-cause", "shared_cause", true)),
        fs.head.body.get("questions").flatMap(_.asObject).map(_.keys.toList).contains(List("part_2")),
        fs(1).body.get("parts").contains(Json.Arr((1 to 6).map(n => Json.Str(s"scenario$n"))*)),
      )
    },
    test("capture-behavior: an argument writing as a fixture, chosen by the tool and whether the model called it") {
      for
        dir       <- recorded
        files     <- TrajectoryView.files(dir)
        exchanges <- TrajectoryView.exchanges(files.head)
        e          = exchanges.find(_.kind == "bedrock").get
        request   <- ZIO.fromEither(Tools.as[CaptureBehavior.Request](e.request, "request"))
        response  <- ZIO.fromEither(Tools.as[CaptureBehavior.Response](e.response.get, "response"))
        fixture    = (o: CaptureBehavior.Options) => CaptureBehavior.fixture("n", "d", List("calls-the-tool"), o, e.model, request, response)
      yield assertTrue(
        fixture(CaptureBehavior.Options(tool = Some("apply_patch"), noCall = true)).map(f =>
          (f.model, f.request.system, f.request.messages, f.request.maxTokens, f.request.tool.name)) ==
          Some(("gpt", "be brief", List("write the patch"), Some(4096), "apply_patch")),
        fixture(CaptureBehavior.Options(tool = Some("read_file"))).isEmpty,
        fixture(CaptureBehavior.Options(observed = Some("I would patch"))).isDefined,
      )
    },
    test("summary: a line per label and task, from records old and new") {
      val rows = List(
        """{"label":"q1","task":"katas","extra":{"parts":{"a":true,"b":false}},"metrics":{"latencyMs":4000,"jevCalls":3,"llmCalls":2}}""",
        """{"label":"q1","task":"katas","extra":{"parts":{"a":true}},"latencyMs":2000,"jevCalls":1,"llmCalls":2,"error":"not within 5m"}""",
        """{"label":null,"task":"katas"}""",
      ).map(EvalCodecs.decode[RunSummary.Row])
      assertTrue(
        rows.forall(_.isRight),
        RunSummary.lines("q", rows.flatMap(_.toOption)).map(_.replaceAll(" +", " ")) == List("q1 katas 2/3 3.0s jev 2.0 llm 2.0 timeouts 1"),
      )
    },
    test("the eval gate's quick eval: its settings as an env file") {
      val settings = Improve.quickEval("self-r1", Path.of("/p"))
      assertTrue(
        Improve.envFile(Map("B" -> "2", "A" -> "1")) == "A=1\nB=2\n",
        settings("SONESS_EVAL_LABEL") == "self-r1", settings("SONESS_EVAL_LOG") == "/p/target/evals/logs/self-r1.log",
        Improve.QuickEvalCommand.contains("IntellijParallelEvalSpec"),
      )
    },
    test("an unknown command is its usage") {
      Tools.command(List("nope")).flip.map(e => assertTrue(e.getMessage == Tools.Usage))
    },
  ) @@ TestAspect.withLiveClock
