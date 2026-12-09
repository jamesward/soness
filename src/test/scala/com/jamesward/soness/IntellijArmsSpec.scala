package com.jamesward.soness

import com.jamesward.soness.IntellijSession.*
import com.jamesward.soness.dev.Improve
import com.jamesward.zio_evals.{AgentRunResult, EvalCodecs, ToolCallTiming, TranscriptEvent}
import zio.test.*

import java.time.Instant

object IntellijArmsSpec extends ZIOSpecDefault:

  def spec = suite("IntellijArms and the eval records")(
    test("a call's output is its own, when parallel calls finish in another order than they started") {
      val result = AgentRunResult("done", 0, 2, 0, 0, 10,
        events = List(TranscriptEvent.ToolCall("slow", "{}"), TranscriptEvent.ToolCall("fast", "{}"),
          TranscriptEvent.ToolResult("fast", "fast's", isError = false), TranscriptEvent.ToolResult("slow", "slow's", isError = false)),
        toolCallTimings = List(
          ToolCallTiming("slow", "{}", "completed", 0, 9, output = Some("slow's"), toolCallId = Some("a")),
          ToolCallTiming("fast", "{}", "completed", 1, 2, output = Some("fast's"), toolCallId = Some("b")),
        ))
      assertTrue(IntellijArms.calls(result).map(c => c.tool -> c.output) == List("slow" -> "slow's", "fast" -> "fast's"))
    },
    test("a parallel-tasks record is what the eval gate reads") {
      val record = TaskRecord(Instant.parse("2026-12-08T10:00:00Z"), "parallel-tasks", "katas", "jev", Some("q"), "mock", passed = false,
        Map("compiles" -> true), 0, None, Some(RecordMetrics(model = Some("m"), latencyMs = Some(5))),
        Some(ParallelExtra(Map("a" -> true, "b" -> false))), List(CallRecord("read_file", "{}", "completed")))
      val read = EvalCodecs.decode[Improve.PartsRecord](EvalCodecs.encode(record))
      assertTrue(
        EvalCodecs.decode[TaskRecord](EvalCodecs.encode(record)) == Right(record),
        read.map(r => Improve.evalParts(List(r), "q")) == Right((1, 2)),
      )
    },
  )
