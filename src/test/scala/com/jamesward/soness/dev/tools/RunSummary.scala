package com.jamesward.soness.dev.tools

import com.jamesward.soness.IntellijSession.RecordMetrics
import com.jamesward.zio_evals.EvalRecords
import zio.*
import zio.schema.{Schema, derived}

import java.nio.file.Path

/** The parallel-tasks eval's runs (`IntellijParallelEvalSpec`, the eval gate's quick eval) by label and task. */
object RunSummary:

  final case class Parts(parts: Map[String, Boolean] = Map.empty) derives Schema

  /**
   * What the summary reads of a record: the metrics are under `metrics`, or, in records written before December 2026,
   * the record's own fields.
   */
  final case class Row(label: Option[String] = None, task: String, error: Option[String] = None, extra: Option[Parts] = None,
      metrics: Option[RecordMetrics] = None, latencyMs: Option[Long] = None, jevCalls: Option[Int] = None,
      llmCalls: Option[Int] = None) derives Schema:
    def latency: Option[Long] = metrics.flatMap(_.latencyMs).orElse(latencyMs)
    def jev: Option[Int] = metrics.flatMap(_.jevCalls).orElse(jevCalls)
    def llm: Option[Int] = metrics.flatMap(_.llmCalls).orElse(llmCalls)

  def report(prefix: String, dir: Path = EvalRecords.DefaultDir): Task[String] =
    EvalRecords.read[Row]("parallel-tasks", dir).map(lines(prefix, _).mkString("\n"))

  /** A line per label and task: parts passed of all, mean turn time, mean Jev and LLM calls, turns that timed out. */
  def lines(prefix: String, rows: List[Row]): List[String] =
    rows.filter(_.label.exists(_.startsWith(prefix))).groupBy(r => (r.label.getOrElse(""), r.task)).toList.sortBy(_._1).map:
      case ((label, task), rs) =>
        val parts = rs.flatMap(_.extra).map(_.parts)
        def mean(values: List[Long]) = if values.isEmpty then "?" else f"${values.sum.toDouble / values.size}%.1f"
        val timeouts = rs.count(_.error.exists(_.contains("within")))
        f"$label%-46s $task%-10s ${parts.map(_.count(_._2)).sum}%3d/${parts.map(_.size).sum}%-3d " +
          s"${mean(rs.flatMap(_.latency).map(_ / 1000))}s  jev ${mean(rs.flatMap(_.jev).map(_.toLong))}  " +
          s"llm ${mean(rs.flatMap(_.llm).map(_.toLong))}  timeouts $timeouts"
