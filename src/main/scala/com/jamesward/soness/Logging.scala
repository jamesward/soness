package com.jamesward.soness

import com.jamesward.zio_bedrock.BedrockMiddleware
import com.jamesward.zio_decisions.Decisions
import zio.*
import zio.json.*
import zio.logging.{ConsoleLoggerConfig, LogFilter, LogFormat, makeConsoleErrLogger}

/**
 * Logging. ACP has no logging channel and stdout carries the protocol, so the log goes to stderr, which ACP clients
 * capture (IntelliJ IDEA writes it to `idea.log`), at info level. The development build (test code, `dev.Debugging`)
 * adds `--debug`: debug level, to a file of its own, and the process's activity recorded ([[Activity]]).
 */
object Logging:

  val format: LogFormat = LogFormat.default + (LogFormat.space + LogFormat.allAnnotations)

  /** soness's loggers: stderr at info level, replacing ZIO's default (stdout) logger. */
  val layer: ZLayer[Any, Nothing, Unit] =
    Runtime.removeDefaultLoggers ++ ZLayer.scoped:
      makeConsoleErrLogger(ConsoleLoggerConfig(format, LogFilter.LogLevelByNameConfig(LogLevel.Info)))
        .flatMap(logger => ZIO.withLoggerScoped(withoutNoise(logger)))

  /**
   * Leaves out zio-http's debug line for a pooled connection it closes after its idle timeout (50 s without use): routine
   * connection reuse, logged under the trace of whoever opened the connection, so its logger name can't filter it.
   */
  def withoutNoise(logger: ZLogger[String, Any]): ZLogger[String, Any] =
    new ZLogger[String, Any]:
      def apply(
        trace: Trace,
        fiberId: FiberId,
        logLevel: LogLevel,
        message: () => String,
        cause: Cause[Any],
        context: FiberRefs,
        spans: List[LogSpan],
        annotations: Map[String, String],
      ): Any =
        val text = message()
        if !text.startsWith("ReadTimeoutException on channel") then
          logger(trace, fiberId, logLevel, () => text, cause, context, spans, annotations)

  /** Each Bedrock exchange of `model`, request and response in full, at debug level. */
  def bedrock(model: String): BedrockMiddleware =
    BedrockMiddleware.observe: (request, exit, latencyMs) =>
      exit match
        case Exit.Success(response) =>
          ZIO.logDebug(s"Bedrock $model exchange in ${latencyMs}ms: request=${request.body.toJson} response=${response.body.toJson}") *>
            Activity(Activity.Event.Exchange(Activity.Model.Bedrock, model, latencyMs, request.body, Right(response.body)))
        case Exit.Failure(cause) =>
          ZIO.logDebugCause(s"Bedrock $model exchange failed in ${latencyMs}ms: request=${request.body.toJson}", cause) *>
            Activity(Activity.Event.Exchange(Activity.Model.Bedrock, model, latencyMs, request.body, Left(Activity.failure(cause))))

  /** Each Jev exchange, request and response in full, at debug level. */
  val jev: Decisions.ExchangeObserver =
    Decisions.ExchangeObserver.fromFunction: observation =>
      observation.outcome match
        case Decisions.ExchangeOutcome.Success(response) =>
          ZIO.logDebug(s"Jev exchange in ${observation.latencyMs}ms: request=${observation.request.toJson} response=${response.toJson}") *>
            Activity(Activity.Event.Exchange(Activity.Model.Decision, "jev", observation.latencyMs, observation.request, Right(response)))
        case Decisions.ExchangeOutcome.Failure(cause) =>
          ZIO.logDebugCause(s"Jev exchange failed in ${observation.latencyMs}ms: request=${observation.request.toJson}", cause) *>
            Activity(Activity.Event.Exchange(Activity.Model.Decision, "jev", observation.latencyMs, observation.request,
              Left(Activity.failure(cause))))
