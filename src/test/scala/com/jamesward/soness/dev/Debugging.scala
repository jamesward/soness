package com.jamesward.soness.dev

import com.jamesward.soness.{Logging, Soness}
import com.jamesward.soness.trajectory.Trajectories
import zio.*
import zio.logging.{ConsoleLoggerConfig, FileLoggerConfig, LogFilter, makeConsoleErrLogger, makeFileLogger}

import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.atomic.AtomicReference

/**
 * The development build's command line: `--debug` logs at debug level (every ACP message, prompt, tool call, Bedrock
 * and Jev exchange, in full), to stderr and to a file of its own ([[Debugging.debugFile]]), and records the process's
 * activity as ATIF trajectories ([[Trajectories]]). Production soness takes no arguments and records nothing.
 */
final case class Options(debug: Boolean = false) derives CanEqual

object Options:
  val usage = "usage: soness-dev [--debug]"

  def parse(args: List[String]): Either[String, Options] =
    args.find(_ != "--debug").fold(Right(Options(debug = args.nonEmpty)))(other => Left(s"unknown argument: $other\n$usage"))

object Debugging:

  /**
   * Where a `--debug` process's log goes: `SONESS_LOG_FILE` when it's set (the evals collect every run in one log), else
   * a file named for the process and when it started (`soness-dev-2026-10-19T16-30-36.log`) in [[logsDir]].
   */
  def debugFile(name: String): Path =
    sys.env.get("SONESS_LOG_FILE").filter(_.trim.nonEmpty).map(Paths.get(_).toAbsolutePath).getOrElse:
      val at = java.time.LocalDateTime.now.truncatedTo(java.time.temporal.ChronoUnit.SECONDS).toString.replace(':', '-')
      logsDir.resolve(s"$name-$at.log")

  /**
   * `target/logs` of the soness build this process runs from (the `target` directory above its classes or jars, in a
   * directory with a `build.sbt`); `~/.cache/soness/logs` for one that isn't in a build.
   */
  lazy val logsDir: Path =
    val source = scala.util.Try(Paths.get(classOf[Options].getProtectionDomain.getCodeSource.getLocation.toURI)).toOption
    Iterator.iterate(source.orNull)(p => if p == null then null else p.getParent).takeWhile(_ != null)
      .find(p => p.getFileName != null && p.getFileName.toString == "target" && Files.exists(p.resolveSibling("build.sbt")))
      .map(_.resolve("logs"))
      .getOrElse(Paths.get(sys.props("user.home"), ".cache", "soness", "logs"))

  private val currentFile = AtomicReference(Option.empty[Path])

  /** This process's debug log, once `--debug` has set it up: what self-improvement takes as evidence of its work. */
  def current: Option[Path] = currentFile.get

  /**
   * The loggers for `options`: production's ([[Logging.layer]]) without `--debug`; with it, debug level to `name`'s
   * [[debugFile]] and to stderr (unless `quietConsole`: info there, the detail being in the file), and the process's
   * trajectories.
   */
  def layer(options: Options, name: String, quietConsole: Boolean = false): ZLayer[Any, Nothing, Unit] =
    if !options.debug then Logging.layer
    else
      val path = debugFile(name)
      val debug = LogFilter.LogLevelByNameConfig(LogLevel.Debug)
      val console = makeConsoleErrLogger(ConsoleLoggerConfig(Logging.format,
        if quietConsole then LogFilter.LogLevelByNameConfig(LogLevel.Info) else debug))
      val file = makeFileLogger(FileLoggerConfig(path, Logging.format, debug))
      val loggers = Runtime.removeDefaultLoggers ++ ZLayer.scoped:
        ZIO.attemptBlocking(Files.createDirectories(path.getParent)).ignoreLogged *>
          ZIO.succeed(currentFile.set(Some(path))) *>
          ZIO.foreachDiscard(List(console, file))(_.flatMap(logger => ZIO.withLoggerScoped(Logging.withoutNoise(logger))))
      // said once the loggers are in place: before, ZIO's default logger would write it to stdout, the protocol's
      loggers >+> ZLayer.fromZIO(ZIO.logInfo(s"debug log: $path")) >+> Trajectories.named(name)

  /** The loggers for the process's arguments; bad arguments are reported on stderr and end the process. */
  def fromArgs(name: String): ZLayer[ZIOAppArgs, Nothing, Unit] =
    ZLayer.fromZIO(ZIOAppArgs.getArgs).flatMap: args =>
      Options.parse(args.get.toList) match
        case Right(options) => layer(options, name)
        case Left(message)  => ZLayer.fromZIO(ZIO.succeed(java.lang.System.err.println(message)) *> ZIO.die(IllegalArgumentException(message)))

/** soness with the development build's `--debug` and nothing else (no self-improvement): what the subprocess specs debug. */
object DebugMain extends ZIOAppDefault:
  override val bootstrap = Debugging.fromArgs("soness-debug")
  override def gracefulShutdownTimeout: Duration = 10.seconds
  def run = Soness.serve(Nil).catchSome { case _: String => exit(ExitCode.failure) }
