package com.jamesward.soness.dev

import com.jamesward.soness.*
import com.jamesward.zioacp.schema.AvailableCommand
import zio.*
import zio.stream.ZStream

import java.nio.file.{Files, Path, StandardWatchEventKinds, WatchEvent}

/**
 * The development build's `/restart`, and telling the sessions when the build they run was replaced. `Test / stage`
 * rebuilds `soness-dev` in place (its `test-stage` directory, deleted and written again), which a running process
 * doesn't pick up: each of its sessions is told once, at its next turn, that `/restart` starts the new build. The
 * process exits (its finalizers run: trajectories written, MCP servers and writers stopped), and the ACP client
 * starts the agent again for the next message.
 *
 * `staged` is the staged build's directory (none when not run from one: from sbt); `exit` ends the process.
 */
final class Restart(staged: Option[Path] = Restart.staged, exit: UIO[Unit] = Restart.exitProcess) extends Extension:

  /** Completed once the staged build is replaced; its watch starts with the first session. */
  private val rebuilt: Promise[Nothing, Unit] = Unsafe.unsafely(Promise.unsafe.make(FiberId.None))
  private val watching: Ref[Boolean] = Unsafe.unsafely(Ref.unsafe.make(false))

  override def commands(session: Extension.Session): List[AvailableCommand] = List(Restart.Command)

  override def command(session: Extension.Session, name: String, input: String): Option[UIO[String]] =
    Option.when(name == Restart.Command.name):
      // after the answer has gone out: the client sees why the agent went away
      ZIO.logInfo(s"/restart in session ${session.id}") *> (exit.delay(Restart.Grace)).forkDaemon
        .as("Restarting soness-dev: your next message starts it again" +
          staged.fold("")(dir => s" from $dir") + ".")

  override def started(session: Extension.Session): UIO[Unit] =
    ZIO.foreachDiscard(staged): dir =>
      watching.getAndSet(true).flatMap(started => watch(dir).when(!started)) *>
        session.fork(rebuilt.await *> session.tell(Restart.Rebuilt))

  /** Completes [[rebuilt]] when the staged directory is replaced (created again in its parent), for the process's life. */
  private def watch(dir: Path): UIO[Unit] =
    Restart.replaced(dir).take(1).runDrain
      .zipRight(ZIO.logInfo(s"soness-dev was rebuilt in $dir: /restart starts it") *> rebuilt.succeed(()))
      .catchAllCause(c => ZIO.logWarningCause(s"watching $dir for a rebuild failed", c))
      .forkDaemon.unit

object Restart:

  val Command: AvailableCommand = AvailableCommand("restart", "Restart soness-dev, for a new build (Test / stage) to take effect")

  val Rebuilt: String = "soness-dev was rebuilt (`Test / stage`): this process still runs the old build. /restart starts the new one."

  /** How long after `/restart`'s answer the process exits: the answer is sent first. */
  val Grace: Duration = 1.second

  /** Ends the process as a SIGTERM does: the program is interrupted and its finalizers run. */
  val exitProcess: UIO[Unit] = ZIO.attemptBlocking(java.lang.System.exit(0)).ignoreLogged

  /**
   * The staged build this process runs from: the directory above the `lib` that holds this class's jar, when it has
   * `bin/soness-dev` (`Test / stage`'s layout).
   */
  lazy val staged: Option[Path] =
    scala.util.Try(Path.of(classOf[Restart].getProtectionDomain.getCodeSource.getLocation.toURI)).toOption
      .flatMap(jar => Option(jar.getParent)).filter(_.getFileName.toString == "lib").flatMap(lib => Option(lib.getParent))
      .filter(dir => Files.isExecutable(dir.resolve("bin").resolve("soness-dev")))

  /**
   * Each time `dir` is created again in its parent (`Test / stage` deletes it and writes it whole). The parent is
   * watched, not `dir`: deleting `dir` ends a watch of it.
   */
  def replaced(dir: Path): ZStream[Any, Throwable, Unit] =
    ZStream.unwrapScoped:
      for
        abs     <- ZIO.succeed(dir.toAbsolutePath.normalize)
        service <- ZIO.fromAutoCloseable(ZIO.attemptBlocking(abs.getFileSystem.newWatchService()))
        _       <- ZIO.attemptBlocking(abs.getParent.register(service, StandardWatchEventKinds.ENTRY_CREATE))
      yield ZStream.repeatZIO(ZIO.attemptBlockingInterrupt {
        val key = service.take()
        val names = key.pollEvents().toArray.toList.collect { case e: WatchEvent[?] => e.context() }.collect { case p: Path => p }
        key.reset()
        names.exists(_.equals(abs.getFileName))
      }).filter(identity).as(())
