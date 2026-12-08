package com.jamesward.soness.dev

import com.jamesward.soness.*

import zio.*
import zio.stream.ZStream

import java.nio.file.{Files, Path, StandardWatchEventKinds, WatchEvent}

/**
 * soness's trajectories being written, followed: the turns of the tasks at a path (a process's trajectory directory,
 * or one task's file) as they end. The file system says when a file changes, through a `WatchService`: nothing polls.
 * A trajectory is rewritten whole as its task goes on, and its task has ended once its root `extra.soness` says how.
 */
object Watch:

  /**
   * The turns at `path` that end from now on (or, `fromStart`, those that had ended already too); `already`, the ids of
   * those that had ended when the watch was asked for (what ends while it starts is kept).
   */
  def endedTurns(path: Path, fromStart: Boolean = false, already: Option[Set[String]] = None): ZStream[Any, Throwable, Transcript.Turn] =
    ZStream.unwrapScoped:
      for
        abs     <- ZIO.succeed(path.toAbsolutePath.normalize)
        dir      = if Files.isDirectory(abs) then abs else abs.getParent
        service <- ZIO.fromAutoCloseable(ZIO.attemptBlocking(abs.getFileSystem.newWatchService()))
        // a file is written to a temporary one and moved into place: that's a create
        _       <- ZIO.attemptBlocking(dir.register(service, StandardWatchEventKinds.ENTRY_CREATE, StandardWatchEventKinds.ENTRY_MODIFY))
        // what has ended already is seen, not told again (unless `fromStart`)
        before  <- if fromStart then ZIO.succeed(Set.empty[String]) else already.fold(endedIds(abs))(ZIO.succeed(_))
        seen    <- Ref.make(before)
      yield
        val changes = ZStream.unit ++ ZStream.repeatZIO(ZIO.attemptBlockingInterrupt {
          val key = service.take()
          val names = key.pollEvents().toArray.toList.collect { case e: WatchEvent[?] => e.context() }.collect { case p: Path => p }
          key.reset()
          names
        }).filter(names => names.exists(n => abs.equals(dir) || n.equals(abs.getFileName))).as(())
        changes.mapZIO(_ => ended(abs).flatMap(turns => seen.modify(s => (turns.filterNot(t => s(t.id)), s ++ turns.map(_.id)))))
          .flattenIterables

  /** The ids of the turns at `path` that have ended. */
  def endedIds(path: Path): Task[Set[String]] = ended(path.toAbsolutePath.normalize).map(_.map(_.id).toSet)

  /** The turns at `path` that have ended; one that can't be read is logged and skipped. */
  private def ended(path: Path): Task[List[Transcript.Turn]] =
    TrajectoryView.files(path).flatMap(fs => ZIO.foreach(fs)(f =>
      TrajectoryView.read(f).tapErrorCause(c => ZIO.logWarningCause(s"watch: reading $f failed", c)).option))
      .map(_.flatten.filter(_.ended).flatMap(TrajectoryView.turn))
