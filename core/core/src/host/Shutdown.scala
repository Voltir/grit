package grit.core.host

import scala.concurrent.duration.*

/** A command that stops what a working copy's builds leave running, run in the copy only when
  * `ifPresent` is there (no path: always). Running it twice is as running it once.
  */
final case class Shutdown(command: Argv, ifPresent: Option[RelPath]) extends caps.Pure

object Shutdown {

  /** 30 seconds: the longest [[ran]] waits on a shutdown before it is killed. */
  val Longest: FiniteDuration = 30.seconds

  /** What running a shutdown came to. */
  enum Released extends caps.Pure {

    /** `ifPresent` is not in the copy: nothing was started. */
    case NothingRunning

    /** It exited 0. */
    case Stopped

    /** It exited non-zero, ran past [[Longest]], or could not start: `why`. */
    case Failed(why: HostError)
  }

  /** `shutdown` run by `processes` in `dir`, within [[Longest]]. Never throws. */
  def ran(shutdown: Shutdown, processes: Processes^, dir: RelPath): Released = {
    val checked: Either[HostError, Boolean] = shutdown.ifPresent match {
      case None => Right(true)
      case Some(path) =>
        Argv.of("test", "-e", RelPath.value(path)) match {
          case Left(why) => Left(HostError.Failed(why))
          case Right(probe) => processes.run(probe, dir, Longest).map(_.exit == 0)
        }
    }
    checked match {
      case Left(why) => Released.Failed(why)
      case Right(false) => Released.NothingRunning
      case Right(true) =>
        processes.run(shutdown.command, dir, Longest) match {
          case Left(why) => Released.Failed(why)
          case Right(run) if run.exit == 0 => Released.Stopped
          case Right(run) =>
            Released.Failed(
              HostError.Failed(
                s"`${shutdown.command.written}` exited ${run.exit}: ${run.output.text.trim}"
              )
            )
        }
    }
  }
}
