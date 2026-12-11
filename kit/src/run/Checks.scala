package grit.kit.run

import scala.annotation.tailrec
import scala.concurrent.duration.*

import grit.core.clock.Clock
import grit.core.host.{Argv, HostError, NotAdmitted, RunId, RunStatus, Runs}
import grit.core.store.{Acceptance, WentOn}

/** A run's acceptance check, run as one of its commands: `grit work`'s after each turn that
  * answers, and grit's own as each turn of a coding run ends (`branch_state`).
  */
object Checks {

  /** `check` started as one of `runs`, at its root, and waited for until it ends, stopped with
    * what it started at `within`: exit 0 `Passed`; any other exit, or running past `within`,
    * `Failed` named `named`, keeping the end of its output ([[WentOn.failed]]); `Unrun` when it
    * cannot start, or as `runs` refuses it (its output past
    * [[grit.core.host.Workspace.MaxFileBytes]] among them), cut as [[Acceptance.unrun]] cuts it.
    * `within` counts from the call, waiting to be admitted included; `Unrun`, naming the request,
    * when still waiting.
    */
  def accepted(
      runs: Runs^,
      check: Argv,
      named: WentOn.Command,
      within: FiniteDuration,
      clock: Clock^
  ): Acceptance = {
    val began = clock.millis()
    val left: () ->{clock} FiniteDuration = () =>
      (within - (clock.millis() - began).millis).max(Duration.Zero)
    runs.start(check, within, within).flatMap((id, status) => ended(runs, id, status, left)) match {
      case Right(Right((Some(0), _))) => Acceptance.Passed
      case Right(Right((exit, output))) => Acceptance.Failed(WentOn.failed(named, exit, output))
      case Right(Left(waiting)) => Acceptance.unrun(waiting.message)
      case Left(refused) => Acceptance.unrun(refused.message)
    }
  }

  /** The run `id` of `runs`, standing as `status`, waited for until it ends or `left` is none:
    * its exit, `None` when it was killed or stopped, and its output; still waiting to be
    * admitted then, stopped, and `ResourceLimit`.
    */
  @tailrec private def ended(
      runs: Runs^,
      id: RunId,
      status: RunStatus,
      left: () => FiniteDuration
  ): Either[HostError, Either[NotAdmitted, (Option[Int], String)]] = status match {
    case RunStatus.Waiting(request, waited, totals) if left() <= Duration.Zero =>
      val _ = runs.stop(id)
      Right(Left(NotAdmitted.ResourceLimit(request, waited, totals)))
    case RunStatus.Going(_, _, _) if left() <= Duration.Zero =>
      runs.stop(id) match {
        case Right((_, next)) => ended(runs, id, next, left)
        case Left(refused) => Left(refused)
      }
    case RunStatus.Going(_, _, _) | RunStatus.Waiting(_, _, _) =>
      runs.tail(id, left().min(Runs.Wait)) match {
        case Right((_, next)) => ended(runs, id, next, left)
        case Left(refused) => Left(refused)
      }
    case RunStatus.Ended(exit, output) => Right(Right((Some(exit), output.text)))
    case RunStatus.TimedOut(_, output) => Right(Right((None, output.text)))
    case RunStatus.Stopped(_, output) => Right(Right((None, output.text)))
  }
}
