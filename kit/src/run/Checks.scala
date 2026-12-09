package grit.kit.run

import scala.annotation.tailrec
import scala.concurrent.duration.FiniteDuration

import grit.core.host.{Argv, HostError, RunId, RunStatus, Runs}
import grit.core.store.{Acceptance, WentOn}

/** A run's acceptance check, run as one of its commands: `grit work`'s after each turn that
  * answers, and grit's own as each turn of a coding run ends (`branch_state`).
  */
object Checks {

  /** `check` started as one of `runs`, at its root, and waited for until it ends, killed with
    * what it started at `within`: exit 0 `Passed`; any other exit, or running past `within`,
    * `Failed` named `named`, keeping the end of its output ([[WentOn.failed]]); `Unrun` when it
    * cannot start, or as `runs` refuses it (its output past
    * [[grit.core.host.Workspace.MaxFileBytes]] among them), cut as [[Acceptance.unrun]] cuts it.
    */
  def accepted(
      runs: Runs^,
      check: Argv,
      named: WentOn.Command,
      within: FiniteDuration
  ): Acceptance =
    runs.start(check, within, within).flatMap((id, status) => ended(runs, id, status)) match {
      case Right((Some(0), _)) => Acceptance.Passed
      case Right((exit, output)) => Acceptance.Failed(WentOn.failed(named, exit, output))
      case Left(refused) => Acceptance.unrun(refused.message)
    }

  /** The run `id` of `runs`, standing as `status`, waited for until it ends: its exit, `None`
    * when it was killed, and its output.
    */
  @tailrec private def ended(
      runs: Runs^,
      id: RunId,
      status: RunStatus
  ): Either[HostError, (Option[Int], String)] = status match {
    case RunStatus.Going(_, _, _) | RunStatus.Waiting(_, _, _) =>
      runs.tail(id, Runs.Wait) match {
        case Right((_, next)) => ended(runs, id, next)
        case Left(refused) => Left(refused)
      }
    case RunStatus.Ended(exit, output) => Right((Some(exit), output.text))
    case RunStatus.TimedOut(_, output) => Right((None, output.text))
    case RunStatus.Stopped(_, output) => Right((None, output.text))
  }
}
