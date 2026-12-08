package grit.core.host

import scala.concurrent.duration.*

/** A command that readies a working copy for the commands a run gives it (`npm ci`, say), run
  * once each time a copy is made, at the copy's root, killed past `longest`. A copy whose set-up
  * did not pass is set up again at its next open, so it must be safe to run twice.
  */
final case class SetUp private (command: Argv, longest: FiniteDuration) extends caps.Pure

object SetUp {

  /** Refused unless `longest` is at least a second and at most [[Runs.Longest]]. */
  def of(command: Argv, longest: FiniteDuration): Either[String, SetUp] =
    if (longest < 1.second || longest > Runs.Longest)
      Left(
        s"a set-up's longest must be at least a second and at most ${Runs.Longest}, not $longest"
      )
    else Right(SetUp(command, longest))

  /** `setUp` run by `processes` in `dir`. Never throws. `TimedOut` past its `longest`; `Failed`
    * naming its exit and the end of its output when that is not 0.
    */
  def ran(setUp: SetUp, processes: Processes^, dir: RelPath): Either[HostError, Unit] =
    processes.succeeded(setUp.command, dir, setUp.longest).map(_ => ())
}
