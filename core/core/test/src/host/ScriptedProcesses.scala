package grit.core.host

import scala.concurrent.duration.FiniteDuration

/** [[Processes]] whose `run` answers `script`, one a call in order, noting every argv and timeout
  * it was asked: a fake of a stateful capability, so it may hold its log (STYLE rule 7). A call
  * past the script's answers is `Failed`, and nothing can be started.
  */
final class ScriptedProcesses(script: List[Either[HostError, Ran]]) extends Processes {

  // What it was asked, in order, and the answers left: each touched by the test's one thread
  // alone.
  private val seen = scala.collection.mutable.ArrayBuffer.empty[(Argv, FiniteDuration)]
  private val answers = scala.collection.mutable.ArrayBuffer.from(script)

  /** Every argv it was asked, with its timeout, in order. */
  def asked: Vector[(Argv, FiniteDuration)] = seen.toVector

  def run(argv: Argv, dir: RelPath, timeout: FiniteDuration): Either[HostError, Ran] = {
    seen += ((argv, timeout))
    if (answers.isEmpty) Left(HostError.Failed("nothing scripted")) else answers.remove(0)
  }

  def started[A](argv: Argv, dir: RelPath)(body: Started^ => A): Either[HostError, A] =
    Left(HostError.Failed("not started here"))
}
