package grit.core.store

import scala.concurrent.duration.*

import grit.core.host.Clipped
import grit.core.visibility.Integrity

/** Why grit went on with a task in a new turn (ADR 0058). */
sealed trait WentOn extends caps.Pure

object WentOn {

  /** The turn before ended at its limit without declaring its task done. */
  case object AtLimit extends WentOn

  /** The turn before answered and the task's check passed, but its branch was not offered:
    * nothing committed on it, or commits its remote repository lacks.
    */
  case object Unpushed extends WentOn

  /** The turn before answered and the task's check passed, and its branch is pushed, but no
    * pull request was opened from it.
    */
  case object Unopened extends WentOn

  /** The turn before ended with a reply and no request to go on, and the task's acceptance
    * command `command` then failed: `exit` its exit code, `None` when it ran past the limit it
    * ran under ([[Acceptance.Longest]] for a turn's check, [[CheckLongest]] for `grit work`'s)
    * and was stopped; `tail` the end of its output, as [[failed]] cuts it.
    */
  final case class CheckFailed private[WentOn] (command: Command, exit: Option[Int], tail: String)
      extends WentOn

  /** Findings a reviewer sent back on the turn before's reply and branch, for this turn to act
    * on: a model's or a person's words, shown to the run as material, never as grit's.
    */
  final case class Findings private[WentOn] (text: String) extends WentOn

  object Findings {

    /** `text` trimmed, or why not: blank, or over [[TailBytes]] bytes of UTF-8 once trimmed. */
    def of(text: String): Either[String, Findings] = {
      val trimmed = text.trim
      if (trimmed.isEmpty) Left("the findings are empty")
      else if (trimmed.getBytes(java.nio.charset.StandardCharsets.UTF_8).length > TailBytes)
        Left(s"the findings are over $TailBytes bytes")
      else Right(Findings(trimmed))
    }
  }

  object CheckFailed {

    /** What a check with no `exit` did, run under `longest`, in the words grit tells it in:
      * `it ran past 8 minutes and was stopped` for a `longest` of 8 minutes.
      */
    def ranPast(longest: FiniteDuration): String =
      s"it ran past ${longest.toMinutes} minutes and was stopped"

    /** A failed check as stored: refused when `exit` is 0, or `tail` is not what [[failed]]
      * keeps of it (over [[TailLines]] lines or [[TailBytes]] bytes, or holding an escape or a
      * control character).
      */
    def read(command: Command, exit: Option[Int], tail: String): Either[String, CheckFailed] =
      if (exit.contains(0)) Left("a failed check's exit code is not 0")
      else if (kept(tail) != tail) Left("a failed check's output is over its bound or not clean")
      else Right(CheckFailed(command, exit, tail))
  }

  /** A task's acceptance command, as its driver names it, at most [[CommandBytes]] bytes of
    * UTF-8 and not blank: run by the driver with `sh -c` in the task's directory.
    */
  final case class Command private (text: String) extends caps.Pure

  object Command {

    /** `text` as a command, or why it is none: blank, or over [[CommandBytes]] bytes. */
    def of(text: String): Either[String, Command] =
      if (text.isBlank) Left("the check command is empty")
      else if (text.getBytes(java.nio.charset.StandardCharsets.UTF_8).length > CommandBytes)
        Left(s"the check command is over $CommandBytes bytes")
      else Right(Command(text))
  }

  /** How far a continuation for `reason` carrying `checkout` is believed, its task's first
    * message believed at `task`: a failed check's output and what was read of the checkout are
    * the checkout's, believed no higher than [[Integrity.Member]], as a coding tool's result is.
    */
  def believed(reason: WentOn, checkout: CheckoutState, task: Integrity): Integrity =
    reason match {
      case AtLimit | Unpushed | Unopened if checkout.isEmpty => task
      case _ => task.meet(Integrity.Member)
    }

  /** The most bytes of UTF-8 an acceptance command holds. */
  val CommandBytes: Int = 1024

  /** The most lines a failed check's output keeps. */
  val TailLines: Int = 60

  /** The most bytes of UTF-8 a failed check's output keeps, newlines counted. */
  val TailBytes: Int = 4 * 1024

  /** How long `grit work`'s check runs before it is stopped and counted as failed; a turn's
    * check is stopped at [[Acceptance.Longest]] instead.
    */
  val CheckLongest: FiniteDuration = 30.minutes

  /** `command` failed with `exit` (`None`: stopped past the limit it ran under,
    * [[Acceptance.Longest]] for a turn's check or [[CheckLongest]] for `grit work`'s), its output
    * `output` kept as its end: ANSI escapes and control characters other than newline and tab
    * removed (a carriage return read as a newline) and trailing whitespace dropped, then cut
    * to its last [[TailLines]] lines
    * and [[TailBytes]] bytes. A check that exits 0 passes; an `exit` of 0 given here is kept
    * as `None`.
    */
  def failed(command: Command, exit: Option[Int], output: String): CheckFailed =
    CheckFailed(command, exit.filterNot(_ == 0), kept(output))

  private def kept(output: String): String = {
    val clean = Clipped.plain(output.replace("\r\n", "\n").replace('\r', '\n')).stripTrailing()
    Clipped.tail(clean, _ => None, TailBytes, TailLines).text
  }
}
