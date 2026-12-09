package grit.core.act

import grit.core.id.JobName
import grit.core.place.Place
import grit.core.visibility.{Integrity, Label}

/** Why a move was not made. */
enum MoveError {

  /** The run made a move of this name already. */
  case Repeated(name: MoveName)

  /** The run named an occasion in `room` already: one occasion a room a run. */
  case RoomTaken(room: Place)

  /** `job` is not one of the acting plugin's own jobs: nothing was booked. */
  case NotOwn(job: JobName)

  /** The run reached its limit of `limit` moves of `kind`. */
  case OverLimit(kind: MoveKind, limit: Int)

  /** The acting's allowance did not admit an ask: the spend it is held to (the day's, or its
    * conversation's under a spend cap) reached its cap, or under a spend cap was not all priced.
    */
  case Capped

  /** No catalog could be read, the provider or classifier failed after its retries, or the
    * reply did not read: `why`.
    */
  case Model(why: String)

  /** No model or classifier the ask could go to is cleared for `classification`, the label of
    * what it is made from: a deployment's declaration, so asking again changes nothing.
    */
  case Uncleared(classification: Label)

  /** What a keep was to write from is believed at `integrity`, less than
    * [[Integrity.Outside]]: nothing was written, and the move counts as made.
    */
  case Below(integrity: Integrity)

  /** The store failed, or a keep's body returned `Left`: `why`. Nothing the move wrote is kept,
    * and the move counts as made: making it again under its name is [[Repeated]].
    */
  case Store(why: String)

  /** On a rerun, the input of the move `name`, or of an earlier one, differs from what the run
    * recorded when it first made it: the run's code read something besides its `JobRun` and its
    * moves' results. Every later move is refused so too.
    */
  case Diverged(name: MoveName)

  /** The move makes the downgrade `node` (its name), which the run's program does not declare
    * in its `within`: the run's code, so making it again changes nothing.
    */
  case Undeclared(node: String)
}

object MoveError {

  /** Why a move was not made, as a run's reply says it: one clause, lower case, naming the
    * move or the limit when it has one.
    */
  def said(error: MoveError): String = error match {
    case Below(_) => "it came from somewhere not trusted enough to keep"
    case Repeated(name) => s"the move ${MoveName.value(name)} was made already"
    case RoomTaken(room) => s"the run named one occasion in ${room.written} already"
    case OverLimit(kind, limit) => s"the run reached its limit of $limit ${plural(kind)}"
    case Capped => "the recorded spend reached its cap, or was not all priced"
    case Model(why) => why
    case Uncleared(at) => s"no model is cleared for ${Label.shown(at)}"
    case Store(why) => why
    case Diverged(name) => s"the run's moves differ from its record at ${MoveName.value(name)}"
    case Undeclared(node) => s"the job's code does not allow the $node it used"
    case NotOwn(job) => s"${JobName.value(job)} is not this plugin's job"
  }

  private def plural(kind: MoveKind): String = kind match {
    case MoveKind.Ask => "asks"
    case MoveKind.Judge => "judgments"
    case MoveKind.Call => "calls"
    case MoveKind.Keep => "keeps"
    case MoveKind.Occasion => "occasions"
    case MoveKind.Later => "later bookings"
    case MoveKind.Delegate => "runs of work"
  }
}
