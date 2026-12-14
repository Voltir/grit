package grit.core.tool

import grit.core.visibility.{Cap, Integrity}

/** What a tool's results are believed at, by outcome, when the outcome does not say
  * ([[Outcome.Done.integrity]]). It covers a call at no service: one at a service is believed at
  * that service's declared output instead ([[grit.core.visibility.Visibility.outputOf]]).
  */
enum Believed derives CanEqual {

  /** At `integrity`. */
  case At(integrity: Integrity)

  /** As grit's own words, which say nothing grit did not write: at the level of the turn that
    * runs the call, so they never lower it.
    */
  case Own

  /** At `integrity` when its call is [[Outcome.Done]]; any other outcome, whose words may quote
    * what is outside, at [[Cap.Undeclared]].
    */
  case DoneAt(integrity: Integrity)

  /** What `outcome`, a call's, is believed at in a turn at `level`. */
  def at(level: Integrity, outcome: Outcome): Integrity = this match {
    case At(integrity) => integrity
    case Own => level
    case DoneAt(integrity) =>
      outcome match {
        case _: Outcome.Done => integrity
        case _ => Cap.Undeclared
      }
  }
}

object Believed {

  /** What a tool that declares nothing is believed at: [[Cap.Undeclared]]. */
  val Default: Believed = At(Cap.Undeclared)
}
