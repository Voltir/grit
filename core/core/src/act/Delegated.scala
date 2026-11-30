package grit.core.act

import scala.concurrent.duration.FiniteDuration

import grit.core.flow.Tainted
import grit.core.id.TurnRef
import grit.core.message.Cost

/** How a run started for one task ended, as whoever started it reads it: a parent turn that
  * spawned it, or an edge that started it for the person it serves.
  */
enum Delegated extends caps.Pure {

  /** It answered; its reply as the reader's transaction read it. */
  case Replied(child: TurnRef, reply: Tainted[String], spent: Cost)

  /** Ended at its spend cap or its round limit; `reply` is what it said, if anything. */
  case Limited(child: TurnRef, reply: Option[Tainted[String]], spent: Cost)

  case Refused(why: Delegation.Refused)

  /** Its parent's turn had already spawned `most` children. */
  case OverLimit(most: Int)

  /** No run was made, started or found: `why` says so in words a person may be shown. */
  case Unspawned(why: String)

  /** No run was made: the deployment's spend today reached its daily cap
    * ([[grit.core.inbox.InboxError.OverCap]]).
    */
  case OverDailyCap

  /** Enqueued on its machine's queue and not yet started, for `waited`. Only
    * [[grit.core.edge.EdgeSpawns.status]] answers it.
    */
  case Waiting(child: TurnRef, waited: FiniteDuration)

  /** Not ended within the wait it was given. */
  case Unanswered(child: TurnRef)

  /** Ended, its reply unread: above what the reader's transaction may read, or that transaction
    * knows more than the request's `bound`.
    */
  case Unread(child: TurnRef)

  /** Ended without replying, or its reply could not be read; `why` says which. */
  case Failed(child: TurnRef, why: String)
}
