package grit.core.identity

/** What a realm's source says of one of its accounts. */
enum Standing {

  /** A full member, with the email the source verified for them, if any. */
  case Full(email: Option[Email])

  /** A program the realm installed, such as a chat app. */
  case Automated

  /** Not a full member nor a program the realm installed (a guest, a member or an app of
    * another organisation, invited, suspended or deactivated), or no account the source knows
    * or will say who it is.
    */
  case Outside

  /** What the realm attests the account by saying this. */
  def membership: Membership = this match {
    case Full(_) => Membership.Full
    case Automated => Membership.Automated
    case Outside => Membership.None
  }
}

/** What a trusted realm attests an account: a full member, a program it installed, or neither.
  * Ordered by how far it is believed: `None`, then `Automated`, then `Full`.
  */
enum Membership {
  case None, Automated, Full
}

object Membership {
  given Ordering[Membership] = Ordering.by(_.ordinal)
}

/** What `account`'s realm's source says of it. */
final case class Vouched(account: Account, standing: Standing)
