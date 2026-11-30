package grit.core.identity

import grit.core.id.PrincipalId

/** How an account is its person's. */
enum Evidence {

  /** It is its home: the person of its own it was when first seen. */
  case Home

  /** A trusted realm attests it an email in a claimed domain, so it is that email's person. */
  case Vouched
}

/** One account of a person, as the store holds it now: how it is theirs, and what a trusted
  * realm attests it.
  */
final case class Held(account: Account, evidence: Evidence, membership: Membership)

/** Who an action is done for, as the store resolves them when a transaction opens. */
enum Principal {

  /** grit itself. */
  case Grit

  /** A person, and their accounts, as the store resolved them. */
  case Person(id: PrincipalId, accounts: Set[Held])

  /** Whether a trusted realm vouches this a full member, through any account: what clearance
    * and authority read.
    */
  def vouched: Boolean = attested == Membership.Full

  /** The highest membership a trusted realm attests of any of its accounts, `None` for grit:
    * what its words are believed at.
    */
  def attested: Membership = this match {
    case Grit => Membership.None
    case Person(_, accounts) => accounts.map(_.membership).maxOption.getOrElse(Membership.None)
  }
}
