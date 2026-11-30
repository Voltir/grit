package grit.core.store

import grit.core.id.PrincipalId
import grit.core.identity.{Account, Membership}
import grit.core.visibility.Label

/** One change a vouching made, or why it made none. `was` and `now` are what writing through
  * the account was cleared for before and after ([[Tx.clearanceOf]]).
  * None holds an email.
  */
enum Linking {

  /** `account` is now `person`, the person of the email its realm attests. */
  case Linked(account: Account, person: PrincipalId, was: Label, now: Label)

  /** `account` is no longer `person`, an email's person. */
  case Unlinked(account: Account, person: PrincipalId, was: Label, now: Label)

  /** Its realm now attests `account` `membership`, where it attested another. */
  case Attested(account: Account, membership: Membership, was: Label, now: Label)

  /** No realm the voucher holds holds `account`: nothing was recorded. */
  case Outside(account: Account)

  /** `account`'s verified email is in no domain the deployment claims: no email was kept. */
  case Unclaimed(account: Account)

  /** A line for the log, naming accounts, people's ids and clearances. */
  def message: String = this match {
    case Linked(account, person, was, now) =>
      s"${Account.written(account)} linked to ${PrincipalId.value(person)}: ${Linking.change(was, now)}"
    case Unlinked(account, person, was, now) =>
      s"${Account.written(account)} unlinked from ${PrincipalId.value(person)}: ${Linking.change(was, now)}"
    case Attested(account, membership, was, now) =>
      val is = membership match {
        case Membership.Full => "a full member of its realm"
        case Membership.Automated => "a program its realm installed"
        case Membership.None => "neither a full member of its realm nor a program it installed"
      }
      s"${Account.written(account)} is $is: ${Linking.change(was, now)}"
    case Outside(account) =>
      s"${Account.written(account)} not recorded: no realm the voucher holds holds it"
    case Unclaimed(account) =>
      s"${Account.written(account)}'s verified email is in no domain the deployment claims: no email kept"
  }
}

object Linking {

  private def change(was: Label, now: Label): String =
    s"${Label.written(was)} -> ${Label.written(now)}"
}
