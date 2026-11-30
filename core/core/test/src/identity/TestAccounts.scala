package grit.core.identity

import grit.core.id.{PrincipalId, TestPrincipalIds}

/** Accounts as the suites spell them, and the principal core's in-memory stores take one to
  * be: a person of that one account, whose id is the account's spelling. `grit.dbos` mints a
  * person's id instead, so a contract run against both asks its store whom an account is linked
  * to, never this.
  */
object TestAccounts {

  /** `text` as an account ([[Account.read]]), failing the test when it is none. */
  def account(text: String): Account =
    Account.read(text).fold(e => throw new java.lang.AssertionError(e), identity)

  /** `text` as an account a source names ([[Account.Sourced]]), failing the test when it is
    * none.
    */
  def sourced(text: String): Account.Sourced =
    Account
      .read(text)
      .toOption
      .flatMap(Account.Sourced.of)
      .getOrElse(throw new java.lang.AssertionError(s"no source's account: $text"))

  /** The principal whose one account is `account`: its id is the account's spelling. */
  def principalId(account: Account): PrincipalId =
    TestPrincipalIds.stored(Account.written(account))

  /** Whom writing through `account` is done for, as `grit.dbos` resolves an account seen once
    * and never attested: grit for [[Account.Grit]]; otherwise the person of that one account,
    * its home, whom no realm attests a full member.
    */
  def principal(account: Account): Principal =
    if (account == Account.Grit) Principal.Grit
    else
      Principal.Person(
        principalId(account),
        Set(Held(account, Evidence.Home, Membership.None))
      )
}
