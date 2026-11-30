package grit.slack.edge

import grit.core.id.AttesterName
import grit.core.identity.{Account, Realm}
import grit.slack.event.{BotId, TeamId, UserId, Writer}

/** How grit names Slack's people, for the edge and for a deployment's groups and vouchings
  * alike.
  */
object SlackAccounts {

  /** `user` of `team`: `slack:{team}/{user}`; why not, when either id is blank or holds `/` or
    * whitespace, as no id Slack sends does.
    */
  def account(team: TeamId, user: UserId): Either[String, Account.Sourced] =
    of(team, "user", UserId.value(user))

  /** The account `writer` writes through in `team`: a person's, as [[account]] names it; an
    * app's bot user's, when it has one, else its bot's, `slack:{team}/{B…}`. Why not, as
    * [[account]] says.
    */
  def account(team: TeamId, writer: Writer): Either[String, Account.Sourced] = writer match {
    case Writer.App(b, None) => of(team, "bot", BotId.value(b))
    case Writer.App(_, Some(u)) => account(team, u)
    case Writer.Person(u) => account(team, u)
  }

  /** Every account of `team`, `slack:{team}/…`: what a deployment trusts [[Attester]] for, and
    * what a group naming the team's full members names; why not, as [[account]] refuses a
    * team's id.
    */
  def realm(team: TeamId): Either[String, Realm] =
    id("team", TeamId.value(team)).flatMap(Realm.of("slack", _))

  /** The user `account` names in `team`, when it is `slack:{team}/{user}`; `None` for an
    * account of another team or source, or of a bot ([[bot]]).
    */
  def user(account: Account, team: TeamId): Option[UserId] =
    within(account, team).filterNot(_.startsWith("B")).map(UserId(_))

  /** The bot `account` names in `team`, when it is `slack:{team}/{B…}`, as [[account]] names
    * an app with no bot user; `None` for any other account.
    */
  def bot(account: Account, team: TeamId): Option[BotId] =
    within(account, team).filter(_.startsWith("B")).map(BotId(_))

  /** The id `account` names in `team`, when it is `slack:{team}/{id}`. */
  private def within(account: Account, team: TeamId): Option[String] =
    Some(Account.written(account))
      .filter(_.startsWith(s"slack:${TeamId.value(team)}/"))
      .map(_.drop(s"slack:${TeamId.value(team)}/".length))
      .filter(u => u.nonEmpty && !u.contains('/'))

  /** `slack:{team}/{id}`, `id` a Slack id of `what`; why not, as [[account]] says. */
  private def of(team: TeamId, what: String, text: String): Either[String, Account.Sourced] =
    for {
      t <- id("team", TeamId.value(team))
      i <- id(what, text)
      a <- Account.of("slack", s"$t/$i")
    } yield a

  /** `slack`, the attester the Slack edge is: what a deployment's vouching for a team's realm
    * names ([[grit.core.identity.Vouching]]).
    */
  val Attester: AttesterName = AttesterName("slack")

  /** `text` as a Slack id of `what`, or why not. */
  private def id(what: String, text: String): Either[String, String] =
    Either.cond(
      text.nonEmpty && !text.exists(c => c == '/' || c.isWhitespace),
      text,
      s"a Slack $what id is not blank and holds no / or whitespace: $text"
    )
}
