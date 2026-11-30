package grit.slack.client

import grit.core.id.Href
import grit.core.identity.Standing
import grit.slack.event.ResponseUrl

/** The Slack contract, kept by the fake. */
object FakeSlackContractTests extends SlackContract {
  import SlackContract.*

  private def fake(limited: Int, down: Boolean): FakeSlack = {
    val slack = new FakeSlack
    slack.me = Self(Team, Bot, OwnBot, Href.of(Address))
    slack.domain = Domain
    slack.names = Map(Ana -> Some("Ana"), Bot -> Some("grit"), Gia -> Some("Gia"))
    slack.standings = Map(Ana -> AnaStanding, Bot -> Standing.Automated, Gia -> Standing.Outside)
    slack.bots = Map(
      Webhook -> BotInfo(None, Some("report-script"), false),
      OwnBot -> BotInfo(Some(Bot), Some("grit"), false)
    )
    slack.channelNames =
      Map(Public -> "grit-contract", Private -> "grit-private", Outside -> "grit-outside")
    slack.privateChannels = Set(Private)
    slack.notIn = Set(Outside)
    slack.histories = Map(Public -> Workspace.listed)
    slack.limited = limited
    slack.down = down
    slack
  }

  protected def withSlack[A](limited: Int, down: Boolean)(body: Slack => A): A =
    body(fake(limited, down))

  protected def withCards[A](body: (Slack, () => Vector[CardShown]) => A): A = {
    val slack = fake(0, false)
    body(slack, () => slack.cards.map(a => CardShown(a.channel, a.thread, a.user)))
  }

  protected def withCommand[A](down: Boolean)(body: (Slack, Hooks^) => A): A = {
    val slack = fake(0, down)
    val asked = ResponseUrl("https://hooks.slack.com/commands/T0000000001/1/live")
    val late = ResponseUrl("https://hooks.slack.com/commands/T0000000001/2/expired")
    slack.expired = Set(late)
    body(
      slack,
      new Hooks {
        def live: ResponseUrl = asked
        def expired: ResponseUrl = late
        // The fake keeps no response type: it records an answer's url and words alone, and
        // every answer is taken to be its asker's alone, so `ephemeral` here is assumed, not
        // read. That an answer is ephemeral is pinned only by the Socket side's run of the
        // contract, which reads the response_type SocketSlack posts.
        def answered(): Vector[Answered] =
          slack.answers.map((url, text, mode) =>
            Answered(url, ephemeral = true, text, replaces = mode == Respond.Replace)
          )
      }
    )
  }
}
