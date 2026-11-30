package grit.slack.event

/** A Slack workspace's id (`T…`). */
opaque type TeamId = String

object TeamId {
  def apply(value: String): TeamId = value
  def value(id: TeamId): String = id
}

/** A conversation's id: a channel's (`C…`, `G…`) or a direct message's (`D…`). */
opaque type ChannelId = String

object ChannelId {
  def apply(value: String): ChannelId = value
  def value(id: ChannelId): String = id

  /** `raw`, trimmed, as a channel's id: `C`, or `G` for a private channel made before March
    * 2021, then capital letters and digits; `None` for anything else, a direct message's id
    * (`D…`) and a channel's `#name` included.
    */
  def read(raw: String): Option[ChannelId] =
    Some(raw.trim).filter(_.matches("[CG][A-Z0-9]+"))
}

/** A user's id (`U…`, `W…`), a person's or a bot's. */
opaque type UserId = String

object UserId {
  def apply(value: String): UserId = value
  def value(id: UserId): String = id
}

/** An app's bot id (`B…`): what its messages are sent as, an incoming webhook's included, with a
  * bot user or without one.
  */
opaque type BotId = String

object BotId {
  def apply(value: String): BotId = value
  def value(id: BotId): String = id
}

/** A message's timestamp: its id within its channel, and a thread's id is its root's. */
opaque type Ts = String

object Ts {
  def apply(value: String): Ts = value
  def value(ts: Ts): String = ts
}

/** Where the answers to a slash command or a click go (its `response_url`): Slack takes up to 5
  * there, for 30 minutes after the command or click.
  */
opaque type ResponseUrl = String

object ResponseUrl {
  def apply(value: String): ResponseUrl = value
  def value(url: ResponseUrl): String = url
}
