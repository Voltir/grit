package grit.slack.event

/** Who wrote a message, as Slack says: a person, or an app by its bot and, when it has one, its
  * bot user.
  */
enum Writer {
  case Person(user: UserId)
  case App(bot: BotId, user: Option[UserId])

  /** The user it wrote as: a person, or an app's bot user; `None` for an app with none. */
  def asUser: Option[UserId] = this match {
    case Person(u) => Some(u)
    case App(_, u) => u
  }
}

/** grit itself in its workspace: its bot user, and the bot its app posts as (`auth.test`'s
  * `user_id` and `bot_id`). A message written as either is grit's own.
  */
final case class Own(user: UserId, bot: BotId) {

  /** Whether `writer` is grit itself. */
  def wrote(writer: Writer): Boolean = writer match {
    case Writer.Person(u) => u == user
    case Writer.App(b, u) => b == bot || u.contains(user)
  }
}
