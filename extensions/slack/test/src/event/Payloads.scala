package grit.slack.event

/** Events API payloads in the shape Slack's docs give for `app_mention` and
  * `message.channels`, wrapped in an event callback: what a Socket Mode envelope's `payload`
  * holds. Shared by the tests of what reads them and the fake that delivers them.
  */
object Payloads {

  val Team = "T123ABC456"

  /** The workspace's address, as `auth.test` names it. */
  val Workspace = "https://acme.slack.com/"

  /** grit's bot user. */
  val Bot = "U0LAN0Z89"

  /** The bot grit's app posts as. */
  val OwnBot = "B0LAN0Z89"

  /** Another app's bot, with a bot user ([[AppUser]]). */
  val AppBot = "B0APP0001"

  /** [[AppBot]]'s bot user. */
  val AppUser = "U0APP0001"

  /** An incoming webhook's bot, with no bot user. */
  val Webhook = "B0HOOK001"

  /** A person. */
  val Ana = "U061F7AUR"

  /** The response url of [[command]]'s payloads. */
  val Hook = "https://hooks.slack.com/commands/T123ABC456/1234567890/abcdefXYZ"

  /** A slash command `name`, with `text`, asked by `user` in `channel`: the fields Slack's
    * docs give for a slash command's request, as a Socket Mode envelope's `payload` holds
    * them.
    */
  def command(
      text: String,
      name: String = "/grit",
      user: String = Ana,
      channel: String = "C123ABC456"
  ): String =
    ujson
      .Obj(
        "token" -> "XXYYZZ",
        "team_id" -> Team,
        "team_domain" -> "acme",
        "channel_id" -> channel,
        "channel_name" -> (if (channel.startsWith("D")) "directmessage" else "standup"),
        "user_id" -> user,
        "user_name" -> "ana",
        "command" -> name,
        "text" -> text,
        "api_app_id" -> "A123ABC456",
        "is_enterprise_install" -> "false",
        "response_url" -> Hook,
        "trigger_id" -> "13345224609.738474920.8088930838d88f008e0"
      )
      .render()

  /** The response url of [[click]]'s payloads. */
  val ActionHook = "https://hooks.slack.com/actions/T123ABC456/1234567890/abcdefXYZ"

  /** `user` clicking the button `actionId`, carrying `value`, on an ephemeral message grit
    * posted in a thread of `channel`: the fields Slack's docs give for a `block_actions`
    * payload, as an interactive Socket Mode envelope's `payload` holds them.
    */
  def click(
      actionId: String,
      value: String,
      user: String = Ana,
      channel: String = "C123ABC456"
  ): String =
    ujson
      .Obj(
        "type" -> "block_actions",
        "user" -> ujson.Obj(
          "id" -> user,
          "username" -> "ana",
          "name" -> "ana",
          "team_id" -> Team
        ),
        "api_app_id" -> "A123ABC456",
        "token" -> "XXYYZZ",
        "container" -> ujson.Obj(
          "type" -> "message",
          "message_ts" -> "1515449700.000200",
          "channel_id" -> channel,
          "is_ephemeral" -> true,
          "thread_ts" -> "1515449522.000016"
        ),
        "trigger_id" -> "13345224609.738474920.8088930838d88f008e0",
        "team" -> ujson.Obj("id" -> Team, "domain" -> "acme"),
        "enterprise" -> ujson.Null,
        "is_enterprise_install" -> false,
        "channel" -> ujson.Obj("id" -> channel, "name" -> "standup"),
        "state" -> ujson.Obj("values" -> ujson.Obj()),
        "response_url" -> ActionHook,
        "actions" -> ujson.Arr(
          ujson.Obj(
            "action_id" -> actionId,
            "block_id" -> "grit_ask",
            "text" -> ujson.Obj("type" -> "plain_text", "text" -> "Apply", "emoji" -> true),
            "value" -> value,
            "type" -> "button",
            "action_ts" -> "1515449710.123456"
          )
        )
      )
      .render()

  private def callback(event: ujson.Obj): String =
    ujson
      .Obj(
        "token" -> "XXYYZZ",
        "team_id" -> Team,
        "api_app_id" -> "A123ABC456",
        "event" -> event,
        "type" -> "event_callback",
        "event_id" -> "Ev123ABC456",
        "event_time" -> 1515449522
      )
      .render()

  /** A mention of grit at the top of a channel. */
  def mention(
      ts: String,
      text: String = s"<@$Bot> is it everything a river should be?",
      user: String = Ana
  ): String =
    callback(
      ujson.Obj(
        "type" -> "app_mention",
        "user" -> user,
        "text" -> text,
        "ts" -> ts,
        "channel" -> "C123ABC456",
        "event_ts" -> ts
      )
    )

  /** A mention of grit inside the thread rooted at `thread`. */
  def mentionIn(
      thread: String,
      ts: String,
      text: String = s"<@$Bot> and this?",
      user: String = Ana
  ): String =
    callback(
      ujson.Obj(
        "type" -> "app_mention",
        "user" -> user,
        "text" -> text,
        "ts" -> ts,
        "thread_ts" -> thread,
        "channel" -> "C123ABC456",
        "event_ts" -> ts
      )
    )

  /** A person's message in a public channel, in the thread rooted at `thread` when given. */
  def message(
      ts: String,
      text: String,
      thread: Option[String] = None,
      user: String = Ana,
      extra: Seq[(String, ujson.Value)] = Nil
  ): String = {
    val event = ujson.Obj(
      "type" -> "message",
      "channel" -> "C123ABC456",
      "user" -> user,
      "text" -> text,
      "ts" -> ts,
      "channel_type" -> "channel"
    )
    thread.foreach(t => event("thread_ts") = t)
    extra.foreach((k, v) => event(k) = v)
    callback(event)
  }

  /** grit's direct-message channel with [[Ana]]. */
  val AnasDm = "D0ANA00001"

  /** A person's message in their direct message with grit (`message.im`), in the thread rooted
    * at `thread` when given, by `user` of the team `userTeam` names when given.
    */
  def direct(
      ts: String,
      text: String,
      thread: Option[String] = None,
      user: String = Ana,
      userTeam: Option[String] = None,
      extra: Seq[(String, ujson.Value)] = Nil
  ): String = {
    val event = ujson.Obj(
      "type" -> "message",
      "channel" -> AnasDm,
      "user" -> user,
      "text" -> text,
      "ts" -> ts,
      "channel_type" -> "im"
    )
    thread.foreach(t => event("thread_ts") = t)
    userTeam.foreach(t => event("user_team") = t)
    extra.foreach((k, v) => event(k) = v)
    callback(event)
  }

  /** A post grit's bot made with its bot token at the top level of `channel`
    * (`chat.postMessage`, as `slack_post` makes one), as Slack delivers it: by grit's bot user,
    * with the bot's and the app's ids and no subtype; as an `app_mention` when `mention`.
    */
  def botPost(
      ts: String,
      text: String,
      mention: Boolean,
      channel: String = "C123ABC456"
  ): String = {
    val event = ujson.Obj(
      "type" -> (if (mention) "app_mention" else "message"),
      "user" -> Bot,
      "bot_id" -> OwnBot,
      "app_id" -> "A123ABC456",
      "text" -> text,
      "ts" -> ts,
      "channel" -> channel,
      "event_ts" -> ts
    )
    if (!mention) event("channel_type") = "channel"
    callback(event)
  }

  /** A message another app sent, as Slack delivers it: by its bot user [[AppUser]], with its
    * bot's and app's ids, its `bot_profile` of `team` (`chat.postMessage` with its bot token);
    * as an `app_mention` when `mention`.
    */
  def appPost(
      ts: String,
      text: String,
      mention: Boolean = false,
      team: String = Team,
      thread: Option[String] = None
  ): String = {
    val event = ujson.Obj(
      "type" -> (if (mention) "app_mention" else "message"),
      "user" -> AppUser,
      "bot_id" -> AppBot,
      "app_id" -> "A0APP0001",
      "bot_profile" -> ujson.Obj(
        "id" -> AppBot,
        "app_id" -> "A0APP0001",
        "name" -> "deploy-bot",
        "team_id" -> team
      ),
      "text" -> text,
      "ts" -> ts,
      "channel" -> "C123ABC456",
      "event_ts" -> ts
    )
    if (!mention) event("channel_type") = "channel"
    thread.foreach(t => event("thread_ts") = t)
    callback(event)
  }

  /** An incoming webhook's message, as Slack delivers one: a `bot_message` of [[Webhook]], with
    * no user and no `bot_profile`, its text and blocks.
    */
  def webhookPost(
      ts: String,
      text: String,
      blocks: Option[ujson.Value] = None,
      thread: Option[String] = None
  ): String = {
    val event = ujson.Obj(
      "type" -> "message",
      "subtype" -> "bot_message",
      "bot_id" -> Webhook,
      "text" -> text,
      "ts" -> ts,
      "channel" -> "C123ABC456",
      "channel_type" -> "channel",
      "event_ts" -> ts
    )
    thread.foreach(t => event("thread_ts") = t)
    blocks.foreach(b => event("blocks") = b)
    callback(event)
  }

  /** `user` adding `emoji` to message `ts` of `channel` (or removing it, when not `added`),
    * as Slack's docs give `reaction_added` and `reaction_removed`, the event at `at`.
    */
  def reaction(
      ts: String,
      emoji: String,
      added: Boolean = true,
      user: String = Ana,
      channel: String = "C123ABC456",
      at: String = "1515449600.000100"
  ): String =
    callback(
      ujson.Obj(
        "type" -> (if (added) "reaction_added" else "reaction_removed"),
        "user" -> user,
        "reaction" -> emoji,
        "item_user" -> Bot,
        "item" -> ujson.Obj(
          "type" -> "message",
          "channel" -> channel,
          "ts" -> ts,
          "channel_type" -> "group"
        ),
        "event_ts" -> at
      )
    )

  /** `user` joining `channel`, as Slack's docs give `member_joined_channel`: added by
    * `inviter` (blank when they joined by themselves), at `eventTs` when given (the docs name
    * none; Slack's events carry one), else at the callback's `event_time` alone.
    */
  def joined(
      user: String = Bot,
      channel: String = "C123ABC456",
      inviter: String = Ana,
      eventTs: Option[String] = Some("1515449600.000100")
  ): String = {
    val event = ujson.Obj(
      "type" -> "member_joined_channel",
      "user" -> user,
      "channel" -> channel,
      "channel_type" -> "C",
      "team" -> Team,
      "inviter" -> inviter
    )
    eventTs.foreach(ts => event("event_ts") = ts)
    callback(event)
  }

  /** `user` leaving `channel`, as Slack's docs give `member_left_channel`. */
  def memberLeft(user: String = Bot, channel: String = "C123ABC456"): String =
    callback(
      ujson.Obj(
        "type" -> "member_left_channel",
        "user" -> user,
        "channel" -> channel,
        "channel_type" -> "C",
        "team" -> Team,
        "event_ts" -> "1515449700.000200"
      )
    )

  /** grit's bot leaving, or removed from, `channel`, as Slack's docs give `kind`
    * (`channel_left`, `group_left`): the channel alone, at the callback's `event_time`.
    */
  def botLeft(kind: String = "channel_left", channel: String = "C123ABC456"): String =
    callback(ujson.Obj("type" -> kind, "channel" -> channel))

  /** Slack telling grit that `user` changed, as its docs give `user_change`: the user object,
    * here deactivated, with their team's id when `team` is given.
    */
  def userChange(user: String = Ana, team: Option[String] = Some(Team)): String = {
    val changed = ujson.Obj("id" -> user, "name" -> "ana", "deleted" -> true)
    team.foreach(t => changed("team_id") = t)
    callback(
      ujson.Obj(
        "type" -> "user_change",
        "user" -> changed,
        "cache_ts" -> 1515449522,
        "event_ts" -> "1515449522.000100"
      )
    )
  }

  /** `user` adding `emoji` to a file, as Slack's docs give a `reaction_added` on one. */
  def fileReaction(emoji: String, user: String = Ana): String =
    callback(
      ujson.Obj(
        "type" -> "reaction_added",
        "user" -> user,
        "reaction" -> emoji,
        "item" -> ujson.Obj("type" -> "file", "file" -> "F123ABC456"),
        "event_ts" -> "1515449600.000100"
      )
    )
}
