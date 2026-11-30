package grit.slack.event

import java.time.Instant

import grit.core.id.{ToolCallId, WorkflowId}
import grit.core.store.Payload

/** What Slack told grit, as grit acts on it. */
enum Event {

  /** A message `ts` in `channel` of `team`, the workspace grit's app is installed in, in the
    * thread rooted at `thread` (its own `ts` when it is in none), by `writer`, a person or an
    * app, of their own team `author` (another workspace's in a channel shared with it), with
    * `text` as Slack
    * sent it (mrkdwn escapes and `<@U…>` mentions, [[grit.slack.text.Incoming]]), then each
    * file it shares as [[grit.core.store.Payload.attached]] names it, a space between;
    * `mentions` when Slack sent it as a mention of grit or its text names grit (not when its
    * blocks alone do); said `at`, the time its `ts` names; `blocks`, the
    * message's `blocks`, `attachments` and `files` as Slack sent them, in one object, when it
    * has blocks or attachments ([[grit.slack.text.Incoming.message]] reads it).
    */
  case Said(
      team: TeamId,
      author: TeamId,
      channel: ChannelId,
      ts: Ts,
      thread: Ts,
      writer: Writer,
      text: String,
      mentions: Boolean,
      at: Instant,
      blocks: Option[ujson.Value] = None
  )

  /** A direct message to grit (`channel_type` `im`): `ts` in the direct-message channel
    * `channel` of `team`, in the thread rooted at `thread` (its own `ts` when in none), by
    * `writer` of their own team `author`, as in [[Said]], with `text`
    * as Slack sent it, said `at`, and `blocks` as in [[Said]]. Always addressed to grit.
    */
  case Told(
      team: TeamId,
      author: TeamId,
      channel: ChannelId,
      ts: Ts,
      thread: Ts,
      writer: Writer,
      text: String,
      at: Instant,
      blocks: Option[ujson.Value] = None
  )

  /** `user`, anyone's (grit's bot included), `added` the reaction `emoji` to message `ts` of
    * `channel` in `team`, or removed it when not: `emoji` as Slack names it, without colons,
    * a skin tone after `::` (`+1::skin-tone-2`); `at`, the time the event's `event_ts` names.
    */
  case Reacted(
      team: TeamId,
      channel: ChannelId,
      ts: Ts,
      user: UserId,
      emoji: String,
      added: Boolean,
      at: Instant
  )

  /** Slack says something about `user` of `team`, the team they are of, changed: their
    * profile, their standing, or their account deactivated (`user_change`). What changed is not
    * read from the event: Slack is asked again.
    */
  case UserChanged(team: TeamId, user: UserId)

  /** grit's bot joined `channel` of `team` at `at`, added by `inviter` (`None` when Slack names
    * none: it joined by itself, was added by default, or the channel was made private).
    */
  case Joined(team: TeamId, channel: ChannelId, inviter: Option[UserId], at: Instant)

  /** grit's bot left `channel` of `team`, or was removed from it, at `at`. */
  case Left(team: TeamId, channel: ChannelId, at: Instant)

  /** Something grit does not act on, and why: grit's own message, an edit or another change to a message, a message outside a channel or a direct message with
    * grit (a group direct message included), a reaction to anything but a message, an event of
    * another type.
    */
  case Ignored(why: String)
}

/** A message as a channel's history lists it, before grit reads it ([[Events.listed]]): its
  * `ts`, the thread it is in (`None` when it is in none), who wrote it (`None` for a message
  * naming neither a user nor a bot, as Slack's own are), its `subtype`, its text as Slack sent
  * it, its blocks, attachments and files as [[Events.held]] reads them, and the team its author
  * is of, as [[Events.authorTeam]] reads it.
  */
final case class Listed(
    ts: Ts,
    thread: Option[Ts],
    writer: Option[Writer],
    subtype: Option[String],
    text: String,
    blocks: Option[ujson.Value] = None,
    team: Option[TeamId] = None
)

object Events {

  /** `m`, listed in `channel` of `team`, read by [[read]]'s rules for a `message` event in a
    * channel, grit being `own`, its author of the team it names, else of `team`; why not, as
    * [[read]] says.
    */
  def listed(m: Listed, team: TeamId, channel: ChannelId, own: Own): Either[String, Event] = {
    // The live event this listing would have been, so both are read by one set of rules.
    val event = ujson.Obj(
      "type" -> "message",
      "channel" -> ChannelId.value(channel),
      "channel_type" -> "channel",
      "ts" -> Ts.value(m.ts),
      "text" -> m.text
    )
    m.thread.foreach(t => event("thread_ts") = Ts.value(t))
    m.writer.flatMap(_.asUser).foreach(u => event("user") = UserId.value(u))
    m.writer.foreach {
      case Writer.App(b, _) => event("bot_id") = BotId.value(b)
      case Writer.Person(_) => ()
    }
    m.subtype.foreach(st => event("subtype") = st)
    m.team.foreach(t => event("team") = TeamId.value(t))
    m.blocks.flatMap(_.objOpt).foreach(_.foreach((k, v) => event(k) = v))
    said(event, team, own)
  }

  /** Who wrote `message` (a message's JSON, live or listed): an app when it has a `bot_id`, by
    * its bot user, its `user` else its `bot_profile`'s; else the person its `user` names; `None`
    * when it names neither.
    */
  def writer(message: ujson.Value): Option[Writer] = {
    val profile = message.objOpt.flatMap(_.get("bot_profile"))
    (str(message, "bot_id").filter(_.nonEmpty), str(message, "user")) match {
      case (Some(b), user) =>
        Some(Writer.App(BotId(b), user.orElse(profile.flatMap(str(_, "user_id"))).map(UserId(_))))
      case (None, Some(u)) => Some(Writer.Person(UserId(u)))
      case (None, None) => None
    }
  }

  /** The team `message`'s author (a message's JSON, live or listed) is of: its `user_team`,
    * else (an app's) its `bot_profile`'s `team_id`, else its `team`; `None` when it names none.
    */
  def authorTeam(message: ujson.Value): Option[TeamId] =
    str(message, "user_team")
      .orElse(message.objOpt.flatMap(_.get("bot_profile")).flatMap(str(_, "team_id")))
      .orElse(str(message, "team"))
      .filter(_.nonEmpty)
      .map(TeamId(_))

  /** What of `message` (a message's JSON) grit reads besides its text: its `blocks`,
    * `attachments` and `files`, those it has, in one object; `None` when it has none.
    */
  def held(message: ujson.Value): Option[ujson.Obj] = {
    val kept = message.objOpt.toVector.flatMap(o =>
      Vector("blocks", "attachments", "files").flatMap(k => o.get(k).map(k -> _))
    )
    Option.when(kept.nonEmpty)(ujson.Obj.from(kept))
  }

  /** The event an Events API payload (a Socket Mode envelope's `payload`) carries, grit being
    * `own`: `app_mention` and `message` events as [[Event.Said]] (a `message` in a channel,
    * public or private, new or broadcast from a thread, sharing a file, or an app's), a
    * `message` in a direct message with grit (`im`) as [[Event.Told]], one in a group direct
    * message (`mpim`) [[Event.Ignored]], and grit's own [[Event.Ignored]], by its bot user or its
    * bot. A message with a `bot_id` is an app's, its bot user its `user`, else its
    * `bot_profile`'s `user_id`, when either is given; one with none, its `user`'s.
    * `reaction_added` and `reaction_removed` on a message as [[Event.Reacted]], `user_change`
    * as [[Event.UserChanged]], grit's bot joining or leaving a channel as [[Event.Joined]] or
    * [[Event.Left]] (another member's [[Event.Ignored]]), everything else [[Event.Ignored]]. A
    * message's author is of the team [[authorTeam]] reads, else of the callback's `team_id`,
    * the workspace grit's app is installed in. Why not, when it is not an event callback, or an event grit
    * reads lacks a field it needs (a message, both `user` and `bot_id`), has a ts or event_ts
    * that names no time, or is a join or leave with neither an event_ts nor the callback's
    * event_time.
    */
  def read(payload: String, own: Own): Either[String, Event] =
    scala.util
      .Try(ujson.read(payload))
      .toEither
      .left
      .map(e => s"not JSON: ${e.getMessage}")
      .flatMap { outer =>
        str(outer, "type") match {
          case Some("event_callback") =>
            for {
              team <- str(outer, "team_id").toRight("an event callback without team_id")
              event <- outer.obj.get("event").toRight("an event callback without an event")
              read <- membership(event, outer, TeamId(team), own.user)
                .getOrElse(said(event, TeamId(team), own))
            } yield read
          case other => Left(s"not an event callback: ${other.getOrElse("no type")}")
        }
      }

  /** The slash command a Socket Mode envelope's `payload` carries, as Slack's form fields:
    * `command`, `text` (none is no words), `team_id`, `channel_id`, `user_id` and
    * `response_url`. Why not, naming the first field it lacks, or when it is not JSON.
    */
  def command(payload: String): Either[String, Commanded] =
    scala.util
      .Try(ujson.read(payload))
      .toEither
      .left
      .map(e => s"not JSON: ${e.getMessage}")
      .flatMap { p =>
        def field(name: String): Either[String, String] =
          str(p, name).toRight(s"a slash command without $name")
        for {
          command <- field("command")
          team <- field("team_id")
          channel <- field("channel_id")
          user <- field("user_id")
          url <- field("response_url")
        } yield Commanded(
          TeamId(team),
          ChannelId(channel),
          UserId(user),
          command,
          str(p, "text").getOrElse(""),
          ResponseUrl(url)
        )
      }

  /** The `channel_type`s of a `message` in a channel: a public one, and a private one. Any
    * other kind (`im`, `mpim`, `app_home`, one Slack adds later) is not a channel's.
    */
  private val Channels = Set("channel", "group")

  /** The subtypes of a `message` that are someone saying something new: a person, or an app
    * (`bot_message`, as an incoming webhook's is).
    */
  private val Spoken = Set("thread_broadcast", "file_share", "bot_message")

  private def said(event: ujson.Value, team: TeamId, own: Own): Either[String, Event] =
    str(event, "type") match {
      case Some("app_mention") => message(event, team, own, mention = true)
      case Some(kind @ ("reaction_added" | "reaction_removed")) => reaction(event, team, kind)
      case Some("user_change") => userChanged(event, team)
      case Some("message") =>
        (str(event, "subtype"), str(event, "channel_type")) match {
          case (Some(sub), _) if !Spoken.contains(sub) =>
            Right(Event.Ignored(s"a message's $sub"))
          case (_, Some("im")) =>
            message(event, team, own, mention = false).map {
              case m: Event.Said =>
                Event.Told(
                  m.team,
                  m.author,
                  m.channel,
                  m.ts,
                  m.thread,
                  m.writer,
                  m.text,
                  m.at,
                  m.blocks
                )
              case other => other
            }
          case (_, Some("mpim")) => Right(Event.Ignored("a group direct message is not heard"))
          case (_, Some(kind)) if !Channels.contains(kind) =>
            Right(Event.Ignored(s"a message outside a channel ($kind)"))
          case _ => message(event, team, own, mention = false)
        }
      case other => Right(Event.Ignored(s"an event of type ${other.getOrElse("none")}"))
    }

  private def message(
      event: ujson.Value,
      team: TeamId,
      own: Own,
      mention: Boolean
  ): Either[String, Event] = {
    val (article, kind) = if (mention) ("an", "app_mention") else ("a", "message")
    def field(name: String): Either[String, String] =
      str(event, name).toRight(s"$article $kind event without $name")
    for {
      writer <- writer(event).toRight(s"$article $kind event without user or bot_id")
      channel <- field("channel")
      ts <- field("ts")
      at <- time(ts).toRight(s"$article $kind event whose ts names no time: $ts")
      typed <- field("text")
      // Each file shared with it is named after its words, so a file alone is not a blank.
      text = (typed +: files(event)).filter(_.nonEmpty).mkString(" ")
      kept = held(event)
    } yield
      if (own.wrote(writer)) Event.Ignored("grit's own message")
      else
        Event.Said(
          team,
          authorTeam(event).getOrElse(team),
          ChannelId(channel),
          Ts(ts),
          Ts(str(event, "thread_ts").getOrElse(ts)),
          writer,
          text,
          mention || text.contains(s"<@${UserId.value(own.user)}>"),
          at,
          kept.filter(_.value.keysIterator.exists(_ != "files"))
        )
  }

  /** Each file `message` (a message's JSON) shares, named as [[Payload.attached]] names it,
    * after its `name`, else its `title`.
    */
  private[slack] def files(message: ujson.Value): Vector[String] =
    message.objOpt
      .flatMap(_.get("files"))
      .flatMap(_.arrOpt)
      .toVector
      .flatten
      .flatMap(f => str(f, "name").orElse(str(f, "title")))
      .map(Payload.attached)

  /** A change to who is in a channel, `event` of the callback `outer`, read when it is one:
    * grit's bot's `member_joined_channel` as [[Event.Joined]] (its `inviter`, blank as none),
    * its `member_left_channel`, and `channel_left` and `group_left` (sent for the bot alone),
    * as [[Event.Left]], each at its `event_ts`, else the callback's `event_time`; another
    * member's join or leave [[Event.Ignored]]. `None` for any other event.
    */
  private def membership(
      event: ujson.Value,
      outer: ujson.Value,
      team: TeamId,
      bot: UserId
  ): Option[Either[String, Event]] = {
    def at(kind: String): Either[String, Instant] =
      str(event, "event_ts")
        .flatMap(time)
        .orElse(
          outer.objOpt
            .flatMap(_.get("event_time"))
            .flatMap(_.numOpt)
            .map(s => Instant.ofEpochSecond(s.toLong))
        )
        .toRight(s"a $kind event with no time")
    def channel(kind: String): Either[String, ChannelId] =
      str(event, "channel").map(ChannelId(_)).toRight(s"a $kind event without channel")
    def ours(kind: String): Either[String, Boolean] =
      str(event, "user").map(u => UserId(u) == bot).toRight(s"a $kind event without user")
    def joined(kind: String): Either[String, Event] =
      ours(kind).flatMap { mine =>
        if (!mine) Right(Event.Ignored("another member joined a channel"))
        else
          for {
            c <- channel(kind)
            when <- at(kind)
          } yield Event.Joined(
            team,
            c,
            str(event, "inviter").filter(_.nonEmpty).map(UserId(_)),
            when
          )
      }
    def left(kind: String, mine: Either[String, Boolean]): Either[String, Event] =
      mine.flatMap { ours =>
        if (!ours) Right(Event.Ignored("another member left a channel"))
        else channel(kind).flatMap(c => at(kind).map(when => Event.Left(team, c, when)))
      }
    str(event, "type") match {
      case Some(kind @ "member_joined_channel") => Some(joined(kind))
      case Some(kind @ "member_left_channel") => Some(left(kind, ours(kind)))
      // Sent for grit's bot alone, naming no user.
      case Some(kind @ ("channel_left" | "group_left")) => Some(left(kind, Right(true)))
      case _ => None
    }
  }

  /** A `reaction_added` or `reaction_removed` event, `kind`, as [[Event.Reacted]] when its item
    * is a message.
    */
  private def reaction(event: ujson.Value, team: TeamId, kind: String): Either[String, Event] = {
    val item = event.objOpt.flatMap(_.get("item"))
    def field(from: Option[ujson.Value], name: String): Either[String, String] =
      from.flatMap(str(_, name)).toRight(s"a $kind event without $name")
    item.flatMap(str(_, "type")) match {
      case Some("message") =>
        for {
          user <- field(Some(event), "user")
          emoji <- field(Some(event), "reaction")
          channel <- field(item, "channel")
          ts <- field(item, "ts")
          stamp <- field(Some(event), "event_ts")
          at <- time(stamp).toRight(s"a $kind event whose event_ts names no time: $stamp")
        } yield Event.Reacted(
          team,
          ChannelId(channel),
          Ts(ts),
          UserId(user),
          emoji,
          kind == "reaction_added",
          at
        )
      case other => Right(Event.Ignored(s"a reaction to a ${other.getOrElse("nothing")}"))
    }
  }

  /** A `user_change` event as [[Event.UserChanged]], the user of the team their `team_id`
    * names, else of `team`.
    */
  private def userChanged(event: ujson.Value, team: TeamId): Either[String, Event] = {
    val user = event.objOpt.flatMap(_.get("user"))
    user
      .flatMap(str(_, "id"))
      .toRight("a user_change event without user.id")
      .map(id =>
        Event.UserChanged(user.flatMap(str(_, "team_id")).fold(team)(TeamId(_)), UserId(id))
      )
  }

  /** The time a ts names: seconds since the epoch, a point, then up to nine digits of the
    * second.
    */
  private[slack] def time(ts: String): Option[Instant] = ts match {
    case Stamp(seconds, fraction) =>
      seconds.toLongOption.map(s =>
        Instant.ofEpochSecond(s, Option(fraction).fold(0L)(f => (f + "000000000").take(9).toLong))
      )
    case _ => None
  }

  /** The click on an ask's card an interactive Socket Mode envelope's `payload` carries: a
    * `block_actions` payload whose one action is one of the card's buttons
    * ([[Clicked.Button]]), its value as [[Clicked.value]] wrote it, with its `user`'s `id` and
    * `team_id` and its `response_url`. Why not, for any other payload (another interaction, an
    * action not a card's, a value not read), or when it is not JSON.
    */
  def clicked(payload: String): Either[String, Clicked] =
    scala.util
      .Try(ujson.read(payload))
      .toEither
      .left
      .map(e => s"not JSON: ${e.getMessage}")
      .flatMap { p =>
        for {
          _ <- str(p, "type").filter(_ == "block_actions").toRight("not a block action")
          user <- p.obj.get("user").toRight("a block action without a user")
          id <- str(user, "id").toRight("a block action without its user's id")
          team <- str(user, "team_id").toRight("a block action without its user's team_id")
          url <- str(p, "response_url").toRight("a block action without response_url")
          action <- p.obj
            .get("actions")
            .flatMap(_.arrOpt)
            .collect { case a if a.size == 1 => a(0) }
            .toRight("a block action without exactly one action")
          button <- str(action, "action_id")
            .flatMap(id => Clicked.Button.values.find(_.actionId == id))
            .toRight("an action that is not a card's button")
          value <- str(action, "value")
            .flatMap(v => scala.util.Try(ujson.read(v)).toOption)
            .toRight("a button whose value is not JSON")
          workflow <- str(value, "workflow").toRight("a button's value without its workflow")
          call <- str(value, "call").toRight("a button's value without its call")
        } yield Clicked(
          TeamId(team),
          UserId(id),
          WorkflowId(workflow),
          ToolCallId(call),
          button,
          ResponseUrl(url)
        )
      }

  private val Stamp = "([0-9]{1,18})(?:\\.([0-9]{1,9}))?".r

  private def str(v: ujson.Value, key: String): Option[String] =
    v.objOpt.flatMap(_.get(key)).flatMap(_.strOpt)
}
