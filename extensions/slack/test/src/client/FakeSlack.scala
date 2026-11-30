package grit.slack.client

import java.time.{Instant, ZoneId}

import scala.concurrent.duration.Duration

import grit.core.id.Href
import grit.core.identity.Standing
import grit.slack.event.{
  BotId,
  ChannelId,
  Event,
  Events,
  Listed,
  Payloads,
  ResponseUrl,
  TeamId,
  Ts,
  UserId,
  Writer
}
import grit.slack.text.Post

/** A [[Slack]] for tests, keeping what [[Slack]] says in memory and held to it by
  * [[SlackContract]]: the handlers `listen` was given ([[deliver]] hands an event's payload
  * to one, as Socket Mode would, and says whether it was acknowledged; [[command]] a slash
  * command's to the other), what each command was answered ([[answers]]), the cards shown
  * ([[cards]]), the posts made, each with its tag,
  * and grit's reactions. Every post is made at a ts a microsecond after the latest it knows.
  * A message it knows is one listed, posted, or delivered as a person's message; a thread it
  * knows is one such message begins. Its people are user ids with no team of their own: each
  * named in [[names]] is a full member of grit's team unless [[standings]] says otherwise, and
  * outside in any other, so a test that wants a guest says so.
  */
final class FakeSlack extends Slack {

  final case class Posted(channel: ChannelId, thread: Ts, post: Post, tag: Tag, ts: Ts)

  // Written by a call the test or its edge makes and waits on; the closures are read only by the
  // test's own deliver and command, and the posts are immutable values replaced whole.
  @caps.unsafe.untrackedCaptures
  var handler: Option[String -> Boolean] = None

  @caps.unsafe.untrackedCaptures
  var commander: Option[String -> Unit] = None

  @caps.unsafe.untrackedCaptures
  var clicker: Option[String -> Unit] = None

  @caps.unsafe.untrackedCaptures
  var posts = Vector.empty[Posted]

  /** Every post and card, in the order made. */
  // Replaced whole by the fake's own calls, on the test's one thread; nothing else holds it.
  @caps.unsafe.untrackedCaptures
  var made = Vector.empty[Posted | Asked]

  /** grit's reactions now, by message. */
  @caps.unsafe.untrackedCaptures
  var reactions = Set.empty[(ChannelId, Ts, String)]

  /** Who grit is. */
  @caps.unsafe.untrackedCaptures
  var me = FakeSlack.Me

  /** The people in the workspace, each with the name they show in Slack, if any; anyone else
    * is no such user.
    */
  @caps.unsafe.untrackedCaptures
  var names: Map[UserId, Option[String]] = Map(UserId(Payloads.Ana) -> Some("Ana Lima"))

  /** What Slack says of each person in [[names]] in grit's team, a full member with no address
    * when unsaid; in any other team each is outside.
    */
  @caps.unsafe.untrackedCaptures
  var standings: Map[UserId, Standing] = Map.empty

  /** The zone Slack places each person in [[names]] in; none when unsaid. */
  @caps.unsafe.untrackedCaptures
  var zones: Map[UserId, ZoneId] = Map.empty

  /** When set, `member`, `members` and `bot` fail so, and nothing else does. */
  @caps.unsafe.untrackedCaptures
  var unasked: Option[SlackError] = None

  /** Whom `member` was asked about, in order. */
  @caps.unsafe.untrackedCaptures
  var asked = Vector.empty[UserId]

  /** How many times `members` was called. */
  @caps.unsafe.untrackedCaptures
  var listings = 0

  /** The channels there are, each with the name it shows in Slack; any other does not exist. */
  @caps.unsafe.untrackedCaptures
  var channelNames = Map(ChannelId("C123ABC456") -> "standup")

  /** The channels Slack cannot be asked about. */
  @caps.unsafe.untrackedCaptures
  var unreachable = Set.empty[ChannelId]

  /** The threads whose root Slack cannot be asked for. */
  @caps.unsafe.untrackedCaptures
  var rootless = Set.empty[Ts]

  /** The channels there are ([[channelNames]]) that are private. */
  @caps.unsafe.untrackedCaptures
  var privateChannels = Set.empty[ChannelId]

  /** The conversations there are that are not channels: direct messages, group ones. */
  @caps.unsafe.untrackedCaptures
  var directs = Set.empty[ChannelId]

  /** The channels grit's bot is not a member of. */
  @caps.unsafe.untrackedCaptures
  var notIn = Set.empty[ChannelId]

  /** Each channel's messages as Slack lists them, in any order, a message possibly more than
    * once (in the channel's history and in its thread's replies).
    */
  @caps.unsafe.untrackedCaptures
  var histories: Map[ChannelId, Vector[Listed]] = Map.empty

  /** How many of the next Web API requests are answered rate-limited, 0 s to wait. Counted
    * across calls; `history` waits out up to [[SocketSlack.Retries]] in a row, each spending
    * one, as [[SocketSlack]] does.
    */
  @caps.unsafe.untrackedCaptures
  var limited = 0

  /** When set, every call but `listen` fails as Slack being unreachable would. */
  @caps.unsafe.untrackedCaptures
  var down = false

  /** The messages delivered as a person's message, in a channel or a direct message: their
    * own ts, and their thread's.
    */
  @caps.unsafe.untrackedCaptures
  var delivered = Set.empty[(ChannelId, Ts)]

  /** Whether it was closed. */
  @caps.unsafe.untrackedCaptures
  var closed = false

  def close(): Unit = closed = true

  /** Hands `payload` to the listening handler; whether it was acknowledged. */
  def deliver(payload: String): Boolean = {
    Events.read(payload, me.own) match {
      case Right(said: Event.Said) =>
        delivered = delivered + ((said.channel, said.ts)) + ((said.channel, said.thread))
      case Right(told: Event.Told) =>
        delivered = delivered + ((told.channel, told.ts)) + ((told.channel, told.thread))
      case _ => ()
    }
    handler.exists(_(payload))
  }

  /** Whether `ts` is a message in `channel` it knows. */
  private def knows(channel: ChannelId, ts: Ts): Boolean =
    histories.getOrElse(channel, Vector.empty).exists(l => l.ts == ts || l.thread.contains(ts)) ||
      posts.exists(p => p.channel == channel && (p.ts == ts || p.thread == ts)) ||
      delivered.contains((channel, ts))

  /** `body`, as one Web API request is answered. */
  private def request[A](body: => Either[SlackError, A]): Either[SlackError, A] =
    if (down) Left(SlackError.Unreachable("down"))
    else if (limited > 0) {
      limited -= 1
      Left(SlackError.Limited(Duration.Zero))
    } else body

  def self(): Either[SlackError, Self] = request(Right(me))

  def listen[C^](
      events: String ->{C} Boolean,
      commands: String ->{C} Unit,
      clicks: String ->{C} Unit
  ): Either[SlackError, Unit] = {
    // Kept past the call, as Socket Mode keeps its listeners: the test that made this fake
    // is the only caller of deliver, command and click, and it outlives neither the handlers
    // nor the fake.
    handler = Some(caps.unsafe.unsafeAssumePure(events))
    // Likewise: the commander is read only by command, on the test's own thread.
    commander = Some(caps.unsafe.unsafeAssumePure(commands))
    // Likewise: the clicker is read only by click, on the test's own thread.
    clicker = Some(caps.unsafe.unsafeAssumePure(clicks))
    Right(())
  }

  /** Hands the click `payload` to the listening handler, as Socket Mode would once it has
    * acknowledged it; whether there was one.
    */
  def click(payload: String): Boolean = clicker.fold(false) { handle =>
    handle(payload)
    true
  }

  /** Hands the slash command `payload` to the listening handler, as Socket Mode would once it
    * has acknowledged it; whether there was one.
    */
  def command(payload: String): Boolean = commander.fold(false) { handle =>
    handle(payload)
    true
  }

  def post(channel: ChannelId, thread: Ts, post: Post, tag: Tag): Either[SlackError, Ts] =
    request {
      if (notIn.contains(channel)) Left(SlackError.Refused("not_in_channel"))
      else {
        val ts = next()
        val p = Posted(channel, thread, post, tag, ts)
        posts = posts :+ p
        made = made :+ p
        Right(ts)
      }
    }

  /** A card [[ask]] showed `user` alone, in `thread` of `channel`. */
  final case class Asked(channel: ChannelId, thread: Ts, user: UserId, card: Card)

  /** Every card shown, oldest first. */
  // Replaced whole by the fake's own calls, on the test's one thread; nothing else holds it.
  @caps.unsafe.untrackedCaptures
  var cards = Vector.empty[Asked]

  /** Refused as Slack refuses a card for someone not in the channel, in a channel grit's bot is
    * not in.
    */
  def ask(channel: ChannelId, thread: Ts, user: UserId, card: Card): Either[SlackError, Unit] =
    request {
      if (notIn.contains(channel)) Left(SlackError.Refused("channel_not_found"))
      else {
        val a = Asked(channel, thread, user, card)
        cards = cards :+ a
        made = made :+ a
        Right(())
      }
    }

  /** Kept as a post whose thread is its own ts, as Slack lists a message no one replied to. */
  def postTopLevel(channel: ChannelId, post: Post, tag: Tag): Either[SlackError, Ts] =
    request {
      if (notIn.contains(channel)) Left(SlackError.Refused("not_in_channel"))
      else {
        val ts = next()
        val p = Posted(channel, ts, post, tag, ts)
        posts = posts :+ p
        made = made :+ p
        Right(ts)
      }
    }

  /** A microsecond after the latest ts it knows. */
  private def next(): Ts = {
    val known = histories.values.flatten.map(_.ts) ++ posts.map(_.ts) ++ delivered.map(_._2)
    val latest = known.flatMap(ts => scala.util.Try(BigDecimal(Ts.value(ts))).toOption).maxOption
    Ts((latest.getOrElse(BigDecimal(0)) + FakeSlack.Micro).setScale(6).toString)
  }

  /** Over its own posts at the top level, those whose thread is their own ts. */
  def taggedAtTop(channel: ChannelId, after: Ts, tag: Tag): Either[SlackError, Vector[Ts]] =
    request {
      def at(ts: Ts) = scala.util.Try(BigDecimal(Ts.value(ts))).getOrElse(BigDecimal(0))
      Right(
        posts
          .filter(p => p.channel == channel && p.thread == p.ts && at(p.ts) > at(after))
          .takeRight(Slack.Scanned)
          .filter(_.tag == tag)
          .map(_.ts)
      )
    }

  def tagged(channel: ChannelId, thread: Ts, tag: Tag): Either[SlackError, Vector[Ts]] =
    request {
      if (!knows(channel, thread)) Left(SlackError.Refused("thread_not_found"))
      else
        Right(
          posts.filter(p => p.channel == channel && p.thread == thread && p.tag == tag).map(_.ts)
        )
    }

  /** A post of grit's whose ts is `thread`, as grit's bot's, its blocks and plain text as
    * posted, with its tag; else a listed message whose ts it is, with no tag.
    */
  def root(channel: ChannelId, thread: Ts): Either[SlackError, Option[(Listed, Option[Tag])]] =
    request {
      if (rootless.contains(thread)) Left(SlackError.Unreachable("gone"))
      else {
        val posted = posts
          .find(p => p.channel == channel && p.ts == thread)
          .map(p =>
            (
              Listed(
                p.ts,
                None,
                Some(Writer.App(me.app, Some(me.bot))),
                None,
                p.post.fallback,
                Some(ujson.Obj("blocks" -> p.post.blocks))
              ),
              Some(p.tag)
            )
          )
        val listed = histories
          .getOrElse(channel, Vector.empty)
          .find(_.ts == thread)
          .map(_ -> None)
        Right(posted.orElse(listed))
      }
    }

  /** The workspace's Slack domain, which a permalink names. */
  // Replaced whole by the fake's own calls, on the test's one thread; nothing else holds it.
  @caps.unsafe.untrackedCaptures
  var domain = "fake"

  /** A message it knows, linked as Slack links one: its channel's archive, then `p` and its ts
    * without the point.
    */
  def permalink(channel: ChannelId, ts: Ts): Either[SlackError, String] =
    request {
      if (!knows(channel, ts)) Left(SlackError.MessageGone)
      else
        Right(
          s"https://$domain.slack.com/archives/${ChannelId.value(channel)}/p${Ts.value(ts).filter(_ != '.')}"
        )
    }

  def react(channel: ChannelId, ts: Ts, emoji: String): Either[SlackError, Unit] =
    request {
      if (!knows(channel, ts)) Left(SlackError.MessageGone)
      else {
        reactions = reactions + ((channel, ts, emoji))
        Right(())
      }
    }

  def unreact(channel: ChannelId, ts: Ts, emoji: String): Either[SlackError, Unit] =
    request {
      reactions = reactions - ((channel, ts, emoji))
      Right(())
    }

  def member(team: TeamId, user: UserId): Either[SlackError, Member] =
    request {
      unasked.toLeft {
        asked = asked :+ user
        known(team, user)
      }
    }

  def members(team: TeamId): Either[SlackError, Map[UserId, Member]] =
    patient(SocketSlack.Retries).flatMap { _ =>
      unasked.toLeft {
        listings += 1
        names.map((u, _) => u -> known(team, u))
      }
    }

  def bot(bot: BotId): Either[SlackError, BotInfo] =
    request {
      unasked.toLeft(()).flatMap { _ =>
        botsAsked = botsAsked :+ bot
        bots.get(bot).toRight(SlackError.Refused("bot_not_found"))
      }
    }

  /** Which bots `bot` was asked about, in order. */
  // Replaced whole by the fake's own calls, on the test's one thread; nothing else holds it.
  @caps.unsafe.untrackedCaptures
  var botsAsked = Vector.empty[BotId]

  /** The apps' bots in the workspace, as `bots.info` reads each; any other is no such bot. */
  // Set by the test before the calls it makes, on its one thread; read by bot there.
  @caps.unsafe.untrackedCaptures
  var bots: Map[BotId, BotInfo] = Map.empty

  /** `user` as [[member]] reads them in `team`. */
  private def known(team: TeamId, user: UserId): Member =
    names.get(user).fold(Member(None, Standing.Outside, None)) { name =>
      Member(
        name,
        if (team == me.team) standings.getOrElse(user, Standing.Full(None)) else Standing.Outside,
        zones.get(user)
      )
    }

  /** One request, a rate limit waited out up to `left` times in a row, as [[SocketSlack]]
    * waits out a listing's.
    */
  @scala.annotation.tailrec
  private def patient(left: Int): Either[SlackError, Unit] = request(Right(())) match {
    case Left(SlackError.Limited(_)) if left > 0 => patient(left - 1)
    case other => other
  }

  def history(channel: ChannelId, since: Instant): Either[SlackError, Vector[Listed]] = {
    val from = BigDecimal(SocketSlack.oldest(since))
    def at(ts: Ts): BigDecimal = BigDecimal(Ts.value(ts))
    patient(SocketSlack.Retries).flatMap { _ =>
      if (unreachable.contains(channel)) Left(SlackError.Unreachable("gone"))
      else if (notIn.contains(channel)) Left(SlackError.Refused("not_in_channel"))
      else
        Right(
          histories
            .getOrElse(channel, Vector.empty)
            .filter { m =>
              val root = m.thread.getOrElse(m.ts)
              at(m.ts) >= from &&
              (at(root) >= from || m.subtype.contains("thread_broadcast"))
            }
            .distinctBy(_.ts)
            .sortBy(m => at(m.ts))
        )
    }
  }

  /** Every answer taken at a response url, oldest first: its url, the words and how. */
  // Replaced whole by the fake's own calls, on the test's one thread; nothing else holds it.
  @caps.unsafe.untrackedCaptures
  var answers = Vector.empty[(ResponseUrl, String, Respond)]

  /** What each slash command or click was answered with a new message, oldest first: its url
    * and the words.
    */
  def responses: Vector[(ResponseUrl, String)] =
    answers.collect { case (url, text, Respond.Reply) => (url, text) }

  /** What each card clicked was replaced with, oldest first: its url and the words. */
  def replaced: Vector[(ResponseUrl, String)] =
    answers.collect { case (url, text, Respond.Replace) => (url, text) }

  /** The response urls of commands asked more than 30 minutes ago. */
  // Set by the test before the call it makes, on its one thread; read by respond there.
  @caps.unsafe.untrackedCaptures
  var expired = Set.empty[ResponseUrl]

  def respond(url: ResponseUrl, text: String, mode: Respond): Either[SlackError, Unit] =
    request {
      if (expired.contains(url)) Left(SlackError.Refused("expired_url"))
      else {
        answers = answers :+ (url, text, mode)
        Right(())
      }
    }

  def channelName(channel: ChannelId): Either[SlackError, Option[String]] =
    request {
      if (unreachable.contains(channel)) Left(SlackError.Unreachable("gone"))
      else Right(channelNames.get(channel))
    }

  /** When set, `channels` fails so, and nothing else does. */
  // Replaced whole by the fake's own calls, on the test's one thread; nothing else holds it.
  @caps.unsafe.untrackedCaptures
  var unlisted: Option[SlackError] = None

  /** The order [[channels]] lists the channels it returns in, as Slack's pages give them, an
    * order Slack does not promise; a channel not in it follows, by id.
    */
  @caps.unsafe.untrackedCaptures
  var listing: Vector[ChannelId] = Vector.empty

  /** The channels there are that grit's bot is in, in [[listing]]'s order, each read as
    * [[kind]] reads it.
    */
  def channels(): Either[SlackError, Vector[(ChannelId, ChannelKind)]] =
    patient(SocketSlack.Retries).flatMap(_ => unlisted.toLeft(())).map { _ =>
      val named = channelNames.keys.toVector
      (listing.filter(channelNames.contains) ++
        named.filterNot(listing.contains).sortBy(ChannelId.value))
        .map(c => c -> kindOf(c))
        .filter(_._2 != ChannelKind.Unseen)
    }

  def kind(channel: ChannelId): Either[SlackError, ChannelKind] =
    request {
      if (unreachable.contains(channel)) Left(SlackError.Unreachable("gone"))
      else Right(kindOf(channel))
    }

  /** What `channel` is to grit's bot: unseen unless it is one there is ([[channelNames]]), a
    * channel and not in [[notIn]].
    */
  private def kindOf(channel: ChannelId): ChannelKind =
    if (!channelNames.contains(channel) || directs.contains(channel) || notIn.contains(channel))
      ChannelKind.Unseen
    else if (privateChannels.contains(channel)) ChannelKind.Private
    else ChannelKind.Public
}

object FakeSlack {

  /** One microsecond, as a ts counts it. */
  private val Micro = BigDecimal("0.000001")

  /** grit in [[Payloads]]' workspace. */
  val Me = Self(
    TeamId(Payloads.Team),
    UserId(Payloads.Bot),
    BotId(Payloads.OwnBot),
    Href.of(Payloads.Workspace)
  )
}
