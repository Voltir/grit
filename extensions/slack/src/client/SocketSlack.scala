package grit.slack.client

import java.time.{Instant, ZoneId}

import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.control.NonFatal

import grit.core.id.Href
import grit.core.identity.{Email, Standing}
import grit.slack.event.{BotId, ChannelId, Events, Listed, ResponseUrl, TeamId, Ts, UserId}
import grit.slack.text.{Post, RichText}

import okhttp3.FormBody
import com.slack.api.methods.request.auth.AuthTestRequest
import com.slack.api.methods.request.bots.BotsInfoRequest
import com.slack.api.methods.request.chat.{
  ChatGetPermalinkRequest,
  ChatPostEphemeralRequest,
  ChatPostMessageRequest
}
import com.slack.api.methods.request.conversations.ConversationsInfoRequest
import com.slack.api.methods.request.reactions.{ReactionsAddRequest, ReactionsRemoveRequest}
import com.slack.api.methods.request.users.{
  UsersConversationsRequest,
  UsersInfoRequest,
  UsersListRequest
}
import com.slack.api.methods.{MethodsClient, SlackApiException, SlackApiTextResponse}
import com.slack.api.model.{Conversation, ConversationType, Message, User}
import com.slack.api.socket_mode.SocketModeClient
import com.slack.api.socket_mode.request.{
  EventsApiEnvelope,
  InteractiveEnvelope,
  SlashCommandsEnvelope
}
import com.slack.api.socket_mode.response.AckResponse
import com.slack.api.{Slack => Sdk, SlackConfig}

/** [[Slack]] over Socket Mode, opened with `app`, calling the Web API at `api` (a URL ending
  * `/api/`) with `bot`: the Slack SDK (slack-api-client) behind the trait, and the only file
  * that names it. Closing it closes the socket.
  */
final class SocketSlack private[client] (bot: BotToken, app: AppToken, api: String)
    extends Slack,
      AutoCloseable {
  import SocketSlack.*

  /** At Slack's own Web API. */
  def this(bot: BotToken, app: AppToken) = this(bot, app, SocketSlack.SlackApi)

  private val sdk: Sdk = {
    val config = new SlackConfig()
    config.setMethodsEndpointUrlPrefix(api)
    Sdk.getInstance(config)
  }
  private val methods: MethodsClient = sdk.methods(bot.value)

  // Set once by listen, closed by close; only ever replaced whole.
  @caps.unsafe.untrackedCaptures
  @volatile private var socket: Option[SocketModeClient] = None

  def self(): Either[SlackError, Self] =
    call(methods.authTest(AuthTestRequest.builder().build()))
      .flatMap(r =>
        // A bot token's auth.test names its bot; grit is never run on another kind of token.
        Option(r.getBotId)
          .toRight(SlackError.Refused("auth.test named no bot_id"))
          .map(app =>
            Self(
              TeamId(r.getTeamId),
              UserId(r.getUserId),
              BotId(app),
              Option(r.getUrl).flatMap(Href.of)
            )
          )
      )

  def listen[C^](
      events: String ->{C} Boolean,
      commands: String ->{C} Unit,
      clicks: String ->{C} Unit
  ): Either[SlackError, Unit] =
    try {
      val client = sdk.socketMode(app.value, SocketModeClient.Backend.JavaWebSocket)
      client.setAutoReconnectEnabled(true)
      def ack(id: String): Unit =
        client.sendSocketModeResponse(AckResponse.builder().envelopeId(id).build())
      client.addEventsApiEnvelopeListener { (envelope: EventsApiEnvelope) =>
        if (events(envelope.getPayload.toString)) ack(envelope.getEnvelopeId)
      }
      def start(run: () => Unit): Unit = { val _ = Thread.ofVirtual().start(() => run()) }
      client.addSlashCommandsEnvelopeListener { (envelope: SlashCommandsEnvelope) =>
        // Each command's own virtual thread holds only `commands`. One still running at close
        // may still answer: a response url needs no socket.
        acknowledged(
          envelope.getEnvelopeId,
          Option(envelope.getPayload).fold("")(_.toString),
          ack,
          start,
          commands
        )
      }
      client.addInteractiveEnvelopeListener { (envelope: InteractiveEnvelope) =>
        // As a command's: each click's own virtual thread holds only `clicks`.
        acknowledged(
          envelope.getEnvelopeId,
          Option(envelope.getPayload).fold("")(_.toString),
          ack,
          start,
          clicks
        )
      }
      client.connect()
      socket = Some(client)
      Right(())
    } catch { case NonFatal(e) => Left(unreachable(e)) }

  def post(channel: ChannelId, thread: Ts, post: Post, tag: Tag): Either[SlackError, Ts] =
    call(methods.chatPostMessage(request(channel, thread, post, tag))).map(r => Ts(r.getTs))

  def ask(channel: ChannelId, thread: Ts, user: UserId, card: Card): Either[SlackError, Unit] =
    call(methods.chatPostEphemeral(ephemeral(channel, thread, user, card))).map(_ => ())

  def taggedAtTop(channel: ChannelId, after: Ts, tag: Tag): Either[SlackError, Vector[Ts]] =
    listing(
      "conversations.history",
      Vector(
        "channel" -> ChannelId.value(channel),
        "oldest" -> Ts.value(after),
        "inclusive" -> "0",
        "include_all_metadata" -> "1",
        "limit" -> Slack.Scanned.toString
      )
    ).map(_.messages.filter(carries(_, tag)).map(m => Ts(tsOf(m))).reverse)

  def postTopLevel(channel: ChannelId, post: Post, tag: Tag): Either[SlackError, Ts] =
    call(methods.chatPostMessage(topLevel(channel, post, tag))).map(r => Ts(r.getTs))

  def tagged(channel: ChannelId, thread: Ts, tag: Tag): Either[SlackError, Vector[Ts]] =
    pages(cursor =>
      listing("conversations.replies", replies(channel, thread, 200) ++ cursor.map("cursor" -> _))
    )
      .map(_.filter(carries(_, tag)).map(m => Ts(tsOf(m))))

  def root(channel: ChannelId, thread: Ts): Either[SlackError, Option[(Listed, Option[Tag])]] =
    listing("conversations.replies", replies(channel, thread, 1))
      .map(_.messages.find(m => tsOf(m) == Ts.value(thread)).map(m => (listed(m), tagOf(m))))
      .left
      .flatMap {
        case SlackError.Refused("thread_not_found") => Right(None)
        case other => Left(other)
      }

  /** A request for the thread rooted at `thread` in `channel`, its metadata included, `limit`
    * messages a page.
    */
  private def replies(channel: ChannelId, thread: Ts, limit: Int): Vector[(String, String)] =
    Vector(
      "channel" -> ChannelId.value(channel),
      "ts" -> Ts.value(thread),
      "inclusive" -> "0",
      "include_all_metadata" -> "1",
      "limit" -> limit.toString
    )

  /** One page of the Web API listing `method` with `params`: its messages as Slack sent them,
    * blocks and metadata included, which the SDK's own model drops some of.
    */
  private def listing(method: String, params: Vector[(String, String)]): Either[SlackError, Page] =
    raw(method, params).map { body =>
      val more = body.objOpt.flatMap(_.get("has_more")).flatMap(_.boolOpt).contains(true)
      Page(
        body.objOpt.flatMap(_.get("messages")).flatMap(_.arrOpt).fold(Vector.empty)(_.toVector),
        body.objOpt
          .flatMap(_.get("response_metadata"))
          .flatMap(str(_, "next_cursor"))
          .filter(c => more && c.nonEmpty)
      )
    }

  /** Slack's JSON answer to the Web API `method` with `params`, or what went wrong, as [[call]]
    * reads it.
    */
  private def raw(
      method: String,
      params: Vector[(String, String)]
  ): Either[SlackError, ujson.Value] =
    try {
      val form = new FormBody.Builder()
      params.foreach((k, v) => form.add(k, v))
      val r = methods.runPostFormWithToken(form, method, bot.value)
      try {
        if (r.code == 429) Left(SlackError.Limited(retryAfter(Option(r.header("Retry-After")))))
        else if (!r.isSuccessful) Left(SlackError.Refused(s"http ${r.code}"))
        else {
          val body = ujson.read(Option(r.body).fold("")(_.string))
          if (body.objOpt.flatMap(_.get("ok")).flatMap(_.boolOpt).contains(true)) Right(body)
          else Left(SlackError.refused(str(body, "error").getOrElse("unknown")))
        }
      } finally r.close()
    } catch {
      case NonFatal(e) => Left(unreachable(e))
    }

  def permalink(channel: ChannelId, ts: Ts): Either[SlackError, String] =
    call(
      methods.chatGetPermalink(
        ChatGetPermalinkRequest
          .builder()
          .channel(ChannelId.value(channel))
          .messageTs(Ts.value(ts))
          .build()
      )
    ).flatMap(r =>
      Option(r.getPermalink)
        .filter(_.nonEmpty)
        .toRight(SlackError.Unreachable("chat.getPermalink answered with no permalink"))
    )

  def react(channel: ChannelId, ts: Ts, emoji: String): Either[SlackError, Unit] =
    call(
      methods.reactionsAdd(
        ReactionsAddRequest
          .builder()
          .channel(ChannelId.value(channel))
          .timestamp(Ts.value(ts))
          .name(emoji)
          .build()
      )
    ).map(_ => ()).left.flatMap(settled("already_reacted"))

  def unreact(channel: ChannelId, ts: Ts, emoji: String): Either[SlackError, Unit] =
    call(
      methods.reactionsRemove(
        ReactionsRemoveRequest
          .builder()
          .channel(ChannelId.value(channel))
          .timestamp(Ts.value(ts))
          .name(emoji)
          .build()
      )
    ).map(_ => ()).left.flatMap(settled("no_reaction"))

  def member(team: TeamId, user: UserId): Either[SlackError, Member] =
    call(methods.usersInfo(UsersInfoRequest.builder().user(UserId.value(user)).build()))
      .map(r =>
        Option(r.getUser).fold(Member(None, Standing.Outside, None))(SocketSlack.member(team, _))
      )
      .left
      .flatMap {
        // Slack's word that there is no such user: outside, never a failure to ask.
        case SlackError.Refused("user_not_found") => Right(Member(None, Standing.Outside, None))
        case other => Left(other)
      }

  def members(team: TeamId): Either[SlackError, Map[UserId, Member]] = {
    @scala.annotation.tailrec
    def from(cursor: Option[String], found: Vector[User]): Either[SlackError, Vector[User]] = {
      val req = UsersListRequest.builder().limit(200)
      cursor.foreach(c => req.cursor(c))
      patient(() => call(methods.usersList(req.build()))) match {
        case Left(e) => Left(e)
        case Right(r) =>
          val here = found ++ Option(r.getMembers).fold(Vector.empty[User])(_.asScala.toVector)
          Option(r.getResponseMetadata)
            .flatMap(m => Option(m.getNextCursor))
            .filter(_.nonEmpty) match {
            case Some(next) => from(Some(next), here)
            case None => Right(here)
          }
      }
    }
    from(None, Vector.empty).map(
      _.flatMap(u => Option(u.getId).map(id => UserId(id) -> SocketSlack.member(team, u))).toMap
    )
  }

  def bot(bot: BotId): Either[SlackError, BotInfo] =
    call(methods.botsInfo(BotsInfoRequest.builder().bot(BotId.value(bot)).build())).flatMap(r =>
      Option(r.getBot)
        .map(b =>
          BotInfo(
            Option(b.getUserId).filter(_.nonEmpty).map(UserId(_)),
            Option(b.getName).filter(_.trim.nonEmpty),
            b.isDeleted
          )
        )
        // An answer that names no bot is about none Slack knows.
        .toRight(SlackError.Refused("bot_not_found"))
    )

  def kind(channel: ChannelId): Either[SlackError, ChannelKind] =
    call(
      methods.conversationsInfo(
        ConversationsInfoRequest.builder().channel(ChannelId.value(channel)).build()
      )
    )
      .map(r => Option(r.getChannel).fold(ChannelKind.Unseen)(c => kindOf(c, c.isMember)))
      .left
      .flatMap {
        // One grit may not look at: unseen, never a failure.
        case SlackError.Refused("channel_not_found" | "missing_scope" | "not_in_channel") =>
          Right(ChannelKind.Unseen)
        case other => Left(other)
      }

  def channels(): Either[SlackError, Vector[(ChannelId, ChannelKind)]] = {
    // Slack lists public channels alone unless asked for both.
    val types = java.util.List.of(ConversationType.PUBLIC_CHANNEL, ConversationType.PRIVATE_CHANNEL)
    @scala.annotation.tailrec
    def from(
        cursor: Option[String],
        found: Vector[Conversation]
    ): Either[SlackError, Vector[Conversation]] = {
      val req = UsersConversationsRequest.builder().types(types).excludeArchived(true).limit(200)
      cursor.foreach(c => req.cursor(c))
      patient(() => call(methods.usersConversations(req.build()))) match {
        case Left(e) => Left(e)
        case Right(r) =>
          val here =
            found ++ Option(r.getChannels).fold(Vector.empty[Conversation])(_.asScala.toVector)
          Option(r.getResponseMetadata)
            .flatMap(m => Option(m.getNextCursor))
            .filter(_.nonEmpty) match {
            case Some(next) => from(Some(next), here)
            case None => Right(here)
          }
      }
    }
    // Listed as memberships, so a channel here is one grit's bot is in (the listing omits
    // is_member).
    from(None, Vector.empty).map(
      _.flatMap(c => Option(c.getId).map(id => ChannelId(id) -> kindOf(c, member = true)))
        .filter(_._2 != ChannelKind.Unseen)
    )
  }

  def history(channel: ChannelId, since: Instant): Either[SlackError, Vector[Listed]] = {
    val span = Vector(
      "channel" -> ChannelId.value(channel),
      "oldest" -> oldest(since),
      "inclusive" -> "1",
      "include_all_metadata" -> "0",
      "limit" -> "200"
    )
    def top(cursor: Option[String]): Either[SlackError, Page] =
      patient(() => listing("conversations.history", span ++ cursor.map("cursor" -> _)))
    def replies(root: String)(cursor: Option[String]): Either[SlackError, Page] =
      patient(() =>
        listing("conversations.replies", span ++ Vector("ts" -> root) ++ cursor.map("cursor" -> _))
      )
    for {
      roots <- pages(top)
      threads <- roots
        .filter(m => m.objOpt.flatMap(_.get("reply_count")).flatMap(_.numOpt).exists(_ > 0))
        .foldLeft[Either[SlackError, Vector[ujson.Value]]](Right(Vector.empty)) { (acc, root) =>
          acc.flatMap(found => pages(replies(tsOf(root))).map(found ++ _))
        }
    } yield (roots ++ threads)
      .distinctBy(tsOf)
      .sortBy(m => Try(BigDecimal(tsOf(m))).getOrElse(BigDecimal(0)))
      .map(listed)
  }

  def channelName(channel: ChannelId): Either[SlackError, Option[String]] =
    call(
      methods.conversationsInfo(
        ConversationsInfoRequest.builder().channel(ChannelId.value(channel)).build()
      )
    )
      .map(r => Option(r.getChannel).flatMap(c => Option(c.getName)).filter(_.nonEmpty))
      .left
      .flatMap {
        // One grit may not look at has no name it can be told.
        case SlackError.Refused("channel_not_found" | "missing_scope" | "not_in_channel") =>
          Right(None)
        case other => Left(other)
      }

  def respond(url: ResponseUrl, text: String, mode: Respond): Either[SlackError, Unit] =
    try {
      val r = sdk.send(ResponseUrl.value(url), response(text, mode))
      answered(Option(r.getCode).fold(0)(_.toInt), Option(r.getBody).getOrElse(""))
    } catch { case NonFatal(e) => Left(unreachable(e)) }

  def close(): Unit = socket.foreach { s =>
    try s.close()
    catch { case NonFatal(_) => () }
  }
}

object SocketSlack {

  /** Slack's own Web API. */
  private val SlackApi = "https://slack.com/api/"

  /** The metadata event type a grit reply carries. */
  val ReplyEvent = "grit_reply"

  /** The metadata event type grit's line refusing a message carries. */
  val RefusalEvent = "grit_refusal"

  /** The metadata event type a post `slack_post` made carries. */
  val PostEvent = "grit_post"

  /** The metadata event type a review's prompt carries. */
  val PromptEvent = "grit_review"

  /** The metadata event type grit's line saying a call waits for its asker carries. */
  val AskingEvent = "grit_asking"

  /** The request that posts `post` in `thread` of `channel`, carrying `tag` as metadata; link
    * previews off, so a reply is only what grit wrote.
    */
  def request(channel: ChannelId, thread: Ts, post: Post, tag: Tag): ChatPostMessageRequest =
    message(channel, post, tag).threadTs(Ts.value(thread)).build()

  /** The request that posts `post` at `channel`'s top level, as [[request]] posts one in a
    * thread.
    */
  def topLevel(channel: ChannelId, post: Post, tag: Tag): ChatPostMessageRequest =
    message(channel, post, tag).build()

  /** The request that posts `card` to `user` alone in `thread` of `channel` ([[Card.blocks]],
    * [[Card.fallback]]).
    */
  def ephemeral(
      channel: ChannelId,
      thread: Ts,
      user: UserId,
      card: Card
  ): ChatPostEphemeralRequest =
    ChatPostEphemeralRequest
      .builder()
      .channel(ChannelId.value(channel))
      .user(UserId.value(user))
      .threadTs(Ts.value(thread))
      .blocksAsString(Card.blocks(card).render())
      .text(Card.fallback(card))
      .build()

  /** [[request]] and [[topLevel]] alike, but for the thread. */
  private def message(
      channel: ChannelId,
      post: Post,
      tag: Tag
  ): ChatPostMessageRequest.ChatPostMessageRequestBuilder =
    ChatPostMessageRequest
      .builder()
      .channel(ChannelId.value(channel))
      .blocksAsString(post.blocks.render())
      .text(post.fallback)
      .metadata(
        Message.Metadata
          .builder()
          .eventType(event(tag))
          .eventPayload(payload(tag).asJava)
          .build()
      )
      .unfurlLinks(false)
      .unfurlMedia(false)

  /** Whether `m` (a message's JSON, as Slack lists it) carries `tag`, as [[request]] wrote it. */
  def carries(m: ujson.Value, tag: Tag): Boolean = tagOf(m).contains(tag)

  /** The tag `m` (a message's JSON, as Slack lists it) carries, as [[request]] wrote it; `None`
    * for a message carrying none.
    */
  def tagOf(m: ujson.Value): Option[Tag] =
    m.objOpt.flatMap(_.get("metadata")).flatMap { md =>
      val p: Map[String, String] = md.objOpt
        .flatMap(_.get("event_payload"))
        .flatMap(_.objOpt)
        .fold(Map.empty[String, String])(
          _.iterator
            .flatMap((k, v) =>
              v.strOpt
                .orElse(v.numOpt.map(n => if (n.isWhole) n.toLong.toString else n.toString))
                .map(k -> _)
            )
            .toMap
        )
      str(md, "event_type").flatMap {
        case PostEvent => p.get("request").map(Tag.Sent(_))
        case ReplyEvent =>
          for {
            turn <- p.get("turn")
            part <- p.get("part").flatMap(_.toIntOption)
          } yield Tag.Reply(turn, part)
        case RefusalEvent => p.get("message").map(m => Tag.Refused(Ts(m)))
        case PromptEvent => p.get("entry").map(Tag.Prompt(_))
        case AskingEvent =>
          for {
            turn <- p.get("turn")
            call <- p.get("call")
          } yield Tag.Asking(turn, call)
        case _ => None
      }
    }

  /** The metadata event type `tag` is written under. */
  private def event(tag: Tag): String = tag match {
    case Tag.Reply(_, _) => ReplyEvent
    case Tag.Refused(_) => RefusalEvent
    case Tag.Sent(_) => PostEvent
    case Tag.Prompt(_) => PromptEvent
    case Tag.Asking(_, _) => AskingEvent
  }

  /** `tag`'s metadata payload. */
  private def payload(tag: Tag): Map[String, String] = tag match {
    case Tag.Reply(turn, part) => Map("turn" -> turn, "part" -> part.toString)
    case Tag.Refused(message) => Map("message" -> Ts.value(message))
    case Tag.Sent(request) => Map("request" -> request)
    case Tag.Prompt(entry) => Map("entry" -> entry)
    case Tag.Asking(turn, call) => Map("turn" -> turn, "call" -> call)
  }

  /** A slash command's or an interaction's envelope `id` and `payload`, as [[Slack.listen]]
    * takes one: `ack` acknowledges `id` at once, then `start` runs `handle` over `payload` on a
    * thread of its own, so a slow answer never outlasts the 3 s Slack allows for the
    * acknowledgement.
    */
  def acknowledged(
      id: String,
      payload: String,
      ack: String => Unit,
      start: (() => Unit) => Unit,
      handle: String => Unit
  ): Unit = {
    ack(id)
    start(() => handle(payload))
  }

  /** The body [[Slack.respond]] posts at a response url: `text`, escaped as [[RichText]]
    * escapes a reply's plain text and with markup off, seen by its asker alone, and in `mode`
    * [[Respond.Replace]] in place of the message the url came from. The SDK's own webhook
    * payload has no `response_type`, so it is written here.
    */
  def response(text: String, mode: Respond): String = {
    val body = ujson.Obj(
      "response_type" -> "ephemeral",
      "text" -> RichText.escaped(text),
      "mrkdwn" -> false
    )
    if (mode == Respond.Replace) body("replace_original") = true
    body.render()
  }

  /** What a response url answered with `status` and `body`: taken on a 2xx; else `Refused`
    * with Slack's word for it, the error of a JSON body, or the plain text of another, or the
    * status when there is none.
    */
  def answered(status: Int, body: String): Either[SlackError, Unit] = {
    val word = scala.util
      .Try(ujson.read(body))
      .toOption
      .flatMap(_.objOpt)
      .flatMap(_.get("error"))
      .flatMap(_.strOpt)
      .orElse(Some(body.trim).filter(w => w.nonEmpty && !w.startsWith("{")))
    if (status >= 200 && status < 300) Right(())
    else Left(SlackError.refused(word.getOrElse(s"http $status")))
  }

  /** `user` as a [[Member]] of `team`, as [[Slack.member]] says: the one reading of Slack's
    * user, for `users.info` and `users.list` alike.
    */
  def member(team: TeamId, user: User): Member = {
    val profile = Option(user.getProfile)
    val display = profile.flatMap(p => Option(p.getDisplayName)).filter(_.trim.nonEmpty)
    val name = display.orElse(Option(user.getRealName).filter(_.trim.nonEmpty))
    val ours = Option(user.getTeamId).contains(TeamId.value(team)) && !user.isDeleted
    val app = user.isBot || user.isAppUser
    val full = ours && !(app || user.isRestricted || user.isUltraRestricted ||
      user.isStranger || user.isInvitedUser)
    // Confirmed by its user: an address an admin changed stays unconfirmed until then.
    val email =
      if (!user.isEmailConfirmed) None
      else profile.flatMap(p => Option(p.getEmail)).flatMap(Email.of(_).toOption)
    // An id this JVM's zone rules lack is no zone, as is none.
    val zone = Option(user.getTz).flatMap(tz => Try(ZoneId.of(tz)).toOption)
    val standing =
      if (full) Standing.Full(email)
      else if (ours && app) Standing.Automated
      else Standing.Outside
    Member(name, standing, zone)
  }

  /** What `c` is to grit's bot, a `member` of it or not: a channel's kind, else unseen. A
    * private channel made before March 2021 is a group, not a channel, to Slack.
    */
  private def kindOf(c: Conversation, member: Boolean): ChannelKind =
    if (!member || !(c.isChannel || c.isGroup) || c.isIm || c.isMpim) ChannelKind.Unseen
    else if (c.isPrivate || c.isGroup) ChannelKind.Private
    else ChannelKind.Public

  /** How many times a rate-limited call is waited out and made again. */
  val Retries = 5

  /** `since` as a ts, to the microsecond. */
  def oldest(since: Instant): String = {
    val micros = (since.getNano / 1000).toString
    s"${since.getEpochSecond}.${"0" * (6 - micros.length)}$micros"
  }

  /** `m` (a message's JSON) as a channel's history lists it. */
  def listed(m: ujson.Value): Listed =
    Listed(
      Ts(tsOf(m)),
      str(m, "thread_ts").map(Ts(_)),
      Events.writer(m),
      str(m, "subtype"),
      str(m, "text").getOrElse(""),
      Events.held(m),
      str(m, "team").filter(_.nonEmpty).map(TeamId(_))
    )

  /** `m`'s ts, as Slack lists it; empty when it has none. */
  private def tsOf(m: ujson.Value): String = str(m, "ts").getOrElse("")

  private def str(v: ujson.Value, key: String): Option[String] =
    v.objOpt.flatMap(_.get(key)).flatMap(_.strOpt)

  /** One page of a listing: its messages, and the cursor of the next when there is one. */
  private final case class Page(messages: Vector[ujson.Value], next: Option[String])

  /** Every message of every page `fetch` returns, from the first (no cursor) on. */
  private def pages(
      fetch: Option[String] => Either[SlackError, Page]
  ): Either[SlackError, Vector[ujson.Value]] = {
    @scala.annotation.tailrec
    def from(
        cursor: Option[String],
        found: Vector[ujson.Value]
    ): Either[SlackError, Vector[ujson.Value]] =
      fetch(cursor) match {
        case Left(e) => Left(e)
        case Right(p) =>
          p.next match {
            case Some(next) => from(Some(next), found ++ p.messages)
            case None => Right(found ++ p.messages)
          }
      }
    from(None, Vector.empty)
  }

  /** `body`'s answer, a rate limit waited out and the call made again, up to [[Retries]]
    * times.
    */
  private def patient[R](body: () => Either[SlackError, R]): Either[SlackError, R] = {
    @scala.annotation.tailrec
    def attempt(left: Int): Either[SlackError, R] = body() match {
      case Left(SlackError.Limited(after)) if left > 0 =>
        Thread.sleep(after.toMillis)
        attempt(left - 1)
      case other => other
    }
    attempt(Retries)
  }

  /** A refusal `code` as done, anything else as it is. */
  private def settled(code: String)(e: SlackError): Either[SlackError, Unit] = e match {
    case SlackError.Refused(`code`) => Right(())
    case other => Left(other)
  }

  /** `body`'s response, or what went wrong: Slack's error code, a rate limit, or the
    * network.
    */
  private def call[R <: SlackApiTextResponse](body: => R): Either[SlackError, R] =
    try {
      val r = body
      if (r.isOk) Right(r) else Left(SlackError.refused(Option(r.getError).getOrElse("unknown")))
    } catch {
      case e: SlackApiException if e.getResponse.code == 429 =>
        Left(SlackError.Limited(retryAfter(Option(e.getResponse.header("Retry-After")))))
      case e: SlackApiException => Left(SlackError.Refused(s"http ${e.getResponse.code}"))
      case NonFatal(e) => Left(unreachable(e))
    }

  /** How long a rate limit's `Retry-After` header says to wait: 1 s when it says nothing
    * readable.
    */
  private def retryAfter(header: Option[String]): FiniteDuration =
    header.flatMap(_.trim.toIntOption).getOrElse(1).seconds

  private def unreachable(e: Throwable): SlackError =
    SlackError.Unreachable(Option(e.getMessage).getOrElse(e.getClass.getSimpleName))
}
