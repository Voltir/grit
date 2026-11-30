package grit.slack.client

import java.time.ZoneId

import scala.jdk.CollectionConverters.*

import grit.core.id.{ToolCallId, WorkflowId}
import grit.core.identity.{Email, Standing}
import grit.prose.form.{Block, Doc, Text}
import grit.slack.event.{
  BotId,
  ChannelId,
  Clicked,
  Event,
  Events,
  Listed,
  Own,
  TeamId,
  Ts,
  UserId,
  Writer
}
import grit.slack.text.{Incoming, RichText}

import com.slack.api.model.{Message, User}
import utest.*

/** What [[SocketSlack]] builds and reads without Slack: the post's request, the tag it carries,
  * and the tokens. The transport itself is covered by the real-use run.
  */
object SocketSlackTests extends TestSuite {

  private val post = RichText.render(Doc(Vector(Block.Paragraph(Text.plain("hi"))))).head

  private def message(eventType: String, turn: String, part: String): ujson.Value =
    ujson.Obj(
      "ts" -> "9.9",
      "metadata" -> ujson.Obj(
        "event_type" -> eventType,
        "event_payload" -> ujson.Obj("turn" -> turn, "part" -> part)
      )
    )

  /** A message posted with `metadata`, as Slack lists it. */
  private def listedWith(metadata: Message.Metadata): ujson.Value =
    ujson.Obj(
      "ts" -> "9.9",
      "metadata" -> ujson.Obj(
        "event_type" -> metadata.getEventType,
        "event_payload" -> ujson.Obj.from(
          metadata.getEventPayload.asScala.map((k, v) => k -> ujson.Str(String.valueOf(v)))
        )
      )
    )

  private val Ours = TeamId("T1")

  /** A full member of [[Ours]] with a confirmed address at an unclaimed domain, as `users.info`
    * gives one, changed by `change`.
    */
  private def user(change: User -> Unit = _ => ()): User = {
    val u = new User()
    u.setId("U1")
    u.setTeamId("T1")
    u.setRealName("Ana Lima")
    val p = new User.Profile()
    p.setDisplayName("Ana")
    p.setEmail("Ana@Elsewhere.example")
    u.setProfile(p)
    u.setEmailConfirmed(true)
    change(u)
    u
  }

  val tests = Tests {
    test(
      "an ask's request shows its card to its user alone in its thread: its words as written, then Apply and Cancel carrying its workflow and call alone"
    ) {
      val card =
        Card(WorkflowId("c-1:0"), ToolCallId("toolu_01"), "Set <#C1> to *x* & more", "08:03 PDT")
      val r = SocketSlack.ephemeral(ChannelId("C1"), Ts("1.5"), UserId("U1"), card)
      val blocks = ujson.read(Option(r.getBlocksAsString).getOrElse("[]")).arr.toVector
      def texts(v: ujson.Value): Vector[String] = v match {
        case o: ujson.Obj if o.value.get("type").contains(ujson.Str("text")) =>
          Vector(o("text").str)
        case o: ujson.Obj => o.value.values.toVector.flatMap(texts)
        case a: ujson.Arr => a.value.toVector.flatMap(texts)
        case _ => Vector.empty
      }
      val buttons = blocks
        .filter(_("type").str == "actions")
        .flatMap(_("elements").arr)
        .map(b => (b("action_id").str, b("text")("text").str, b("value").str))
      val value = Clicked.value(WorkflowId("c-1:0"), ToolCallId("toolu_01"))
      (
        (r.getChannel, r.getUser, r.getThreadTs),
        blocks.flatMap(texts),
        buttons,
        Option(r.getText)
      ) ==> (
        ("C1", "U1", "1.5"),
        Vector("Set <#C1> to *x* & more", "Expires 08:03 PDT."),
        Vector(("grit_apply", "Apply", value), ("grit_cancel", "Cancel", value)),
        Some("Set &lt;#C1&gt; to *x* &amp; more (expires 08:03 PDT)")
      )
    }

    test(
      "a slash command or an interaction is acknowledged before its handler is started, then handled"
    ) {
      // A Java list: the three callbacks share it, as one thread runs each in turn here.
      val seen = new java.util.ArrayList[String]()
      SocketSlack.acknowledged(
        "E1",
        "{}",
        id => { val _ = seen.add(s"acknowledged $id") },
        run => {
          val _ = seen.add("started")
          run()
        },
        payload => { val _ = seen.add(s"handled $payload") }
      )
      seen.asScala.toVector ==> Vector("acknowledged E1", "started", "handled {}")
    }

    test(
      "a response url's refusal is Slack's word for it, from a JSON body or a plain one, else the status"
    ) {
      Vector(
        SocketSlack.answered(200, "ok"),
        SocketSlack.answered(404, """{"ok":false,"error":"used_url"}"""),
        SocketSlack.answered(410, "expired_url\n"),
        SocketSlack.answered(500, "")
      ) ==> Vector(
        Right(()),
        Left(SlackError.Refused("used_url")),
        Left(SlackError.Refused("expired_url")),
        Left(SlackError.Refused("http 500"))
      )
    }

    test(
      "a user is a full member with their confirmed address, whatever its domain, only of their own team and when none of guest, stranger, bot, app, invited or deactivated; a bot or an app's user of their own team, not deactivated, is automated"
    ) {
      def standing(change: User -> Unit): Standing = SocketSlack.member(Ours, user(change)).standing
      val outside = Vector[(String, User -> Unit)](
        "a guest" -> (_.setRestricted(true)),
        "a single-channel guest" -> (_.setUltraRestricted(true)),
        "a stranger" -> (_.setStranger(true)),
        "another team's user" -> (_.setTeamId("T2")),
        "a user of no team" -> (_.setTeamId(null)),
        "another team's bot" -> { u => u.setBot(true); u.setTeamId("T2") },
        "a deactivated bot" -> { u => u.setBot(true); u.setDeleted(true) },
        "an invited user" -> (_.setInvitedUser(true)),
        "a deactivated user" -> (_.setDeleted(true))
      ).map((who, change) => who -> standing(change))
      outside.filter(_._2 != Standing.Outside) ==> Vector.empty
      (standing(_.setBot(true)), standing(_.setAppUser(true))) ==>
        (Standing.Automated, Standing.Automated)
      (
        standing(_ => ()),
        standing(_.setEmailConfirmed(false)),
        standing(_.getProfile.setEmail(null)),
        standing(_.getProfile.setEmail("not an address")),
        standing(_.setProfile(null))
      ) ==> (
        Standing.Full(Email.of("ana@elsewhere.example").toOption),
        Standing.Full(None),
        Standing.Full(None),
        Standing.Full(None),
        Standing.Full(None)
      )
    }

    test("members whose later page fails is that failure, never the pages before it") {
      val bot =
        BotToken.of("xoxb-contract").fold(e => throw new java.lang.AssertionError(e), identity)
      val app =
        AppToken.of("xapp-contract").fold(e => throw new java.lang.AssertionError(e), identity)
      val stub = new SlackStub(0, failing = Set("users.list cursor=dXNlcjpVMDAwMDAwMDAz"))
      val slack = new SocketSlack(bot, app, stub.api)
      try slack.members(SlackContract.Team) ==> Left(SlackError.Refused("fatal_error"))
      finally {
        slack.close()
        stub.close()
      }
    }

    test("a user's name is their display name, else their real name, else none") {
      (
        SocketSlack.member(Ours, user()).name,
        SocketSlack.member(Ours, user(_.getProfile.setDisplayName(" "))).name,
        SocketSlack.member(Ours, user(u => { u.setProfile(null); u.setRealName("") })).name
      ) ==> (Some("Ana"), Some("Ana Lima"), None)
    }

    test("a member's zone is Slack's tz; one Java does not know is none") {
      (
        SocketSlack.member(Ours, user(_.setTz("America/Los_Angeles"))).zone,
        SocketSlack.member(Ours, user(_.setTz("Mars/Olympus_Mons"))).zone,
        SocketSlack.member(Ours, user()).zone
      ) ==> (Some(ZoneId.of("America/Los_Angeles")), None, None)
    }

    test("a listed message keeps what Slack lists of it, its author's team read as a live one's") {
      val reply = ujson.Obj(
        "ts" -> "2.0",
        "thread_ts" -> "1.0",
        "user" -> "U1",
        "subtype" -> "thread_broadcast",
        "text" -> "also",
        "team" -> "T0THEIRS"
      )
      val hook = ujson.Obj("ts" -> "3.0", "bot_id" -> "B1", "subtype" -> "bot_message")
      val app = ujson.Obj(
        "ts" -> "4.0",
        "bot_id" -> "B2",
        "team" -> "T0OURS",
        "bot_profile" -> ujson.Obj("user_id" -> "U2", "team_id" -> "T0APPS")
      )
      (SocketSlack.listed(reply), SocketSlack.listed(hook), SocketSlack.listed(app)) ==> (
        Listed(
          Ts("2.0"),
          Some(Ts("1.0")),
          Some(Writer.Person(UserId("U1"))),
          Some("thread_broadcast"),
          "also",
          team = Some(TeamId("T0THEIRS"))
        ),
        Listed(Ts("3.0"), None, Some(Writer.App(BotId("B1"), None)), Some("bot_message"), ""),
        Listed(
          Ts("4.0"),
          None,
          Some(Writer.App(BotId("B2"), Some(UserId("U2")))),
          None,
          "",
          team = Some(TeamId("T0APPS"))
        )
      )
    }

    test("a listed app's report keeps its blocks, so its table is stored as markdown") {
      val bot =
        BotToken.of("xoxb-contract").fold(e => throw new java.lang.AssertionError(e), identity)
      val app =
        AppToken.of("xapp-contract").fold(e => throw new java.lang.AssertionError(e), identity)
      val stub = new SlackStub(0)
      val slack = new SocketSlack(bot, app, stub.api)
      val reports = ChannelId("C0000000004")
      val own = Own(UserId("U0000000002"), BotId("B0000000001"))
      try {
        val stored = slack
          .history(reports, java.time.Instant.ofEpochSecond(1764460800L))
          .map(
            _.map(l => Events.listed(l, SlackContract.Team, reports, own)).collect {
              case Right(m: Event.Said) =>
                Incoming.message(m.text, m.blocks, own.user, _ => None, _ => None)
            }
          )
        stored ==> Right(
          Vector(
            Vector(
              "**Weekly signups** on example.com: 85 from 2,879 visits, up 12% on last week.",
              "",
              "| Source | Visits | Signups |",
              "|---|---|---|",
              "| Search | 1,204 | 38 |",
              "| Direct | 860 | 21 |",
              "| Newsletter | 412 | 17 |",
              "| Social | 305 | 6 |",
              "| Referral | 98 | 3 |",
              "",
              "Data through Sunday & refreshed daily"
            ).mkString("\n")
          )
        )
      } finally {
        slack.close()
        stub.close()
      }
    }

    test("history starts at the ts naming its instant, to the microsecond") {
      SocketSlack.oldest(java.time.Instant.parse("2018-01-08T22:12:02.000016Z")) ==>
        "1515449522.000016"
    }

    test("a reply's request carries its thread, blocks, fallback and tag, with link previews off") {
      val r = SocketSlack.request(ChannelId("C1"), Ts("1.0"), post, Tag.Reply("c:3", 1))
      (
        r.getChannel,
        r.getThreadTs,
        r.getBlocksAsString,
        r.getText,
        r.isUnfurlLinks,
        r.isUnfurlMedia
      ) ==>
        ("C1", "1.0", post.blocks.render(), "hi", false, false)
      (r.getMetadata.getEventType, r.getMetadata.getEventPayload.asScala.toMap) ==>
        ("grit_reply", Map("turn" -> "c:3", "part" -> "1"))
    }

    test(
      "a refusal carries the message it answers under grit's refusal event, and no reply's tag"
    ) {
      val refused = Tag.Refused(Ts("5.0"))
      val r = SocketSlack.request(ChannelId("C1"), Ts("1.0"), post, refused)
      (r.getMetadata.getEventType, r.getMetadata.getEventPayload.asScala.toMap) ==>
        ("grit_refusal", Map("message" -> "5.0"))
      val m = listedWith(r.getMetadata)
      (
        SocketSlack.carries(m, refused),
        SocketSlack.carries(m, Tag.Refused(Ts("6.0"))),
        SocketSlack.carries(message("grit_reply", "c:3", "1"), refused),
        SocketSlack.carries(m, Tag.Reply("c:3", 1))
      ) ==> (true, false, false, false)
    }

    test(
      "a top-level post's request has no thread and carries its request under grit's post event, read back as its tag"
    ) {
      // A stored form: SlackStub keys no metadata, so this is the one pin of a post's payload.
      val r = SocketSlack.topLevel(ChannelId("C1"), post, Tag.Sent("k"))
      (
        Option(r.getThreadTs),
        r.getMetadata.getEventType,
        r.getMetadata.getEventPayload.asScala.toMap
      ) ==>
        (None, "grit_post", Map("request" -> "k"))
      val m = listedWith(r.getMetadata)
      SocketSlack.tagOf(m) ==> Some(Tag.Sent("k"))
    }

    test(
      "a review prompt carries its heard entry under grit's review event, read back as its tag"
    ) {
      // A stored form, as a post's is: the one pin of a prompt's payload.
      val tag = Tag.Prompt("in:c1:1790782260.791279")
      val r = SocketSlack.topLevel(ChannelId("C1"), post, tag)
      (r.getMetadata.getEventType, r.getMetadata.getEventPayload.asScala.toMap) ==>
        ("grit_review", Map("entry" -> "in:c1:1790782260.791279"))
      val m = listedWith(r.getMetadata)
      SocketSlack.tagOf(m) ==> Some(tag)
    }

    test(
      "an ask's note carries its turn and call under grit's asking event, read back as its tag"
    ) {
      // A stored form: a restarted edge finds the note by it.
      val tag = Tag.Asking("c:3", "toolu_1")
      val r = SocketSlack.request(ChannelId("C1"), Ts("1.0"), post, tag)
      (r.getMetadata.getEventType, r.getMetadata.getEventPayload.asScala.toMap) ==>
        ("grit_asking", Map("turn" -> "c:3", "call" -> "toolu_1"))
      val m = listedWith(r.getMetadata)
      (
        SocketSlack.tagOf(m),
        SocketSlack.carries(m, tag),
        SocketSlack.carries(m, Tag.Asking("c:3", "toolu_2"))
      ) ==> (Some(tag), true, false)
    }

    test("a message carries a tag only under grit's event type, with the same turn and part") {
      val tag = Tag.Reply("c:3", 1)
      SocketSlack.carries(message("grit_reply", "c:3", "1"), tag) ==> true
      SocketSlack.carries(message("grit_reply", "c:3", "0"), tag) ==> false
      SocketSlack.carries(message("grit_reply", "c:4", "1"), tag) ==> false
      SocketSlack.carries(message("other_app", "c:3", "1"), tag) ==> false
      SocketSlack.carries(ujson.Obj("ts" -> "9.9"), tag) ==> false
    }

    test("a token without its prefix is refused, and a token never shows itself") {
      BotToken.of("xoxp-123") ==> Left("a bot token starts xoxb-")
      AppToken.of("xoxb-123") ==> Left("an app-level token starts xapp-")
      BotToken.of(" xoxb-secret ").map(_.toString) ==> Right("BotToken(****)")
      AppToken.of("xapp-secret").map(_.toString) ==> Right("AppToken(****)")
    }
  }
}
