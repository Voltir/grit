package grit.slack.edge

import java.time.{Instant, ZoneOffset}

import grit.core.admin.InMemoryAdministration
import grit.core.document.InMemoryDocuments
import grit.core.edge.{
  Acknowledgement,
  Attesting,
  EdgeStores,
  InMemoryAcknowledgements,
  InMemoryDeliveries,
  InMemoryEdges,
  InMemoryJoins,
  InMemoryOrigins,
  Membership,
  Part
}
import grit.core.files.NoIntake
import grit.core.id.{
  CallSlot,
  ConversationId,
  Declarer,
  JobName,
  ScheduleId,
  ScheduleKey,
  SourceId,
  TurnRef,
  TurnSeq
}
import grit.core.identity.{Account, Realm, Standing, TestAccounts}
import grit.core.inbox.{InMemoryInbox, InboxError}
import grit.core.job.Slot
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.model.Grade
import grit.core.review.InMemoryReviews
import grit.core.speech.{Reach, ReplyTo}
import grit.core.spend.{Budget, DailyCap, Day, Spend, Spending, TurnSpend}
import grit.core.store.{InMemoryVoucher, Origin, Payload, StoreError, TestJot, Tx}
import grit.core.visibility.{
  Compartments,
  Grant,
  Group,
  RoomAccess,
  RoomLabels,
  Subject,
  TestLabels,
  Visibility
}
import grit.dbos.sql.TestTx
import grit.prose.markdown.Markdown
import grit.slack.client.{BotInfo, FakeSlack, Self, Tag}
import grit.slack.event.{BotId, ChannelId, Listed, Payloads, TeamId, Ts, UserId, Writer}
import grit.slack.text.RichText

import utest.*

/** [[SlackEdge]] over the in-memory stores and a fake Slack that hands it payloads shaped as
  * Slack's docs give them.
  */
object SlackEdgeTests extends TestSuite {
  import Payloads.*

  /** Spending whose every read fails, as a database that is down does. */
  private object Unspendable extends Spending {
    private val down = StoreError.DatabaseError("down")
    def on(day: Day)(using Tx^): Either[StoreError, Spend] = Left(down)
    def conversation(id: grit.core.id.ConversationId)(using Tx^): Either[StoreError, Spend] =
      Left(down)
    def turn(turn: TurnRef)(using Tx^): Either[StoreError, TurnSpend] = Left(down)
  }

  /** The text of `post`'s note, when its last block is one. */
  private def noteOf(post: grit.slack.text.Post): Option[String] =
    post.blocks.value.lastOption
      .filter(_.obj.get("type").map(_.str).contains("context"))
      .map(_("elements")(0)("text").str)

  private val C = ChannelId("C123ABC456")

  /** Another person, whom a message may name. */
  private val Ben = "U0BEN0001"

  /** grit's team's accounts. */
  private val Ours: Realm =
    SlackAccounts.realm(TeamId(Team)).fold(e => throw new java.lang.AssertionError(e), identity)

  /** What the team's full members are cleared for under [[Staff]]. */
  private val StaffGrant = grit.core.visibility.Label.at(grit.core.visibility.Level.Internal)

  /** Every full member of grit's team is staff, cleared [[StaffGrant]]; every room public. */
  private val Staff: Visibility =
    (for {
      compartments <- Compartments.of(Vector.empty).left.map(_.toString)
      v <- Visibility
        .of(
          compartments,
          RoomLabels.Public,
          Vector(Group(TestLabels.group("staff"), Set.empty, Set(Ours))),
          Vector(Grant(TestLabels.group("staff"), StaffGrant))
        )
        .left
        .map(_.toString)
    } yield v).fold(e => throw new java.lang.AssertionError(e), identity)

  /** The edge over the in-memory stores and a fake Slack: when `staff`, trusted for grit's team,
    * whose members [[Staff]] clears, its inbox resolving people as linking does; otherwise
    * attesting no one, under the shipped visibility.
    */
  private final class World(
      budget: Budget = Budget(ZoneOffset.UTC, None),
      staff: Boolean = false,
      review: Option[SlackReview] = None,
      reconciled: Boolean = true,
      note: ReplyNote = ReplyNote.Off,
      spendReadable: Boolean = true,
      conversations: Conversations = Conversations.PerThread
  ) {
    val slack = new FakeSlack
    private val voucher =
      if (staff) new InMemoryVoucher(Set(Ours), Set.empty, Staff) else InMemoryVoucher.none()
    private val visibility = if (staff) Staff else Visibility.Shipped

    /** Writes each answer the voucher was given where the principals read it, as the SQL
      * stores share one table; the in-memory ones share none.
      */
    def shareAttested(): Unit =
      voucher.vouched.foreach(v => inbox.principals.attested(v.account, v.standing.membership))
    val inbox: InMemoryInbox =
      if (staff) InMemoryInbox.fresh(budget, Staff, voucher.principal, voucher.records)
      else InMemoryInbox.fresh(budget, records = voucher.records)

    /** Records a call that cost `usd` today. */
    def spend(usd: String): Unit = {
      val turn = TurnRef(grit.core.id.ConversationId("elsewhere"), grit.core.id.TurnSeq.First)
      val usage = Usage(Tokens(1), Tokens(1), Tokens.Zero, Some(BigDecimal(usd)))
      val _ = inbox.ledger.record(
        grit.core.id.EntryId(s"spent:${inbox.ledger.rows.size}"),
        turn,
        turn.workflowId,
        "m",
        None,
        None,
        usage,
        Tokens(1)
      )(using TestTx.fake)
    }

    /** Records `turn`'s reply as costing `usd`, made by `test/model` at Fireworks at `grade`. */
    def answered(turn: TurnRef, grade: Option[Grade], usd: String): Unit = {
      val usage = Usage(Tokens(1), Tokens(1), Tokens.Zero, Some(BigDecimal(usd)))
      val _ = inbox.ledger.record(
        turn.replyId,
        turn,
        turn.workflowId,
        "test/model",
        Some("Fireworks"),
        grade,
        usage,
        Tokens(1)
      )(using TestTx.fake)
    }
    val deliveries = new InMemoryDeliveries

    /** The joins the edge records its bot's memberships through, vouching as the inbox does. */
    val joins = new InMemoryJoins(voucher)

    /** Where people's commands are run, recording what the inbox and joins read. */
    val admin = new InMemoryAdministration(visibility, voucher)
    val acknowledgements = new InMemoryAcknowledgements

    /** What the edges said, in order. */
    // Replaced whole by the fake's own calls, which the test makes on its one thread.
    @caps.unsafe.untrackedCaptures
    var logged: Vector[String] = Vector.empty

    def edge(conversations: Conversations = conversations): SlackEdge^{this} =
      new SlackEdge(
        slack,
        Self(
          TeamId(Team),
          UserId(Bot),
          BotId(OwnBot),
          grit.core.id.Href.of("https://acme.slack.com/")
        ),
        EdgeStores(
          inbox,
          admin,
          joins,
          inbox.principals,
          deliveries,
          if (spendReadable) inbox.ledger else Unspendable,
          acknowledgements,
          InMemoryReviews.over(inbox),
          new InMemoryOrigins(inbox.conversations),
          (new InMemoryDocuments).reviews.of,
          TestJot(),
          new InMemoryEdges,
          new Attesting(voucher, TestJot(), _ => ()),
          new NoIntake
        ),
        review,
        note,
        conversations,
        Stopped,
        s => logged = logged :+ s
      )

    /** The entries of the thread rooted at `thread`, in order. */
    def written(thread: String): Vector[Payload] =
      inbox.conversations.all.find(_.origin == origin(thread)).toVector.flatMap { c =>
        inbox.entries.list(c.id)(using TestTx.fake).getOrElse(Vector.empty).map(_.payload)
      }

    /** The entries of `origin`'s conversation, in order. */
    def payloadsOf(origin: Origin): Vector[Payload] =
      inbox.conversations.all.find(_.origin == origin).toVector.flatMap { c =>
        inbox.entries.list(c.id)(using TestTx.fake).getOrElse(Vector.empty).map(_.payload)
      }

    /** The call the thread rooted at `thread` was begun by, if a post began it. */
    def postedBy(thread: String): Option[CallSlot] =
      inbox.conversations.all
        .find(_.origin == origin(thread))
        .flatMap(c => inbox.conversations.posts.get(c.id))

    /** A post grit made with `slack_post` at the top of C, for the call `slot`; its ts. */
    def post(slot: CallSlot, text: String = "The engine's open issues."): String =
      RichText.render(Markdown.parse(text)) match {
        case one +: _ =>
          slack
            .postTopLevel(C, one, Tag.Sent(slot.key))
            .fold(e => throw new java.lang.AssertionError(e.toString), Ts.value)
        case _ => throw new java.lang.AssertionError("nothing to post")
      }
    val first: SlackEdge^{this} = edge()
    val _ = slack.listen(first.receive, _ => (), _ => ())
    // As serving opens: which channels grit's bot is in read from Slack first, unless a test
    // starts from none recorded.
    if (reconciled) {
      first.reconcile() ==> Right(())
      logged = Vector.empty
    }

    def origin(thread: String): Origin = Origin.Slack(Team, "C123ABC456", thread)

    /** The turn message `ts` of the thread rooted at `thread` was recorded as, if any. */
    def turnOf(thread: String, ts: String): Option[TurnRef] =
      inbox.ingested(origin(thread), SourceId(ts)).getOrElse(None)

    def turn(thread: String, ts: String): TurnRef =
      turnOf(thread, ts).getOrElse(throw new java.lang.AssertionError(s"no turn for $ts"))

    /** The stored text of message `ts` in the thread rooted at `thread`, and its speaker. */
    def stored(thread: String, ts: String): Option[(String, Option[String])] =
      for {
        t <- turnOf(thread, ts)
        entry <- inbox.entries
          .list(t.conversationId)(using TestTx.fake)
          .toOption
          .flatMap(_.find(_.turnSeq == t.turnSeq))
        text <- entry.payload match {
          case Payload.Message(Message.User(text)) => Some(text)
          case _ => None
        }
      } yield (
        text,
        inbox.principals
          .speakers(Vector(entry.id))(using TestTx.fake)
          .toOption
          .flatMap(_.of(entry.id))
      )

    /** The heard messages of the thread rooted at `thread`, in order, each with its speaker. */
    def heard(thread: String): Vector[(String, Option[String])] =
      inbox.conversations.all.find(_.origin == origin(thread)).toVector.flatMap { c =>
        val all = inbox.entries.list(c.id)(using TestTx.fake).getOrElse(Vector.empty)
        val names = inbox.principals
          .speakers(all.map(_.id))(using TestTx.fake)
          .getOrElse(grit.core.store.Speakers.none)
        all.collect { case e @ grit.core.store.Entry(_, _, _, _, _, Payload.Heard(text), _, _) =>
          (text, names.of(e.id))
        }
      }

    /** The account each entry of the thread rooted at `thread` was written through, in order. */
    def authors(thread: String): Vector[Option[Account]] =
      inbox.conversations.all.find(_.origin == origin(thread)).toVector.flatMap { c =>
        inbox.entries
          .list(c.id)(using TestTx.fake)
          .getOrElse(Vector.empty)
          .map(e => inbox.principals.author(e.id))
      }

    /** When each entry of the thread rooted at `thread` is dated, in order. */
    def dated(thread: String): Vector[java.time.Instant] =
      inbox.conversations.all.find(_.origin == origin(thread)).toVector.flatMap { c =>
        inbox.entries.list(c.id)(using TestTx.fake).getOrElse(Vector.empty).map(_.createdAt)
      }

    /** The reach kept for each entry of the thread rooted at `thread`, in order. */
    def reached(thread: String): Vector[Option[Reach]] =
      inbox.conversations.all.find(_.origin == origin(thread)).toVector.flatMap { c =>
        inbox.entries
          .list(c.id)(using TestTx.fake)
          .getOrElse(Vector.empty)
          .map(e => inbox.speech.reach(TurnRef(c.id, e.turnSeq))(using TestTx.fake).getOrElse(None))
      }

    /** The link each entry of `origin`'s conversation was recorded with, in order. */
    def linked(origin: Origin): Vector[Option[String]] =
      inbox.conversations.all.find(_.origin == origin).toVector.flatMap { c =>
        val all = inbox.entries.list(c.id)(using TestTx.fake).getOrElse(Vector.empty)
        val read = inbox.principals.speakers(all.map(_.id))(using TestTx.fake)
        all.map(e => read.toOption.flatMap(_.link(e.id)).map(grit.core.id.Href.value))
      }

    def pending: Vector[grit.core.edge.Pending] =
      deliveries.pending()(using TestTx.fake).getOrElse(Vector.empty)

    /** The top-level message `thread`, heard in C; its turn, wanting its acknowledgement where
      * a reply to it would go, as triage wants it of a draft put to grit.
      */
    def named(thread: String): TurnRef = {
      slack.deliver(message(thread, "Pip, what did we decide about the refi page?")) ==> true
      val turn = inbox.conversations.all
        .find(_.origin == origin(thread))
        .map(c => TurnRef(c.id, grit.core.id.TurnSeq.First))
        .getOrElse(throw new java.lang.AssertionError("not heard"))
      acknowledgements.want(turn, to(thread), Start)(using TestTx.fake) ==> Right(())
      turn
    }

    /** Where a reply to the heard message `thread` would go, as its reach keeps it. */
    def to(thread: String): String =
      reached(thread).flatten.flatMap(_.replyTo).map(_.thread).headOption.getOrElse("none")

    def standing: Vector[grit.core.edge.Acknowledgement] =
      acknowledgements.standing()(using TestTx.fake).getOrElse(Vector.empty)
  }

  /** A clock stopped at [[Start]]: what the in-memory stores are told, which they ignore. */
  private val Start = java.time.Instant.parse("2026-10-04T12:00:00Z")

  private object Stopped extends grit.core.clock.Clock {
    def now(): java.time.Instant = Start
    def millis(): Long = 0L
    def sleep(duration: scala.concurrent.duration.FiniteDuration): Unit = ()
  }

  private def reply(text: String): Message.Assistant =
    Message.Assistant(
      Vector(AssistantBlock.Text(text)),
      StopReason.EndTurn,
      Usage(Tokens.Zero, Tokens.Zero, Tokens.Zero, None),
      "m"
    )

  /** The call a post below was made by: one of another conversation's turns. */
  private val Asking: CallSlot =
    CallSlot
      .of(TurnRef(ConversationId("asker"), TurnSeq.First), 0, 1)
      .getOrElse(throw new java.lang.AssertionError("a slot at 0, 1 reads"))

  private def tag(turn: TurnRef, part: Int): Tag =
    Tag.Reply(grit.core.id.WorkflowId.value(turn.workflowId), part)

  /** [[C]]'s top level as a conversation, and the thread under its message `ts` (ADR 0060). */
  private val InRoom: Origin = Origin.Room(Team, "C123ABC456")
  private def Under(ts: String): Origin = Origin.Thread(Team, "C123ABC456", ts)

  /** [[C]]'s room, and the team's rooms it is within. */
  private val Room: grit.core.place.Place = Origin.channel(Team, "C123ABC456")
  private val Workspace: grit.core.place.Place =
    grit.core.place.Place.under(grit.core.place.Namespace.Slack, Vector(Payloads.Team))

  /** When [[Payloads.joined]] says grit's bot joined, and when message 2.0 was said. */
  private val JoinedAt = java.time.Instant.parse("2018-01-08T22:13:20.000100Z")
  private val Said2 = java.time.Instant.ofEpochSecond(2)

  /** What [[C]] said around grit's bot joining it ([[JoinedAt]]): a thread [[Asked]], its root
    * a mention of grit, and messages before the day before the join ([[TooOld]]), older than the
    * thread ([[Older]]), and after the join ([[After]]).
    */
  private val Asked = "1515449300.000000"
  private val TooOld = "1515363100.000000"
  private val Older = "1515449000.000000"
  private val After = "1515449700.000000"
  private val History: Vector[Listed] = Vector(
    Listed(Ts(TooOld), None, Some(Writer.Person(UserId(Ana))), None, "standup moved"),
    Listed(Ts(Older), None, Some(Writer.Person(UserId(Ana))), None, "lunch?"),
    Listed(
      Ts(Asked),
      None,
      Some(Writer.Person(UserId(Ana))),
      None,
      s"<@$Bot> is the freeze on Thursday?"
    ),
    Listed(
      Ts("1515449500.000000"),
      Some(Ts(Asked)),
      Some(Writer.Person(UserId(Ana))),
      None,
      "it is"
    ),
    Listed(Ts(After), None, Some(Writer.Person(UserId(Ana))), None, "hello, grit")
  )

  /** A backfill of the day before a join, its newest two messages at most. */
  private val OneDayTwo: Backfill =
    Backfill.of(1, 2, 10).fold(e => throw new java.lang.AssertionError(e), identity)

  /** A review in a channel of its own, [[C]]. */
  private val Review: SlackReview =
    SlackReview
      .of(Room, UserId("U0NICK001"))
      .fold(e => throw new java.lang.AssertionError(e), identity)

  /** A workspace that shares channel [[C]] with grit's. */
  private val Theirs = "T0THEIRS"

  val tests = Tests {
    test(
      "a message in a shared channel is written through its author's account in their own team, addressed or heard, live or listed"
    ) {
      val w = new World
      w.slack.deliver(
        message("3.0", s"<@$Bot> hi from next door", extra = Seq("user_team" -> Theirs))
      ) ==> true
      w.slack.deliver(message("4.0", "just us", extra = Seq("user_team" -> Theirs))) ==> true
      w.slack.histories = Map(
        C -> Vector(
          Listed(
            Ts("5.0"),
            None,
            Some(Writer.Person(UserId(Ana))),
            None,
            "earlier",
            team = Some(TeamId(Theirs))
          )
        )
      )
      w.first.unheard(C, java.time.Instant.EPOCH).flatMap(w.first.backfill) ==> Right(())
      val theirs = Some(TestAccounts.account(s"slack:$Theirs/$Ana"))
      (w.authors("3.0"), w.authors("4.0"), w.authors("5.0")) ==>
        (Vector(theirs), Vector(theirs), Vector(theirs))
    }

    test(
      "unheard lists what a listened channel said since, as live messages are read, leaving out what is recorded"
    ) {
      val w = new World
      w.slack.histories = Map(
        C -> Vector(
          Listed(
            Ts("1.0"),
            Some(Ts("1.0")),
            Some(Writer.Person(UserId(Ana))),
            None,
            "is the freeze on?"
          ),
          Listed(Ts("1.1"), Some(Ts("1.0")), Some(Writer.Person(UserId(Ana))), None, "it is"),
          Listed(
            Ts("1.2"),
            Some(Ts("1.0")),
            Some(Writer.App(BotId(OwnBot), Some(UserId(Bot)))),
            None,
            "beep"
          ),
          Listed(Ts("1.3"), None, Some(Writer.Person(UserId(Ana))), Some("channel_join"), "joined"),
          Listed(Ts("2.0"), None, Some(Writer.Person(UserId(Ana))), None, s"<@$Bot> lunch?")
        )
      )
      // 1.1 begins its thread, so its root, 1.0, is heard before it.
      w.slack.deliver(message("1.1", "it is", Some("1.0"))) ==> true
      w.first.unheard(C, java.time.Instant.EPOCH).map(_.map(m => Ts.value(m.ts))) ==>
        Right(Vector("2.0"))
    }

    test(
      "backfill hears a past mention at the time it was said, and never takes it as a turn or answers it"
    ) {
      val w = new World
      w.slack.histories = Map(
        C -> Vector(
          Listed(Ts("2.0"), None, Some(Writer.Person(UserId(Ana))), None, s"<@$Bot> lunch?")
        )
      )
      val unheard = w.first.unheard(C, java.time.Instant.EPOCH)
      unheard.flatMap(w.first.backfill) ==> Right(())
      (w.turnOf("2.0", "2.0"), w.inbox.started, w.slack.posts, w.slack.reactions) ==>
        (None, Vector.empty, Vector.empty, Set.empty)
      (w.heard("2.0"), w.dated("2.0")) ==>
        (Vector(("lunch?", Some("Ana Lima"))), Vector(java.time.Instant.ofEpochSecond(2)))
      // A past message has no reply address: it is never answered.
      w.reached("2.0") ==> Vector(Some(Reach(None, Set.empty)))
      w.first.unheard(C, java.time.Instant.EPOCH) ==> Right(Vector.empty)
    }

    test(
      "a message heard live keeps its thread and its channel's top level as where a reply could go, the thread it is in, named alike for its root and a reply under it, and whom it names besides grit"
    ) {
      val w = new World
      w.slack.deliver(message("2.0", s"<@$Ben> is the deploy done?")) ==> true
      w.slack.deliver(message("2.1", "yes", Some("2.0"))) ==> true
      w.reached("2.0") ==> Vector(
        Some(
          Reach(
            Some(ReplyTo("C123ABC456/2.0/2.0", Some("C123ABC456//2.0"), Some("C123ABC456/2.0"))),
            Set(TestAccounts.account(s"slack:$Team/$Ben"))
          )
        ),
        Some(
          Reach(
            Some(ReplyTo("C123ABC456/2.0/2.1", Some("C123ABC456//2.1"), Some("C123ABC456/2.0"))),
            Set.empty
          )
        )
      )
    }

    test("whom a heard message names counts those its blocks alone name, as an app's report does") {
      val w = new World
      w.slack.bots = Map(BotId(Webhook) -> BotInfo(None, Some("report-script"), false))
      val blocks = ujson.Arr(
        ujson.Obj(
          "type" -> "section",
          "text" -> ujson.Obj("type" -> "mrkdwn", "text" -> s"on call: <@$Ben>")
        )
      )
      w.slack.deliver(webhookPost("2.0", "the nightly report", Some(blocks))) ==> true
      w.reached("2.0").flatten.map(_.asked) ==>
        Vector(Set(TestAccounts.account(s"slack:$Team/$Ben")))
    }

    test(
      "an unprompted reply placed at a channel's top level is posted there, its later parts in the thread its first part starts"
    ) {
      val w = new World
      w.slack.deliver(message("2.0", "heads up: the deploy moves to five")) ==> true
      val heard = w.inbox.conversations.all
        .find(_.origin == w.origin("2.0"))
        .map(c => TurnRef(c.id, grit.core.id.TurnSeq.First))
        .getOrElse(throw new java.lang.AssertionError("not heard"))
      // As record-speech does for a draft placed at the top level: awaited at the room's address.
      val to =
        w.reached("2.0").flatten.flatMap(_.replyTo).flatMap(_.room).headOption.getOrElse("none")
      w.deliveries.await(heard, to)(using TestTx.fake) ==> Right(())
      val long = Vector.fill(2)("x" * (RichText.MaxChars - 10)).mkString("\n\n")
      w.inbox.finish(heard, Some(reply(long)), "posted")
      w.first.deliver() ==> Right(1)
      w.slack.posts match {
        case Vector(first, second) =>
          (first.thread == first.ts, second.thread == first.ts, first.tag, second.tag) ==>
            (true, true, tag(heard, 0), tag(heard, 1))
        case other => throw new java.lang.AssertionError(s"two parts, not $other")
      }
    }

    test(
      "a part at a channel's top level that Slack took but the store did not mark posted is not posted again"
    ) {
      val w = new World
      w.slack.deliver(message("2.0", "heads up: the deploy moves to five")) ==> true
      val heard = w.inbox.conversations.all
        .find(_.origin == w.origin("2.0"))
        .map(c => TurnRef(c.id, grit.core.id.TurnSeq.First))
        .getOrElse(throw new java.lang.AssertionError("not heard"))
      w.deliveries.await(heard, "C123ABC456//2.0")(using TestTx.fake) ==> Right(())
      w.deliveries.posting(heard, 0)(using TestTx.fake) ==> Right(())
      val earlier = w.slack.postTopLevel(
        C,
        RichText.render(Markdown.parse("Five.")).headOption.getOrElse(sys.error("no post")),
        tag(heard, 0)
      )
      w.inbox.finish(heard, Some(reply("Five.")), "posted")
      w.first.deliver() ==> Right(1)
      w.slack.posts.map(p => Right(p.ts)) ==> Vector(earlier)
    }

    test("an unprompted reply to a top-level message is posted in a thread under it") {
      // Kept beside the mention's reply below: here the address is the heard reach's, awaited
      // as record-speech awaits a posted draft, not one the edge awaited itself.
      val w = new World
      w.slack.deliver(message("2.0", "what did we decide about the refi page?")) ==> true
      val heard = w.inbox.conversations.all
        .find(_.origin == w.origin("2.0"))
        .map(c => TurnRef(c.id, grit.core.id.TurnSeq.First))
        .getOrElse(throw new java.lang.AssertionError("not heard"))
      // As record-speech does for a posted draft: awaited at the reach it was heard with.
      val to =
        w.reached("2.0").flatten.flatMap(_.replyTo).map(_.thread).headOption.getOrElse("none")
      w.deliveries.await(heard, to)(using TestTx.fake) ==> Right(())
      w.inbox.finish(heard, Some(reply("We moved it to Thursday.")), "posted")
      w.first.deliver() ==> Right(1)
      w.slack.posts.map(p => (p.channel, p.thread, p.post.fallback)) ==>
        Vector((C, Ts("2.0"), "We moved it to Thursday."))
    }

    test("a heard message a turn put to grit answers wears :eyes: while it runs, put up once") {
      val w = new World
      val t = w.named("2.0")
      (w.first.acknowledge(), w.first.acknowledge()) ==> (Right(1), Right(0))
      (w.slack.reactions, w.standing) ==> (
        Set((C, Ts("2.0"), "eyes")),
        Vector(Acknowledgement(t, "C123ABC456/2.0/2.0", shown = true))
      )
    }

    test("a turn that ends with nothing to post has its mark taken down, and cleared") {
      val w = new World
      val t = w.named("2.0")
      w.first.acknowledge() ==> Right(1)
      w.inbox.finish(t, None, "passed")
      w.first.acknowledge() ==> Right(1)
      (w.slack.reactions, w.standing) ==> (Set.empty, Vector.empty)
    }

    test("a mark stays until its reply is posted, and the delivery takes it down and clears it") {
      val w = new World
      val t = w.named("2.0")
      w.first.acknowledge() ==> Right(1)
      w.deliveries.await(t, w.to("2.0"))(using TestTx.fake) ==> Right(())
      w.inbox.finish(t, Some(reply("We moved it to Thursday.")), "posted")
      w.first.acknowledge() ==> Right(0)
      w.slack.reactions ==> Set((C, Ts("2.0"), "eyes"))
      w.first.deliver() ==> Right(1)
      (w.slack.reactions, w.standing, w.first.acknowledge()) ==> (Set.empty, Vector.empty, Right(0))
    }

    test("a turn that ended before its mark was put up is cleared, and never marks") {
      val w = new World
      val t = w.named("2.0")
      w.inbox.finish(t, None, "passed")
      w.first.acknowledge() ==> Right(1)
      (w.slack.reactions, w.standing) ==> (Set.empty, Vector.empty)
    }

    test("a mark on a message Slack no longer has is cleared") {
      val w = new World
      val gone = TurnRef(ConversationId("elsewhere"), grit.core.id.TurnSeq.First)
      w.acknowledgements.want(gone, "C123ABC456/9.0/9.0", Start)(using TestTx.fake) ==> Right(())
      w.first.acknowledge() ==> Right(1)
      (w.slack.reactions, w.standing) ==> (Set.empty, Vector.empty)
    }

    test("a mark Slack will not put up is tried again on the next pass") {
      val w = new World
      val t = w.named("2.0")
      w.slack.down = true
      w.first.acknowledge() ==> Right(0)
      w.standing ==> Vector(Acknowledgement(t, "C123ABC456/2.0/2.0", shown = false))
      w.slack.down = false
      w.first.acknowledge() ==> Right(1)
      w.slack.reactions ==> Set((C, Ts("2.0"), "eyes"))
    }

    test("each pass starts again every turn whose mark is not yet up, and no other") {
      val w = new World
      val t = w.named("2.0")
      w.slack.down = true
      w.first.acknowledge() ==> Right(0)
      w.slack.down = false
      w.inbox.started = Vector.empty
      w.first.acknowledge() ==> Right(1)
      w.inbox.started ==> Vector(t)
      w.inbox.started = Vector.empty
      w.first.acknowledge() ==> Right(0)
      w.inbox.started ==> Vector.empty
    }

    test("the bot's Slack name is read for the log, and says why not") {
      val w = new World
      w.slack.names = w.slack.names.updated(UserId(Bot), Some("Pip"))
      w.first.displayName() ==> Right("Pip")
      w.slack.names = w.slack.names.updated(UserId(Bot), None)
      w.edge().displayName() ==> Left(s"grit's bot $Bot has no name in Slack")
    }

    test(
      "a mention is a turn of its thread's conversation, in the person's words under their Slack name, started, awaited and marked :eyes:"
    ) {
      val w = new World
      w.slack.deliver(mention("1.0")) ==> true
      val t = w.turn("1.0", "1.0")
      w.stored("1.0", "1.0") ==> Some(("is it everything a river should be?", Some("Ana Lima")))
      w.inbox.started ==> Vector(t)
      w.pending.map(_.turn) ==> Vector(t)
      w.slack.reactions ==> Set((C, Ts("1.0"), "eyes"))
    }

    test(
      "a mention under grit's post records the post first, as its thread's opening, made by the call its tag names, then the turn"
    ) {
      val w = new World
      val root = w.post(Asking)
      w.slack.deliver(mentionIn(root, "9.1", s"<@$Bot> why this?")) ==> true
      w.written(root) ==> Vector(
        Payload.Posted("The engine's open issues."),
        Payload.Message(Message.User("why this?"))
      )
      w.postedBy(root) ==> Some(Asking)
      w.inbox.started ==> Vector(w.turn(root, "9.1"))
    }

    test(
      "with rooms, every top-level message is a turn of its channel's room, a mention said to grit and the rest heard; a reply is heard in its own thread"
    ) {
      val w = new World(conversations = Conversations.PerRoom)
      w.slack.deliver(message("1.0", "is the freeze on Thursday?")) ==> true
      w.slack.deliver(mention("2.0")) ==> true
      w.slack.deliver(message("1.1", "it is", Some("1.0"))) ==> true
      val said = w.inbox.ingested(InRoom, SourceId("2.0")).getOrElse(None)
      w.inbox.started ==> said.toVector
      w.payloadsOf(InRoom).collect { case Payload.Heard(t) => t } ==>
        Vector("is the freeze on Thursday?")
      w.payloadsOf(InRoom).size ==> 2
      w.payloadsOf(Under("1.0")) ==> Vector(Payload.Heard("it is"))
      w.inbox.conversations.all.exists(_.origin == w.origin("1.0")) ==> false
    }

    test(
      "with rooms, a reply under a message said to grit is said to grit, and one under a heard message is heard unless it mentions grit"
    ) {
      val w = new World(conversations = Conversations.PerRoom)
      w.slack.deliver(mention("2.0")) ==> true
      w.slack.deliver(message("2.1", "and the date?", Some("2.0"))) ==> true
      w.slack.deliver(message("3.0", "lunch?")) ==> true
      w.slack.deliver(message("3.1", "noon", Some("3.0"))) ==> true
      w.slack.deliver(mentionIn("3.0", "3.2")) ==> true
      def turnIn(origin: Origin, ts: String) =
        w.inbox.ingested(origin, SourceId(ts)).getOrElse(None).toVector
      w.inbox.started ==>
        turnIn(InRoom, "2.0") ++ turnIn(Under("2.0"), "2.1") ++ turnIn(Under("3.0"), "3.2")
      w.payloadsOf(Under("3.0")).collect { case Payload.Heard(t) => t } ==> Vector("noon")
    }

    test(
      "with rooms, a reply in a thread recorded before rooms joins it, said to grit as its root was; a message heard there before is not heard again"
    ) {
      val w = new World(conversations = Conversations.PerRoom)
      val before = w.edge(Conversations.PerThread)
      before.receive(mention("4.0")) ==> true
      before.receive(message("5.0", "standup moved")) ==> true
      w.slack.deliver(message("4.1", "and the date?", Some("4.0"))) ==> true
      w.slack.deliver(message("5.1", "to ten", Some("5.0"))) ==> true
      w.slack.deliver(message("5.0", "standup moved")) ==> true
      w.inbox.started.drop(1) ==> Vector(w.turn("4.0", "4.1"))
      w.heard("5.0").map(_._1) ==> Vector("standup moved", "to ten")
      w.inbox.conversations.all.map(_.origin).filter(o => o == InRoom || o.rolls) ==> Vector.empty
    }

    test(
      "with rooms, replies under grit's post record the post in its room once, as a turn of its own, then each reply in its thread"
    ) {
      val w = new World(conversations = Conversations.PerRoom)
      w.slack.deliver(message("8.0", "morning")) ==> true
      val root = w.post(Asking)
      w.slack.deliver(message("9.1", "why this?", Some(root))) ==> true
      w.slack.deliver(message("9.2", "no idea", Some(root))) ==> true
      w.payloadsOf(InRoom) ==>
        Vector(Payload.Heard("morning"), Payload.Posted("The engine's open issues."))
      w.payloadsOf(Under(root)) ==> Vector(Payload.Heard("why this?"), Payload.Heard("no idea"))
    }

    test(
      "with rooms, grit's post at a channel's top level is a turn of its room once made, and a reply under it records it no second time"
    ) {
      val w = new World(conversations = Conversations.PerRoom)
      val root = w.post(Asking)
      SlackEdge.topLevel(w.inbox, TeamId(Team), Conversations.PerRoom)(
        C,
        Ts(root),
        "The engine's open issues.",
        Asking
      ) ==> Right(())
      w.payloadsOf(InRoom) ==> Vector(Payload.Posted("The engine's open issues."))
      w.slack.deliver(message("9.1", "why this?", Some(root))) ==> true
      w.payloadsOf(InRoom) ==> Vector(Payload.Posted("The engine's open issues."))
      w.payloadsOf(Under(root)) ==> Vector(Payload.Heard("why this?"))
      w.logged ==> Vector.empty
    }

    test(
      "with threads, grit's post at a channel's top level is recorded only when a reply under it arrives"
    ) {
      val w = new World
      val root = w.post(Asking)
      SlackEdge.topLevel(w.inbox, TeamId(Team), Conversations.PerThread)(
        C,
        Ts(root),
        "The engine's open issues.",
        Asking
      ) ==> Right(())
      w.inbox.conversations.all.map(_.origin) ==> Vector.empty
      w.slack.deliver(message("9.1", "why this?", Some(root))) ==> true
      w.written(root).take(1) ==> Vector(Payload.Posted("The engine's open issues."))
    }

    test("with rooms, backfill hears a top-level message in its room and a reply in its thread") {
      val w = new World(conversations = Conversations.PerRoom)
      w.slack.histories = Map(
        C -> Vector(
          Listed(
            Ts("1.0"),
            Some(Ts("1.0")),
            Some(Writer.Person(UserId(Ana))),
            None,
            "is the freeze on?"
          ),
          Listed(Ts("1.1"), Some(Ts("1.0")), Some(Writer.Person(UserId(Ana))), None, "it is")
        )
      )
      w.first.unheard(C, java.time.Instant.EPOCH).flatMap(w.first.backfill) ==> Right(())
      w.payloadsOf(InRoom) ==> Vector(Payload.Heard("is the freeze on?"))
      w.payloadsOf(Under("1.0")) ==> Vector(Payload.Heard("it is"))
      w.first.unheard(C, java.time.Instant.EPOCH) ==> Right(Vector.empty)
    }

    test("heard replies under grit's post record the post once, before the first") {
      val w = new World
      val root = w.post(Asking)
      w.slack.deliver(message("9.1", "why this?", Some(root))) ==> true
      w.slack.deliver(message("9.2", "no idea", Some(root))) ==> true
      w.written(root) ==> Vector(
        Payload.Posted("The engine's open issues."),
        Payload.Heard("why this?"),
        Payload.Heard("no idea")
      )
    }

    test(
      "a reply that begins its thread hears the unheard root first, by its app, its table in its text, when it was said and with nowhere to reply"
    ) {
      // Staff, so an account's principal is the one Slack vouched for: the app's, a program.
      val w = new World(staff = true)
      w.slack.bots = Map(BotId(Webhook) -> BotInfo(None, Some("report-script"), false))
      val blocks = ujson.Arr(
        ujson.Obj(
          "type" -> "section",
          "text" -> ujson.Obj("type" -> "mrkdwn", "text" -> "*Weekly signups*")
        ),
        ujson.Obj(
          "type" -> "table",
          "rows" -> ujson.Arr(
            ujson.Arr(
              ujson.Obj("type" -> "raw_text", "text" -> "Source"),
              ujson.Obj("type" -> "raw_text", "text" -> "Visits")
            ),
            ujson.Arr(
              ujson.Obj("type" -> "raw_text", "text" -> "Search"),
              ujson.Obj("type" -> "raw_text", "text" -> "1,204")
            )
          )
        )
      )
      // Posted while grit was not running, so never heard.
      w.slack.histories = Map(
        C -> Vector(
          Listed(
            Ts("5.0"),
            None,
            Some(Writer.App(BotId(Webhook), None)),
            Some("bot_message"),
            "Weekly signups: Search 1,204 visits",
            Some(ujson.Obj("blocks" -> blocks))
          )
        )
      )
      w.slack.deliver(mentionIn("5.0", "5.1", s"<@$Bot> what drove search?")) ==> true
      w.shareAttested()
      val report = "**Weekly signups**\n\n| Source | Visits |\n|---|---|\n| Search | 1,204 |"
      (
        w.written("5.0"),
        w.heard("5.0"),
        w.dated("5.0").headOption,
        w.reached("5.0").headOption.flatten
      ) ==> (
        Vector(Payload.Heard(report), Payload.Message(Message.User("what drove search?"))),
        Vector((report, Some("report-script (an app)"))),
        Some(java.time.Instant.ofEpochSecond(5)),
        Some(Reach(None, Set.empty))
      )
    }

    test("with rooms, a reply that begins its thread hears the unheard root in its room") {
      val w = new World(conversations = Conversations.PerRoom)
      w.slack.histories = Map(
        C -> Vector(Listed(Ts("5.0"), None, Some(Writer.Person(UserId(Ana))), None, "a person's"))
      )
      w.slack.deliver(mentionIn("5.0", "5.1", s"<@$Bot> and this?")) ==> true
      w.slack.deliver(mentionIn("5.0", "5.2", s"<@$Bot> and that?")) ==> true
      (w.payloadsOf(InRoom), w.payloadsOf(Under("5.0"))) ==> (
        Vector(Payload.Heard("a person's")),
        Vector(
          Payload.Message(Message.User("and this?")),
          Payload.Message(Message.User("and that?"))
        )
      )
    }

    test("an app's message naming grit only in its blocks is said to grit") {
      val w = new World
      w.slack.bots = Map(BotId(Webhook) -> BotInfo(None, Some("report-script"), false))
      val blocks = ujson.Arr(
        ujson.Obj(
          "type" -> "section",
          "text" -> ujson.Obj("type" -> "mrkdwn", "text" -> s"<@$Bot> the nightly report failed")
        )
      )
      w.slack.deliver(webhookPost("2.0", "the nightly report", Some(blocks))) ==> true
      w.written("2.0") ==> Vector(Payload.Message(Message.User("the nightly report failed")))
    }

    test(
      "a message longer than Incoming.MaxChars is stored cut at a line, saying how much was cut, live or listed"
    ) {
      val w = new World
      // 90 lines of 100 characters: the last line break at or before 4,000 ends line 39.
      val long = Vector.fill(90)("x" * 100).mkString("\n")
      val cut =
        long.take(39 * 101 - 1) + s"\n\n[cut: ${long.length - (39 * 101 - 1)} more characters]"
      w.slack.deliver(message("1.0", long)) ==> true
      w.slack.histories = Map(
        C -> Vector(Listed(Ts("2.0"), None, Some(Writer.Person(UserId(Ana))), None, long))
      )
      w.first.unheard(C, java.time.Instant.EPOCH).flatMap(w.first.backfill) ==> Right(())
      (w.written("1.0"), w.written("2.0")) ==> (
        Vector(Payload.Heard(cut)),
        Vector(Payload.Heard(cut))
      )
    }

    test("a reply under grit's own reply records nothing before it") {
      val w = new World
      val reply = w.slack
        .postTopLevel(
          C,
          RichText.render(Markdown.parse("hi")).headOption.getOrElse(sys.error("no post")),
          Tag.Reply("c:0", 0)
        )
        .fold(e => sys.error(e.toString), Ts.value)
      w.slack.deliver(message("9.9", "ok", Some(reply))) ==> true
      w.written(reply) ==> Vector(Payload.Heard("ok"))
    }

    test("a reply whose thread's root Slack will not give is recorded without it, and said") {
      val w = new World
      val root = w.post(Asking)
      w.slack.rootless = Set(Ts(root))
      w.slack.deliver(mentionIn(root, "9.1", "why this?")) ==> true
      w.written(root) ==> Vector(Payload.Message(Message.User("why this?")))
      w.logged ==> Vector(
        s"slack: the root of thread $root not read, so it is not recorded: Unreachable(gone)"
      )
    }

    test("backfill hears a past reply under grit's post after recording the post") {
      val w = new World
      val root = w.post(Asking)
      w.slack.histories = Map(
        C -> Vector(
          Listed(Ts("9.1"), Some(Ts(root)), Some(Writer.Person(UserId(Ana))), None, "why?")
        )
      )
      w.first.unheard(C, java.time.Instant.EPOCH).flatMap(w.first.backfill) ==> Right(())
      w.written(root) ==> Vector(Payload.Posted("The engine's open issues."), Payload.Heard("why?"))
    }

    test("the same message delivered twice (as a mention and as a message) is one turn") {
      val w = new World
      w.slack.deliver(mention("1.0")) ==> true
      w.slack.deliver(message("1.0", s"<@$Bot> is it everything a river should be?")) ==> true
      w.inbox.started ==> Vector(w.turn("1.0", "1.0"))
      w.pending.size ==> 1
    }

    test("another person's mention reaches the store as their name") {
      val w = new World
      w.slack.deliver(mention("1.0", s"<@$Bot> ask <@$Ana>, or <@U999>")) ==> true
      w.stored("1.0", "1.0").map(_._1) ==> Some("ask @Ana Lima, or @U999")
    }

    test("a message's blocks reach the store as markdown, a mention only they hold as a name") {
      val w = new World
      w.slack.names = w.slack.names.updated(UserId(Ben), Some("Ben Okafor"))
      def section(els: ujson.Value*) =
        ujson.Obj("type" -> "rich_text_section", "elements" -> ujson.Arr(els*))
      def rich(els: ujson.Value*) = ujson.Obj("type" -> "rich_text", "elements" -> ujson.Arr(els*))
      def raw(t: String) = ujson.Obj("type" -> "raw_text", "text" -> t)
      val blocks = ujson.Arr(
        rich(
          section(
            ujson.Obj("type" -> "user", "user_id" -> Bot),
            ujson.Obj("type" -> "text", "text" -> " see")
          )
        ),
        ujson.Obj(
          "type" -> "table",
          "rows" -> ujson.Arr(
            ujson.Arr(raw("Who"), raw("Leads")),
            ujson.Arr(rich(section(ujson.Obj("type" -> "user", "user_id" -> Ben))), raw("3"))
          )
        )
      )
      w.slack.deliver(message("1.0", s"<@$Bot> see", extra = Seq("blocks" -> blocks))) ==> true
      w.stored("1.0", "1.0").map(_._1) ==>
        Some("see\n\n| Who | Leads |\n|---|---|\n| @Ben Okafor | 3 |")
    }

    test(
      "a message's author is placed in the zone Slack places them in; one it places nowhere is not"
    ) {
      val w = new World
      w.slack.names = w.slack.names.updated(UserId(Ben), Some("Ben"))
      w.slack.zones = Map(UserId(Ana) -> java.time.ZoneId.of("America/Los_Angeles"))
      w.slack.deliver(mention("1.0")) ==> true
      w.slack.deliver(mention("2.0", user = Ben)) ==> true
      Vector("1.0", "2.0").map(ts =>
        for {
          t <- w.turnOf(ts, ts)
          entry <- w.inbox.entries
            .list(t.conversationId)(using TestTx.fake)
            .toOption
            .flatMap(_.find(_.turnSeq == t.turnSeq))
          zone <- w.inbox.principals.zoneOf(entry.id)(using TestTx.fake).toOption
        } yield zone
      ) ==> Vector(Some(Some(java.time.ZoneId.of("America/Los_Angeles"))), Some(None))
    }

    test(
      "a channel link reaches the store as the channel's name, asked of Slack once, else its id"
    ) {
      val w = new World
      w.slack.channelNames = w.slack.channelNames.updated(ChannelId("C222"), "ops")
      w.slack.unreachable = Set(ChannelId("C333"))
      w.slack.deliver(
        mention("1.0", s"<@$Bot> in <#C222|>, <#C444|named>, <#C555|> or <#C333|>?")
      ) ==> true
      w.stored("1.0", "1.0").map(_._1) ==> Some("in #ops, #named, #C555 or #C333?")
      w.slack.channelNames = w.slack.channelNames.updated(ChannelId("C222"), "renamed")
      w.slack.deliver(mention("2.0", s"<@$Bot> and <#C222>?")) ==> true
      w.stored("2.0", "2.0").map(_._1) ==> Some("and #ops?")
    }

    test(
      "in a thread grit started every message is a turn; elsewhere only a mention, so a thread grit is pulled into has no history"
    ) {
      val w = new World
      w.slack.deliver(mention("1.0")) ==> true
      w.slack.deliver(message("1.1", "and the delta?", Some("1.0"))) ==> true
      w.slack.deliver(message("2.1", "chat", Some("2.0"))) ==> true
      w.slack.deliver(mentionIn("3.0", "3.1")) ==> true
      w.slack.deliver(message("3.2", "more", Some("3.0"))) ==> true
      w.slack.deliver(message("4.0", "hello")) ==> true
      Vector(("1.0", "1.1"), ("2.0", "2.1"), ("3.0", "3.1"), ("3.0", "3.2"), ("4.0", "4.0")).map(
        w.turnOf(_, _).nonEmpty
      ) ==>
        Vector(true, false, true, false, false)
    }

    test(
      "in a channel grit's bot is a member of, a message not addressed to it is heard under the person's name, with no turn, mark or delivery; in one it is not, it is ignored"
    ) {
      val w = new World(reconciled = false)
      w.slack.deliver(message("2.0", "standup moves to 10:00")) ==> true
      w.slack.deliver(message("2.1", "fine by me", Some("2.0"))) ==> true
      w.heard("2.0") ==> Vector(
        ("standup moves to 10:00", Some("Ana Lima")),
        ("fine by me", Some("Ana Lima"))
      )
      (w.turnOf("2.0", "2.0"), w.inbox.started, w.pending, w.slack.reactions) ==>
        (None, Vector.empty, Vector.empty, Set.empty)
      val deaf = new World(reconciled = false)
      deaf.slack.notIn = Set(C)
      deaf.slack.deliver(message("2.0", "standup moves to 10:00")) ==> true
      deaf.slack.deliver(mention("3.0")) ==> true
      (deaf.heard("2.0"), deaf.inbox.conversations.all, deaf.joins.members(Workspace)) ==>
        (Vector.empty, Vector.empty, Right(Vector.empty))
    }

    test(
      "reoffer runs its offer over the member channels, again only once a membership changes, a channel found by a message included; one that fails is said and runs at the next call"
    ) {
      val w = new World(reconciled = false)
      // Appended to by the offers below, each run on this thread.
      @caps.unsafe.untrackedCaptures
      var offered = Vector.empty[Vector[(String, ChannelId)]]
      def offer(answer: Either[String, Unit]): Vector[(String, ChannelId)] -> Either[String, Unit] =
        named => {
          offered :+= named
          answer
        }
      w.first.reoffer(offer(Left("desk gone")))
      w.first.reoffer(offer(Right(())))
      w.first.reoffer(offer(Right(())))
      w.slack.deliver(message("2.0", "standup moves to 10:00")) ==> true
      w.first.reoffer(offer(Right(())))
      w.first.reoffer(offer(Right(())))
      (offered, w.logged.filter(_.contains("slack_post"))) ==> (
        Vector(Vector.empty, Vector.empty, Vector(("standup", C))),
        Vector("slack: slack_post not offered again, tried at the next delivery: desk gone")
      )
    }

    test(
      "a message racing its channel's join records the join first, as of the message, then is heard; with Slack unreachable it is left for Slack to send again"
    ) {
      val w = new World(reconciled = false)
      w.slack.deliver(message("2.0", "standup moves to 10:00")) ==> true
      (w.joins.members(Workspace), w.joins.access(Room), w.heard("2.0").size) ==> (
        Right(Vector(Room -> Membership.Member(Said2, Some(Said2)))),
        Some(RoomAccess.Open),
        1
      )
      val cut = new World(reconciled = false)
      cut.slack.unreachable = Set(C)
      (cut.slack.deliver(message("2.0", "standup moves to 10:00")), cut.heard("2.0")) ==>
        (false, Vector.empty)
    }

    test(
      "grit's bot joining a channel records it a member, its access as Slack reports it, and its messages are heard without asking Slack again"
    ) {
      val w = new World(reconciled = false)
      w.slack.privateChannels = Set(C)
      w.slack.deliver(joined(inviter = "")) ==> true
      // Slack can no longer be asked: a member's message needs no asking.
      w.slack.unreachable = Set(C)
      w.slack.deliver(message("2.0", "standup moves to 10:00")) ==> true
      (w.joins.members(Workspace), w.joins.access(Room), w.heard("2.0").size) ==> (
        Right(Vector(Room -> Membership.Member(JoinedAt, Some(JoinedAt)))),
        Some(RoomAccess.Invited),
        1
      )
    }

    test(
      "a join invited by someone no trusted realm vouches a full member skips its backfill, and says why; by a full member it does not"
    ) {
      val w = new World(reconciled = false, staff = true)
      w.slack.standings = Map(UserId(Ana) -> Standing.Outside)
      w.slack.deliver(joined()) ==> true
      val v = new World(reconciled = false, staff = true)
      v.slack.deliver(joined()) ==> true
      (
        w.joins.members(Workspace),
        w.logged.filter(_.contains("joined")),
        v.joins.members(Workspace)
      ) ==> (
        Right(Vector(Room -> Membership.Member(JoinedAt, None))),
        Vector(
          s"slack: grit's bot joined #standup (C123ABC456); what was said before is not heard: slack:$Team/$Ana invited it, whom no trusted realm vouches a full member"
        ),
        Right(Vector(Room -> Membership.Member(JoinedAt, Some(JoinedAt))))
      )
    }

    test("a leave stops the next message in its channel from being heard") {
      val w = new World(reconciled = false)
      w.slack.deliver(joined()) ==> true
      w.slack.deliver(message("2.0", "before")) ==> true
      w.slack.deliver(memberLeft()) ==> true
      // Slack would deliver no more; were it to, it no longer says the bot is in the channel.
      w.slack.notIn = Set(C)
      w.slack.deliver(message("3.0", "after")) ==> true
      (w.heard("2.0").size, w.heard("3.0"), w.joins.members(Workspace)) ==>
        (1, Vector.empty, Right(Vector.empty))
    }

    test(
      "a join reported after a leave it was made before changes nothing: the channel stays unheard"
    ) {
      val w = new World(reconciled = false)
      w.slack.deliver(botLeft()) ==> true
      w.slack.deliver(joined(eventTs = Some("1515449500.000000"))) ==> true
      w.slack.notIn = Set(C)
      w.slack.deliver(message("2.0", "hello")) ==> true
      (w.joins.members(Workspace), w.heard("2.0")) ==> (Right(Vector.empty), Vector.empty)
    }

    test(
      "a join hears what was said in the days before it, its newest messages at most, each at its own time and never answered, and is marked done; a join again while a member hears nothing more"
    ) {
      val w = new World(reconciled = false)
      w.slack.histories = Map(C -> History)
      w.slack.deliver(joined(inviter = "")) ==> true
      val first = w.first.backfillJoins(OneDayTwo, () => false)
      val heard = w.heard(Asked)
      w.slack.deliver(joined(inviter = "", eventTs = Some("1515449650.000000"))) ==> true
      (
        first,
        w.first.backfillJoins(OneDayTwo, () => false),
        heard,
        Vector(Older, TooOld, After).map(w.heard),
        w.dated(Asked),
        w.reached(Asked),
        (w.inbox.started, w.pending, w.slack.posts, w.slack.reactions),
        w.joins.members(Workspace),
        w.logged.filter(_.contains("before grit's bot joined"))
      ) ==> (
        Right(1),
        Right(0),
        Vector(("is the freeze on Thursday?", Some("Ana Lima")), ("it is", Some("Ana Lima"))),
        Vector(Vector(), Vector(), Vector()),
        Vector(Instant.ofEpochSecond(1515449300L), Instant.ofEpochSecond(1515449500L)),
        Vector(Some(Reach.Nowhere), Some(Reach.Nowhere)),
        (Vector(), Vector(), Vector(), Set()),
        Right(Vector(Room -> Membership.Member(JoinedAt, None))),
        Vector("slack: heard 2 messages said in #standup (C123ABC456) before grit's bot joined")
      )
      w.heard(Asked) ==> heard
    }

    test(
      "a backfill stopped between messages leaves its join pending, and the next one hears the rest, each message once"
    ) {
      val w = new World(reconciled = false)
      w.slack.histories = Map(C -> History)
      w.slack.deliver(joined(inviter = "")) ==> true
      val asked = new java.util.concurrent.atomic.AtomicInteger
      val stopped = w.first.backfillJoins(OneDayTwo, () => asked.incrementAndGet() > 1)
      val part = (w.heard(Asked).map(_._1), w.joins.members(Workspace))
      (stopped, part, w.first.backfillJoins(OneDayTwo, () => false), w.heard(Asked).map(_._1)) ==>
        (
          Right(0),
          (
            Vector("is the freeze on Thursday?"),
            Right(Vector(Room -> Membership.Member(JoinedAt, Some(JoinedAt))))
          ),
          Right(1),
          Vector("is the freeze on Thursday?", "it is")
        )
    }

    test(
      "a join made while the day's spend is over the cap, or after the joins a day allows were backfilled, hears nothing, is marked done, and says why"
    ) {
      val cap = DailyCap.of("1").fold(e => throw new java.lang.AssertionError(e), identity)
      val w = new World(Budget(ZoneOffset.UTC, Some(cap)), reconciled = false)
      w.slack.histories = Map(C -> History)
      w.spend("1.00")
      w.slack.deliver(joined(inviter = "")) ==> true
      val Ops = ChannelId("C222")
      val v = new World(reconciled = false)
      v.slack.channelNames = v.slack.channelNames.updated(Ops, "ops")
      v.slack.histories = Map(C -> History, Ops -> History)
      v.slack.deliver(joined(inviter = "")) ==> true
      v.slack.deliver(
        joined(channel = "C222", inviter = "", eventTs = Some("1515449610.000000"))
      ) ==> true
      val once = Backfill.of(1, 2, 1).fold(e => throw new java.lang.AssertionError(e), identity)
      (
        w.first.backfillJoins(OneDayTwo, () => false),
        w.heard(Asked),
        w.joins.members(Workspace),
        w.logged.filter(_.contains("before grit's bot joined")),
        v.first.backfillJoins(once, () => false),
        v.heard(Asked).size,
        v.inbox.conversations.all.count(_.origin.room == Origin.channel(Team, "C222")),
        v.joins.members(Workspace).map(_.map(_._2)),
        v.logged.filter(_.contains("before grit's bot joined"))
      ) ==> (
        Right(1),
        Vector(),
        Right(Vector(Room -> Membership.Member(JoinedAt, None))),
        Vector(
          "slack: what was said in #standup (C123ABC456) before grit's bot joined is not heard: the day's spend, $1, has reached its cap, $1"
        ),
        Right(2),
        2,
        0,
        Right(
          Vector(
            Membership.Member(JoinedAt, None),
            Membership.Member(Instant.ofEpochSecond(1515449610L), None)
          )
        ),
        Vector(
          "slack: heard 2 messages said in #standup (C123ABC456) before grit's bot joined",
          "slack: what was said in #ops (C222) before grit's bot joined is not heard: 1 joins were backfilled in the day before it, the most a day allows"
        )
      )
    }

    test(
      "the review's channel is never heard nor recorded a member, its mentions not taken either"
    ) {
      val w = new World(reconciled = false, review = Some(Review))
      w.slack.deliver(joined()) ==> true
      w.slack.deliver(message("2.0", "standup moves to 10:00")) ==> true
      w.slack.deliver(mention("3.0")) ==> true
      (w.heard("2.0"), w.inbox.conversations.all, w.joins.members(Workspace)) ==>
        (Vector.empty, Vector.empty, Right(Vector.empty))
    }

    test("a mention in a quiet room is still a turn") {
      val w = new World
      w.inbox.quiet(Room)
      w.slack.deliver(mention("3.0")) ==> true
      (w.turnOf("3.0", "3.0").toVector, w.inbox.started.size) ==> (w.inbox.started, 1)
    }

    test(
      "in a private channel grit's bot is a member of, recorded invited, a message is heard and a mention is a turn, as in a public one"
    ) {
      val w = new World(reconciled = false)
      w.slack.privateChannels = Set(C)
      w.first.reconcile() ==> Right(())
      val inPrivate = Seq("channel_type" -> ujson.Str("group"))
      w.slack.deliver(message("2.0", "standup moves to 10:00", extra = inPrivate)) ==> true
      w.slack.deliver(mention("3.0")) ==> true
      (
        w.joins.access(Room),
        w.heard("2.0"),
        w.turnOf("3.0", "3.0").toVector == w.inbox.started,
        w.inbox.started.size
      ) ==> (
        Some(RoomAccess.Invited),
        Vector(("standup moves to 10:00", Some("Ana Lima"))),
        true,
        1
      )
    }

    test(
      "a mention in a heard thread is one turn, and the replies after it without a mention are still heard"
    ) {
      val w = new World
      w.slack.deliver(message("3.0", "is the freeze on Thursday?")) ==> true
      w.slack.deliver(mentionIn("3.0", "3.1")) ==> true
      w.slack.deliver(message("3.2", "it is", Some("3.0"))) ==> true
      w.inbox.started ==> Vector(w.turn("3.0", "3.1"))
      w.heard("3.0").map(_._1) ==> Vector("is the freeze on Thursday?", "it is")
    }

    test(
      "a message in a conversation that is not a channel, or a bot's, is ignored and acknowledged"
    ) {
      val w = new World(reconciled = false)
      w.slack.directs = Set(C)
      w.slack.deliver(mention("1.0")) ==> true
      w.slack.deliver(message("6.0", "overheard in private")) ==> true
      (w.heard("6.0"), w.turnOf("1.0", "1.0"), w.inbox.started) ==> (
        Vector.empty,
        None,
        Vector.empty
      )
      // A public channel's bot, in a world of its own: a cached answer that C is not a channel
      // would drop the bot's messages for the wrong reason.
      val b = new World
      b.slack.deliver(message("5.0", s"<@$Bot> hi", user = Bot)) ==> true
      b.slack.deliver(message("5.1", "a bot's aside", user = Bot)) ==> true
      // As Slack sends grit's own post that names grit: an app_mention from its bot.
      b.slack.deliver(botPost("5.2", s"<@$Bot> the build is green", mention = true)) ==> true
      (b.heard("5.1"), b.heard("5.2"), b.turnOf("5.0", "5.0"), b.turnOf("5.2", "5.2")) ==>
        (Vector.empty, Vector.empty, None, None)
      (b.inbox.conversations.all, b.inbox.started) ==> (Vector.empty, Vector.empty)
    }

    test(
      "over the day's cap a new message is not recorded, is told the refusal once in its thread, unmarked, and acknowledged"
    ) {
      val cap = DailyCap.of("1").fold(e => throw new java.lang.AssertionError(e), identity)
      val w = new World(Budget(ZoneOffset.UTC, Some(cap)))
      w.spend("1.00")
      w.slack.deliver(mention("1.0")) ==> true
      // Delivered again, as after a crash between the post and the acknowledgement.
      w.slack.deliver(mention("1.0")) ==> true
      w.turnOf("1.0", "1.0") ==> None
      w.slack.posts.map(p => (p.thread, p.post.fallback, p.tag)) ==>
        Vector((Ts("1.0"), Budget.Refusal, Tag.Refused(Ts("1.0"))))
      (w.slack.reactions, w.pending, w.inbox.started) ==> (Set.empty, Vector.empty, Vector.empty)
    }

    test(
      "a direct message is a turn of its thread in its author's direct room, written through their account, started, awaited in its thread and marked"
    ) {
      val w = new World
      w.slack.deliver(direct("9.0", "what am I cleared for?")) ==> true
      val dm = Origin.Direct(TestAccounts.sourced(s"slack:$Team/$Ana"), "9.0")
      val t = w.inbox
        .ingested(dm, SourceId("9.0"))
        .toOption
        .flatten
        .getOrElse(throw new java.lang.AssertionError("not recorded"))
      val entries =
        w.inbox.entries.list(t.conversationId)(using TestTx.fake).getOrElse(Vector.empty)
      (
        entries.map(_.payload),
        entries.map(e => w.inbox.principals.author(e.id)),
        w.inbox.started,
        w.pending.map(p => (p.turn, p.to)),
        w.slack.reactions
      ) ==> (
        Vector(Payload.Message(Message.User("what am I cleared for?"))),
        Vector(Some(TestAccounts.account(s"slack:$Team/$Ana"))),
        Vector(t),
        Vector((t, s"$AnasDm/9.0/9.0")),
        Set((ChannelId(AnasDm), Ts("9.0"), "eyes"))
      )
    }

    test(
      "a direct message, a mention and a heard reply are each recorded with the link that opens it in Slack"
    ) {
      val w = new World
      w.slack.deliver(direct("9.0", "what is my first message's id?")) ==> true
      w.slack.deliver(message("2.0", s"<@$Bot> is the deploy done?")) ==> true
      w.slack.deliver(message("2.1", "yes", Some("2.0"))) ==> true
      val dm = Origin.Direct(TestAccounts.sourced(s"slack:$Team/$Ana"), "9.0")
      (w.linked(dm), w.linked(w.origin("2.0"))) ==> (
        Vector(Some(s"https://acme.slack.com/archives/$AnasDm/p90")),
        Vector(
          Some("https://acme.slack.com/archives/C123ABC456/p20"),
          Some("https://acme.slack.com/archives/C123ABC456/p21?thread_ts=2.0&cid=C123ABC456")
        )
      )
    }

    test(
      "a direct message in a sealed thread is told so once in its thread, recorded nowhere, and a redelivery posts nothing more"
    ) {
      val w = new World
      val dm: Origin.Direct = Origin.Direct(TestAccounts.sourced(s"slack:$Team/$Ana"), "9.0")
      w.inbox.refusing = Some(InboxError.Sealed(dm))
      w.slack.deliver(direct("9.1", "and another", Some("9.0"))) ==> true
      w.slack.deliver(direct("9.1", "and another", Some("9.0"))) ==> true
      (
        w.inbox.recorded(dm, Set(SourceId("9.1"))),
        w.slack.posts.map(p => (p.channel, p.thread, p.post.fallback, p.tag)),
        w.slack.reactions,
        w.inbox.started
      ) ==> (
        Right(Set()),
        Vector(
          (ChannelId(AnasDm), Ts("9.0"), InboxError.SealedReply, Tag.Refused(Ts("9.1")))
        ),
        Set(),
        Vector()
      )
    }

    test(
      "a direct message is a turn at its author's clearance as Slack attests them: a full member of the team at its members' grant, a guest at public"
    ) {
      val w = new World(staff = true)
      w.slack.standings = Map(UserId(Ben) -> grit.core.identity.Standing.Outside)
      w.slack.deliver(direct("9.0", "hello")) ==> true
      w.slack.deliver(direct("9.0", "hello", user = Ben)) ==> true
      val dms =
        Vector(Ana, Ben).map(u => Origin.Direct(TestAccounts.sourced(s"slack:$Team/$u"), "9.0"))
      (
        dms.map(dm => w.inbox.ingested(dm, SourceId("9.0")).map(_.nonEmpty)),
        dms.map(dm => w.inbox.conversations.all.filter(_.origin == dm).map(_.label))
      ) ==> (
        Vector(Right(true), Right(true)),
        Vector(Vector(StaffGrant), Vector(grit.core.visibility.Label.Public))
      )
    }

    test(
      "an app's mention of grit starts a turn as a person's does, believed at member when grit's own team installed it and at outside when another did, its writer named as an app"
    ) {
      val w = new World(staff = true)
      w.slack.names = w.slack.names + (UserId(AppUser) -> Some("deploy-bot"))
      w.slack.standings = Map(UserId(AppUser) -> Standing.Automated)
      w.slack.deliver(appPost("1.0", s"<@$Bot> deployed", mention = true)) ==> true
      w.slack.deliver(
        appPost("2.0", s"<@$Bot> deployed", mention = true, team = "T0THEIRS")
      ) ==> true
      w.slack.bots = Map(BotId(Webhook) -> BotInfo(None, Some("report-script"), false))
      w.slack.deliver(webhookPost("3.0", "the nightly report")) ==> true
      w.shareAttested()
      (
        Vector("1.0", "2.0").map(ts =>
          w.turnOf(ts, ts).map(t => w.inbox.entries.believed(t)(using TestTx.fake))
        ),
        w.stored("1.0", "1.0").flatMap(_._2),
        w.heard("3.0")
      ) ==> (
        Vector(
          Some(Right(grit.core.visibility.Integrity.Member)),
          Some(Right(grit.core.visibility.Integrity.Outside))
        ),
        Some("deploy-bot (an app)"),
        Vector(("the nightly report", Some("report-script (an app)")))
      )
    }

    test("a message the database cannot record is not acknowledged, so Slack sends it again") {
      val w = new World
      w.inbox.down = true
      w.slack.deliver(mention("1.0")) ==> false
      w.inbox.down = false
      w.slack.deliver(mention("1.0")) ==> true
      w.inbox.started.size ==> 1
    }

    test("a finished turn's reply is posted once in its thread, with its tag, and :eyes: removed") {
      val w = new World
      w.slack.deliver(mention("1.0"))
      val t = w.turn("1.0", "1.0")
      w.first.deliver() ==> Right(0)
      w.inbox.finish(t, Some(reply("**Places** are where")), "replied")
      w.first.deliver() ==> Right(1)
      w.first.deliver() ==> Right(0)
      w.slack.posts.map(p => (p.channel, p.thread, p.tag, p.post.fallback)) ==>
        Vector((C, Ts("1.0"), tag(t, 0), "Places are where"))
      (w.slack.reactions, w.pending) ==> (Set.empty, Vector.empty)
    }

    test(
      "a part left posting by a crash is looked for by its tag, and posted again only if Slack lacks it"
    ) {
      val w = new World
      w.slack.deliver(mention("1.0"))
      w.slack.deliver(mention("2.0"))
      val (one, two) = (w.turn("1.0", "1.0"), w.turn("2.0", "2.0"))
      w.inbox.finish(one, Some(reply("one")), "replied")
      w.inbox.finish(two, Some(reply("two")), "replied")
      val _ = w.deliveries.posting(one, 0)(using TestTx.fake)
      val _ = w.deliveries.posting(two, 0)(using TestTx.fake)
      // The crash came after Slack took the first post, and before it took the second.
      val _ = w.slack.post(
        C,
        Ts("1.0"),
        grit.slack.text.RichText.render(grit.prose.markdown.Markdown.parse("one")).head,
        tag(one, 0)
      )
      w.first.deliver() ==> Right(2)
      w.slack.posts.map(p => (p.thread, p.post.fallback)) ==> Vector(
        (Ts("1.0"), "one"),
        (Ts("2.0"), "two")
      )
    }

    test(
      "a reply answered above standard is noted as the deployment chose: its strength, or its strength and spend"
    ) {
      val notes = Vector(ReplyNote.Strength, ReplyNote.StrengthAndCost).map { chosen =>
        val w = new World(note = chosen)
        w.slack.deliver(mention("1.0"))
        val t = w.turn("1.0", "1.0")
        w.answered(t, Some(Grade.Strong), "0.0042")
        w.inbox.finish(t, Some(reply("hi")), "replied")
        w.first.deliver() ==> Right(1)
        w.slack.posts.map(p => (p.post.fallback, noteOf(p.post)))
      }
      notes ==> Vector(
        Vector(("hi", Some("strong · test/model at Fireworks"))),
        Vector(("hi", Some("strong · 0.42¢ · test/model at Fireworks")))
      )
    }

    test("a reply answered above standard with the note off is not noted") {
      val w = new World(note = ReplyNote.Off)
      w.slack.deliver(mention("1.0"))
      val t = w.turn("1.0", "1.0")
      w.answered(t, Some(Grade.Strong), "0.0042")
      w.inbox.finish(t, Some(reply("hi")), "replied")
      w.first.deliver() ==> Right(1)
      w.slack.posts.map(p => (p.post.fallback, noteOf(p.post))) ==> Vector(("hi", None))
    }

    test("a reply whose spend cannot be read is posted without its note, which is said") {
      val w = new World(note = ReplyNote.StrengthAndCost, spendReadable = false)
      w.slack.deliver(mention("1.0"))
      val t = w.turn("1.0", "1.0")
      w.answered(t, Some(Grade.Strong), "0.0042")
      w.inbox.finish(t, Some(reply("hi")), "replied")
      w.logged = Vector.empty
      w.first.deliver() ==> Right(1)
      w.slack.posts.map(p => (p.post.fallback, noteOf(p.post))) ==> Vector(("hi", None))
      w.logged ==> Vector("slack: c1:0 posted without its note: DatabaseError(down)")
    }

    test("a post Slack refuses leaves its part posting, and the next pass finishes it") {
      val w = new World
      w.slack.deliver(mention("1.0"))
      val t = w.turn("1.0", "1.0")
      w.inbox.finish(t, Some(reply("hi")), "replied")
      w.slack.down = true
      w.first.deliver() ==> Right(0)
      w.pending.map(_.parts) ==> Vector(Map(0 -> Part.Posting))
      w.slack.down = false
      w.first.deliver() ==> Right(1)
      w.slack.posts.map(_.post.fallback) ==> Vector("hi")
    }

    test("a turn that ends with no reply posts one line saying grit could not answer, and why") {
      val w = new World
      w.slack.deliver(mention("1.0"))
      w.inbox.finish(w.turn("1.0", "1.0"), None, "failed: the model is down")
      w.first.deliver() ==> Right(1)
      w.slack.posts.map(_.post.fallback) ==> Vector(
        "grit could not answer: failed: the model is down"
      )
    }

    test("a reply awaited at an address grit did not write is said once, and no longer pending") {
      val w = new World
      val t = w.named("2.0")
      w.deliveries.await(t, "elsewhere")(using TestTx.fake) ==> Right(())
      w.inbox.finish(t, Some(reply("We moved it to Thursday.")), "posted")
      val passes = (w.first.deliver(), w.first.deliver())
      w.logged ==> Vector(
        s"slack: ${grit.core.id.WorkflowId.value(t.workflowId)} awaited at an address grit did not write: elsewhere"
      )
      w.deliveries.pending()(using TestTx.fake) ==> Right(Vector.empty)
      passes ==> (Right(1), Right(0))
    }

    test(
      "an edge starting up starts every unfinished turn again on its first pass, and only then"
    ) {
      val w = new World
      w.slack.deliver(mention("1.0"))
      val t = w.turn("1.0", "1.0")
      w.inbox.started =
        Vector.empty // the start was lost, as a crash between ingest and start loses it
      val restarted = w.edge()
      restarted.deliver() ==> Right(0)
      w.inbox.started ==> Vector(t)
      w.inbox.started = Vector.empty
      restarted.deliver() ==> Right(0)
      w.inbox.started ==> Vector.empty
    }

    test(
      "an edge starting up never starts a scheduled run, whose start is the clock's, and posts its reply once the run ends"
    ) {
      val w = new World
      val slot = Slot(
        ScheduleId
          .declared(Declarer.Deployment, ScheduleKey.of("standup").fold(sys.error, identity)),
        java.time.Instant.parse("2026-10-07T09:00:00Z")
      )
      val run = w.inbox
        .ingest(
          slot.origin(JobName.of("remind").fold(sys.error, identity)),
          Slot.source(1),
          Message.User("due"),
          Account.Grit,
          None
        )
        .fold(e => throw new java.lang.AssertionError(e.toString), identity)
      TestJot().write(Subject.Turn(run))(w.deliveries.await(run, "C123ABC456/5.0/5.0")) ==> Right(
        ()
      )
      val restarted = w.edge()
      restarted.deliver() ==> Right(0)
      w.inbox.finish(run, Some(reply("standup in ten")), "replied")
      restarted.deliver() ==> Right(1)
      (w.inbox.started, w.logged, w.slack.posts.map(_.post.fallback)) ==>
        (Vector.empty, Vector.empty, Vector("standup in ten"))
    }
  }
}
