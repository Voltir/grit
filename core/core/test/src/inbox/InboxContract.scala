package grit.core.inbox

import java.time.{Instant, ZoneOffset}

import grit.core.act.Delegation
import grit.core.agent.{SubagentFixtures, Subagents, WorkBrief}
import grit.core.approval.Approval
import grit.core.id.{
  AgentType,
  CallSlot,
  ConversationId,
  Declarer,
  DocumentVersionId,
  EntryId,
  Href,
  PluginName,
  ScheduleId,
  ScheduleKey,
  SourceId,
  ToolCallId,
  TurnRef,
  TurnSeq
}
import grit.core.identity.{Account, Domain, Email, Realm, Standing, TestAccounts, Vouched}
import grit.core.job.JobTests.{Count, Counting}
import grit.core.job.ScheduleContract.hour
import grit.core.job.{Declared, Ending, Schedule, Slot, SlotRule}
import grit.core.message.{Cost, Message, SpendCap}
import grit.core.occasion.{Occasion, OccasionBrief, OccasionKey, TestOccasions}
import grit.core.period.{Period, PeriodState}
import grit.core.place.{Place, Repository, WorkName}
import grit.core.speech.{Reach, ReplyTo}
import grit.core.spend.{Budget, DailyCap}
import grit.core.store.CheckoutState.Unread
import grit.core.store.{CheckoutState, Origin, Payload, StoreError, TestWentOn, WentOn}
import grit.core.visibility.{
  Cap,
  Classification,
  Clearance,
  Compartments,
  Grant,
  Group,
  Integrity,
  Label,
  Labelled,
  Level,
  RoomLabels,
  TestLabels,
  Visibility
}

import utest.*

/** What every [[Inbox]] keeps of recording messages and reading a turn's progress, run
  * against the in-memory fake in core and SqlInbox in grit.dbos.
  */
abstract class InboxContract extends TestSuite {

  /** Runs `body` over a store holding nothing from the origins these tests use, with its
    * inbox, taking new messages as `budget` allows and labelling rooms as `visibility` does,
    * and the [[InboxContract.Store]] under it.
    */
  protected def withInbox[A](budget: Budget, visibility: Visibility)(
      body: (Inbox, InboxContract.Store^) => A
  ): A

  /** As [[withInbox]], over one store twice: `before` runs with its inbox under `was`; that
    * inbox is closed and opened again under `now`, as a restart under a changed deployment is,
    * and `after` runs with it, given what `before` returned.
    */
  protected def reopening[A, B](budget: Budget, was: Visibility, now: Visibility)(
      before: (Inbox, InboxContract.Store^) => A
  )(after: (A, Inbox, InboxContract.Store^) => B): B

  /** [[withInbox]] under the shipped visibility: every room public. */
  private def withInbox[A](budget: Budget)(body: (Inbox, InboxContract.Store^) => A): A =
    withInbox(budget, Visibility.Shipped)(body)

  private val Uncapped = Budget(ZoneOffset.UTC, None)

  private def said(text: String): Message.User = Message.User(text)

  /** When the heard messages below were said, days before any test runs. */
  private val Said = Instant.parse("2026-09-26T10:00:00Z")

  /** When the posts below were made, before anything was said under them. */
  private val PostedAt = Instant.parse("2026-09-25T09:00:00Z")

  /** The call the posts below were made by: one of another conversation's turns. */
  private val Asking: CallSlot =
    CallSlot
      .of(TurnRef(ConversationId("0190a000-0000-7000-8000-000000000001"), TurnSeq.First), 0, 1)
      .getOrElse(throw new java.lang.AssertionError("a slot at 0, 1 reads"))

  /** An ask's `until` no test reaches. */
  private val Later: Instant = Instant.parse("2999-01-01T00:00:00Z")

  private val remind = new Counting("remind")

  /** A declared schedule of `remind`, keyed `key`, its slots `rule`. */
  private def declared(key: String, rule: SlotRule): (Declarer, Declared[Count]) =
    (
      Declarer.Deployment,
      Declared(ScheduleKey.of(key).fold(sys.error, identity), remind, rule, Count(1))
    )

  private def scheduled(key: String): ScheduleId =
    ScheduleId.declared(Declarer.Deployment, ScheduleKey.of(key).fold(sys.error, identity))

  /** When the slots below are due. */
  private val Due = Instant.parse("2026-10-07T09:00:00Z")

  private val ConfidentialTrial = Label.at(Level.Confidential, TestLabels.trial)

  private val Internal = Label.at(Level.Internal)

  /** The claimed email the linked accounts below share. */
  private val Shared: Email =
    Email.of("dana@example.com").fold(e => throw new java.lang.AssertionError(e), identity)

  /** [[TestLabels.trial]] declared and every room internal; `trial` naming `named`, cleared
    * confidential·trial, and [[InboxContract.T1]]'s full members, `members`, cleared internal.
    */
  private def naming(named: Set[Account]): Visibility =
    (for {
      compartments <- Compartments.of(Vector(TestLabels.trial)).left.map(_.toString)
      rooms <- RoomLabels
        .of(Vector.empty, Labelled.Mapped(Internal))
        .left
        .map(_.toString)
      v <- Visibility
        .of(
          compartments,
          rooms,
          Vector(
            Group(TestLabels.group("trial"), named),
            Group(TestLabels.group("members"), Set.empty, Set(InboxContract.T1))
          ),
          Vector(
            Grant(TestLabels.group("trial"), ConfidentialTrial),
            Grant(TestLabels.group("members"), Internal)
          )
        )
        .left
        .map(_.toString)
    } yield v).fold(e => throw new java.lang.AssertionError(e), identity)

  /** A turn `started` names, and the slot. */
  private def begun(started: Either[InboxError, Slotted]): (TurnRef, Slot) =
    started match {
      case Right(Slotted.Started(turn, slot)) => (turn, slot)
      case other => throw new java.lang.AssertionError(s"not started: $other")
    }

  val tests = Tests {
    test(
      "a due slot starts as its job's run: the first turn of its slot's conversation, opened with its opening, at that version's source; one not due, or never declared, is idle"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val now = Due.plusSeconds(60)
        store.declare(
          Vector(
            declared("start-due", SlotRule.Once(Due, hour)),
            declared("start-later", SlotRule.Once(Due.plusSeconds(3600), hour))
          ),
          Due
        )
        val slot = Slot(scheduled("start-due"), Due)
        val origin = slot.origin(remind.name)
        Vector("start-later", "never").map(k => inbox.startSlot(scheduled(k), Some(1), now)) ==>
          Vector(Right(Slotted.Idle), Right(Slotted.Idle))
        val (turn, started) = begun(inbox.startSlot(slot.schedule, Some(1), now))
        (started, turn.turnSeq) ==> (slot, TurnSeq.First)
        inbox.ingested(origin, SourceId("v1")) ==> Right(Some(turn))
        store.written(origin) ==> Vector(
          (Payload.Message(Message.User("Scheduled run of remind, due 2026-10-07 09:00 UTC")), None)
        )
        store.schedule(slot.schedule).map(_.ended) ==> Some(None)
      }
    }

    test(
      "a once slot more than its grace past is missed, with or without its job, and its schedule ends missed, never run"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        store.declare(
          Vector(
            declared("missed-job", SlotRule.Once(Due, hour)),
            declared("missed-jobless", SlotRule.Once(Due, hour))
          ),
          Due
        )
        val late = Due.plusSeconds(3601)
        val keys = Vector("missed-job", "missed-jobless")
        keys.zip(Vector(Some(1), None)).map((k, v) => inbox.startSlot(scheduled(k), v, late)) ==>
          keys.map(k => Right(Slotted.Missed(Slot(scheduled(k), Due))))
        keys.map(k => store.schedule(scheduled(k)).flatMap(_.ended)) ==>
          Vector(Some(Ending.Missed), Some(Ending.Missed))
        keys.map(k => store.exists(Slot(scheduled(k), Due).origin(remind.name))) ==>
          Vector(false, false)
      }
    }

    test(
      "a run that ended without a reply fails: a once schedule ends failed, a recurrence goes on to its next slot"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val daily = SlotRule.Daily(java.time.LocalTime.of(9, 0), ZoneOffset.UTC)
        store.declare(
          Vector(declared("fail-once", SlotRule.Once(Due, hour)), declared("fail-daily", daily)),
          Due.minusSeconds(60)
        )
        val keys = Vector("fail-once", "fail-daily")
        val turns = keys.map(k => begun(inbox.startSlot(scheduled(k), Some(1), Due))._1)
        turns.foreach(store.end)
        val after = Due.plusSeconds(60)
        keys.map(k => inbox.startSlot(scheduled(k), Some(1), after)) ==>
          keys.map(k => Right(Slotted.Failed(Slot(scheduled(k), Due))))
        keys.map(k => store.schedule(scheduled(k)).flatMap(_.ended)) ==>
          Vector(Some(Ending.Failed), None)
        val mine = keys.map(scheduled).toSet
        (
          store.waiting(after).filter(mine),
          store.waiting(Due.plusSeconds(86400)).filter(mine)
        ) ==> (Vector(), Vector(scheduled("fail-daily")))
      }
    }

    test(
      "a once schedule declared again after its run replied while undeclared ends ran, its slot never run again"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val slot = Slot(scheduled("revived"), Due)
        store.declare(Vector(declared("revived", SlotRule.Once(Due, hour))), Due)
        val _ = begun(inbox.startSlot(slot.schedule, Some(1), Due))
        store.declare(Vector(), Due.plusSeconds(1))
        store.replied(slot, 1, Due.plusSeconds(1))
        store.declare(Vector(declared("revived", SlotRule.Once(Due, hour))), Due.plusSeconds(2))
        inbox.startSlot(slot.schedule, Some(1), Due.plusSeconds(3)) ==> Right(Slotted.Ran(slot))
        store.schedule(slot.schedule).flatMap(_.ended) ==> Some(Ending.Ran)
        inbox.startSlot(slot.schedule, Some(1), Due.plusSeconds(4)) ==> Right(Slotted.Idle)
        store.written(slot.origin(remind.name)).size ==> 1
      }
    }

    test(
      "a slot's run is never started as a turn: startTurn refuses it, naming its slot, while a one-shot run's turn starts"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        store.declare(Vector(declared("start-turn", SlotRule.Once(Due, hour))), Due)
        val (run, slot) = begun(inbox.startSlot(scheduled("start-turn"), Some(1), Due))
        val oneShot = inbox.ingest(
          Origin.Task("remind", "main"),
          SourceId("m1"),
          said("once"),
          Account.Local,
          None
        )
        (oneShot.flatMap(inbox.startTurn), inbox.startTurn(run)) ==>
          (Right(()), Left(InboxError.SlotRun(slot)))
      }
    }

    test("ingested: the turn a message was recorded as; none for one never recorded") {
      withInbox(Uncapped) { (inbox, _) =>
        val here = Origin.Task("inbox", "ingested")
        val there = Origin.Task("inbox", "elsewhere")
        val turn = inbox.ingest(here, SourceId("m1"), said("one"), Account.Local, None)
        inbox.ingested(here, SourceId("m1")) ==> turn.map(Some(_))
        inbox.ingested(here, SourceId("m2")) ==> Right(None)
        inbox.ingested(there, SourceId("m1")) ==> Right(None)
      }
    }

    test("recorded names the sources heard or ingested from an origin, and no others") {
      withInbox(Uncapped) { (inbox, _) =>
        val here = Origin.Task("inbox", "recorded")
        val there = Origin.Task("inbox", "recorded-elsewhere")
        val asked = Set(SourceId("m1"), SourceId("m2"), SourceId("m3"))
        inbox.recorded(here, asked) ==> Right(Set.empty)
        inbox.ingest(here, SourceId("m1"), said("one"), Account.Local, None)
        inbox.hear(here, SourceId("m2"), "two", Account.Local, Said, Reach.Nowhere, None) ==> Right(
          ()
        )
        inbox.hear(
          there,
          SourceId("m3"),
          "three",
          Account.Local,
          Said,
          Reach.Nowhere,
          None
        ) ==> Right(())
        inbox.recorded(here, asked) ==> Right(Set(SourceId("m1"), SourceId("m2")))
      }
    }

    test("ingest: the same source is the same turn, a new one the next turn") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "same-source")
        val first = inbox.ingest(here, SourceId("m1"), said("one"), Account.Local, None)
        val again =
          inbox.ingest(here, SourceId("m1"), said("one, redelivered"), Account.Local, None)
        val second = inbox.ingest(here, SourceId("m2"), said("two"), Account.Local, None)
        (first.map(_.turnSeq), again, second.map(_.turnSeq)) ==>
          (Right(TurnSeq.First), first, Right(TurnSeq.First.next))
        store.written(here).map(_._1) ==> Vector(
          Payload.Message(said("one")),
          Payload.Message(said("two"))
        )
      }
    }

    test("ingest opens a conversation's first period, and after a close the next, at its turn") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "periods")
        val one = inbox.ingest(here, SourceId("p1"), said("one"), Account.Local, None)
        store.periods(here).map(p => (p.first, p.state)) ==>
          Vector((TurnSeq.First, PeriodState.Open))
        one.foreach(store.close)
        val two = inbox.ingest(here, SourceId("p2"), said("two"), Account.Local, None)
        two.map(_.turnSeq) ==> Right(TurnSeq.First.next)
        store.periods(here).map(p => (p.first, p.state == PeriodState.Open)) ==>
          Vector((TurnSeq.First, false), (TurnSeq.First.next, true))
      }
    }

    test("an ingested message records who wrote it, and a redelivery by another keeps the first") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "authors")
        val ana = TestAccounts.account("task:ana")
        val bo = TestAccounts.account("task:bo")
        store.name(ana, "Ana")
        store.name(bo, "Bo")
        inbox.ingest(here, SourceId("a1"), said("one"), ana, None)
        inbox.ingest(here, SourceId("a1"), said("one"), bo, None)
        store.written(here) ==> Vector((Payload.Message(said("one")), Some("Ana")))
      }
    }

    test(
      "a continuation is grit's note beginning a new turn of the task's conversation, written by the task's author and believed as its first message; the same source is the same turn, and anyone else's or a task with no first message is refused"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "continued")
        val ana = TestAccounts.account("task:ana-continued")
        val bo = TestAccounts.account("task:bo-continued")
        store.name(ana, "Ana")
        val task = inbox.ingest(here, SourceId("w"), said("the task"), ana, None)
        val next =
          inbox.continued(here, SourceId("w:2"), TurnSeq.First, 2, WentOn.AtLimit, Unread, ana)
        val refused =
          InboxError.Invalid("a task is continued only by whoever wrote its first message")
        (
          task.map(_.turnSeq),
          next.map(_.turnSeq),
          inbox.continued(here, SourceId("w:2"), TurnSeq.First, 2, WentOn.AtLimit, Unread, ana),
          inbox.ingested(here, SourceId("w:2")),
          inbox.continued(here, SourceId("w:3"), TurnSeq.First, 3, WentOn.AtLimit, Unread, bo),
          inbox.continued(here, SourceId("w:4"), TurnSeq(9), 2, WentOn.AtLimit, Unread, ana)
        ) ==> (
          Right(TurnSeq.First),
          Right(TurnSeq.First.next),
          next,
          next.map(Some(_)),
          Left(refused),
          Left(refused)
        )
        store.written(here) ==> Vector(
          (Payload.Message(said("the task")), Some("Ana")),
          (Payload.Continuation(TurnSeq.First, 2, WentOn.AtLimit, Unread), Some("Ana"))
        )
        store.believed(here).distinct.size ==> 1
      }
    }

    test(
      "a continuation after a failed check is believed no higher than a member, its task's author's above it"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "checked")
        val failed = TestWentOn.failed("make test", Some(1), "1 failed")
        inbox.ingest(here, SourceId("w"), said("the task"), Account.Local, None)
        inbox.continued(
          here,
          SourceId("w:2"),
          TurnSeq.First,
          2,
          WentOn.AtLimit,
          Unread,
          Account.Local
        )
        inbox.continued(here, SourceId("w:3"), TurnSeq.First, 3, failed, Unread, Account.Local)
        store.believed(here) ==> Vector(
          Integrity.at(Integrity.Level.Authority),
          Integrity.at(Integrity.Level.Authority),
          Integrity.Member
        )
      }
    }

    test(
      "a continuation carrying what was read of the checkout is believed no higher than a member, at its limit or not offered"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "read")
        val read = CheckoutState(
          Some(CheckoutState.Diff.of("origin/main", " a | 1 +", Vector.empty)),
          None
        )
        inbox.ingest(here, SourceId("w"), said("the task"), Account.Local, None)
        inbox.continued(
          here,
          SourceId("w:2"),
          TurnSeq.First,
          2,
          WentOn.AtLimit,
          read,
          Account.Local
        )
        inbox.continued(
          here,
          SourceId("w:3"),
          TurnSeq.First,
          3,
          WentOn.Unpushed,
          read,
          Account.Local
        )
        store.believed(here) ==> Vector(
          Integrity.at(Integrity.Level.Authority),
          Integrity.Member,
          Integrity.Member
        )
      }
    }

    test(
      "a message's link is kept with it, ingested or heard; a redelivery's is not, nor one too long"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "links")
        val first = Href.of("https://acme.slack.com/archives/C1/p1712300000000100")
        val other = Href.of("https://acme.slack.com/archives/C1/p1712300000000999")
        val heard = Href.of("https://acme.slack.com/archives/C1/p1712300000000200")
        inbox.ingest(here, SourceId("l1"), said("one"), Account.Local, first).map(_ => ()) ==>
          Right(())
        inbox.ingest(here, SourceId("l1"), said("one"), Account.Local, other).map(_ => ()) ==>
          Right(())
        inbox.hear(here, SourceId("l2"), "two", Account.Local, Said, Reach.Nowhere, heard) ==>
          Right(())
        inbox.ingest(here, SourceId("l3"), said("three"), Account.Local, None).map(_ => ()) ==>
          Right(())
        // One character over the cap.
        val long = Href.of("https://acme.slack.com/".padTo(Href.Chars + 1, 'a'))
        inbox.ingest(here, SourceId("l4"), said("four"), Account.Local, long).map(_ => ()) ==>
          Right(())
        store.linked(here) ==> Vector(first, heard, None, None)
      }
    }

    test("a turn recorded but never started is Open") {
      withInbox(Uncapped) { (inbox, _) =>
        val here = Origin.Task("inbox", "open")
        val turn = inbox.ingest(here, SourceId("m1"), said("one"), Account.Local, None)
        turn.flatMap(inbox.progress) ==> Right(Progress.Open)
      }
    }

    test(
      "a heard message is recorded once, as heard, under its author's name, and is no turn ingested"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "heard")
        val ana = TestAccounts.account("task:ana")
        store.name(ana, "Ana")
        inbox.hear(
          here,
          SourceId("m1"),
          "standup moves to 10:00",
          ana,
          Said,
          Reach.Nowhere,
          None
        ) ==> Right(())
        inbox.hear(
          here,
          SourceId("m1"),
          "standup moves to 10:00",
          ana,
          Said,
          Reach.Nowhere,
          None
        ) ==> Right(())
        store.written(here) ==> Vector((Payload.Heard("standup moves to 10:00"), Some("Ana")))
        inbox.ingested(here, SourceId("m1")) ==> Right(None)
      }
    }

    test("an inbound message is believed at its author's integrity met with its room's cap") {
      val capped = Origin.Task("capped-room", "inbound")
      val open = Origin.Task("inbox", "inbound")
      val capping = Visibility
        .of(
          Compartments.Shipped,
          Visibility.Shipped.rooms,
          Vector.empty,
          Vector.empty,
          caps = Vector(Cap(capped.room, Integrity.Outside))
        )
        .fold(e => throw new java.lang.AssertionError(s"$e"), identity)
      withInbox(Uncapped, capping) { (inbox, store) =>
        val ana = TestAccounts.account("task:ana-inbound")
        inbox.ingest(open, SourceId("m1"), said("from the operator"), Account.Local, None)
        inbox.hear(
          open,
          SourceId("m2"),
          "from a person no realm vouches",
          ana,
          Said,
          Reach.Nowhere,
          None
        )
        inbox.ingest(capped, SourceId("m1"), said("from the operator, capped"), Account.Local, None)
        store.believed(open) ==> Vector(Integrity.at(Integrity.Level.Authority), Integrity.Outside)
        store.believed(capped) ==> Vector(Integrity.Outside)
      }
    }

    test("a post is believed as the turn that made it is, met with its room's cap") {
      val capped = Origin.Task("capped-room", "posted")
      val open = Origin.Task("inbox", "posted-open")
      val asking = Origin.Task("inbox", "posting")
      val askingOutside = Origin.Task("inbox", "posting-outside")
      val capping = Visibility
        .of(
          Compartments.Shipped,
          Visibility.Shipped.rooms,
          Vector.empty,
          Vector.empty,
          caps = Vector(Cap(capped.room, Integrity.Outside))
        )
        .fold(e => throw new java.lang.AssertionError(s"$e"), identity)
      withInbox(Uncapped, capping) { (inbox, store) =>
        def slot(turn: TurnRef): CallSlot =
          CallSlot
            .of(turn, 0, 1)
            .getOrElse(throw new java.lang.AssertionError("a slot at 0, 1 reads"))
        // The operator's turn, believed at authority, posts in the capped room.
        val clean = inbox
          .ingest(asking, SourceId("m1"), said("post the summary"), Account.Local, None)
          .fold(e => throw new java.lang.AssertionError(s"$e"), identity)
        // The turn of a person no realm vouches, believed at outside, posts in the open room
        // through the operator's account: the post is believed as its turn, not its account.
        val ana = TestAccounts.account("task:ana-posting")
        val lowered = inbox
          .ingest(askingOutside, SourceId("m1"), said("post the summary"), ana, None)
          .fold(e => throw new java.lang.AssertionError(s"$e"), identity)
        inbox.posted(
          capped,
          SourceId("root"),
          "the summary",
          PostedAt,
          slot(clean),
          Account.Local
        ) ==>
          Right(true)
        inbox.posted(
          open,
          SourceId("root"),
          "the summary",
          PostedAt,
          slot(lowered),
          Account.Local
        ) ==>
          Right(true)
        (store.believed(open), store.believed(capped)) ==>
          (Vector(Integrity.Outside), Vector(Integrity.Outside))
      }
    }

    test("a heard message keeps the reach it was heard with; heard again, the first stands") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "reach")
        val first = Reach(Some(ReplyTo("C/1")), Set(TestAccounts.account("task:ben")))
        inbox.hear(here, SourceId("m1"), "ask Ben", Account.Local, Said, first, None) ==> Right(())
        inbox.hear(here, SourceId("m1"), "ask Ben", Account.Local, Said, Reach.Nowhere, None) ==>
          Right(())
        inbox.ingest(here, SourceId("m2"), said("hi"), Account.Local, None).map(_ => ()) ==> Right(
          ()
        )
        store.reached(here) ==> Vector(Some(first), None)
      }
    }

    test("a message heard in a quiet room keeps no reply address, and still whom it names") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "quiet")
        val ben = TestAccounts.account("task:ben")
        store.quiet(here.room)
        inbox.hear(
          here,
          SourceId("m1"),
          "ask Ben",
          Account.Local,
          Said,
          Reach(Some(ReplyTo("C/1")), Set(ben)),
          None
        ) ==>
          Right(())
        store.reached(here) ==> Vector(Some(Reach(None, Set(ben))))
      }
    }

    test("a heard message's entry, and the period it opens, are dated when it was said") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "dated")
        val later = Said.plusSeconds(300)
        inbox.hear(
          here,
          SourceId("m1"),
          "standup moves to 10:00",
          Account.Local,
          Said,
          Reach.Nowhere,
          None
        ) ==>
          Right(())
        inbox.hear(
          here,
          SourceId("m2"),
          "fine by me",
          Account.Local,
          later,
          Reach.Nowhere,
          None
        ) ==> Right(())
        (store.dated(here), store.periods(here).map(_.openedAt)) ==> (
          Vector(Said, later),
          Vector(Said)
        )
      }
    }

    test(
      "an answer by an account not the turn's asker's is refused NotAsker, and the call waits on"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Slack("T1", "C-asks", "1.0")
        val ana = TestAccounts.account("slack:T1/U-ana")
        val bob = TestAccounts.account("slack:T1/U-bob")
        val turn = inbox
          .ingest(here, SourceId("m1"), said("edit it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e.toString), identity)
        inbox.startTurn(turn) ==> Right(())
        store.append(
          turn,
          EntryId("ask:asker-c1"),
          Payload.Ask(ToolCallId("c1"), "Edit a.txt", Some(Later))
        )
        (
          inbox.answer(turn.workflowId, ToolCallId("c1"), Approval.Approved, bob),
          store.answers(turn, ToolCallId("c1")),
          inbox.answer(turn.workflowId, ToolCallId("c1"), Approval.Approved, ana),
          store.answers(turn, ToolCallId("c1"))
        ) ==> (Left(InboxError.NotAsker(bob)), 0, Right(()), 1)
      }
    }

    test("an answer to a settled ask, or one past its until, is refused Closed") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Slack("T1", "C-asks", "2.0")
        val ana = TestAccounts.account("slack:T1/U-ana")
        val turn = inbox
          .ingest(here, SourceId("m1"), said("edit both"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e.toString), identity)
        inbox.startTurn(turn) ==> Right(())
        val (settled, lapsed) = (ToolCallId("c1"), ToolCallId("c2"))
        store.append(
          turn,
          EntryId("ask:closed-c1"),
          Payload.Ask(settled, "Edit a.txt", Some(Later))
        )
        store.append(
          turn,
          EntryId("result:closed-c1"),
          Payload.Result(Message.ToolResult(settled, "edited", false), "edit a.txt")
        )
        store.append(
          turn,
          EntryId("ask:closed-c2"),
          Payload.Ask(lapsed, "Edit b.txt", Some(Instant.EPOCH))
        )
        (
          inbox.answer(turn.workflowId, settled, Approval.Approved, ana),
          inbox.answer(turn.workflowId, lapsed, Approval.Approved, ana),
          store.answers(turn, settled) + store.answers(turn, lapsed)
        ) ==> (
          Left(InboxError.Closed(turn.workflowId, settled)),
          Left(InboxError.Closed(turn.workflowId, lapsed)),
          0
        )
      }
    }

    test(
      "a post begins a new conversation as its first entry, grit's own, dated when it was posted, opening its period then, made by the call it names; its source addresses nothing"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "posted")
        val ana = TestAccounts.account("task:ana")
        store.name(ana, "Ana")
        inbox.begun(here) ==> Right(false)
        inbox.posted(here, SourceId("root"), "the summary", PostedAt, Asking, ana) ==> Right(true)
        inbox.hear(here, SourceId("r1"), "why this?", ana, Said, Reach.Nowhere, None) ==> Right(())
        store.written(here) ==> Vector(
          (Payload.Posted("the summary"), None),
          (Payload.Heard("why this?"), Some("Ana"))
        )
        (store.dated(here), store.periods(here).map(_.openedAt), store.postedBy(here)) ==>
          (Vector(PostedAt, Said), Vector(PostedAt), Some(Asking))
        inbox.begun(here) ==> Right(true)
        inbox.ingested(here, SourceId("root")) ==> Right(None)
      }
    }

    test(
      "a conversation is created at its room's label as declared, kept whoever records in it later, and a run's at its schedule's clearance"
    ) {
      val trial = TestLabels.compartment("trial")
      val internal = Label.at(Level.Internal, trial)
      val confidential = Label.at(Level.Confidential, trial)
      val visibility = (for {
        compartments <- Compartments.of(Vector(trial)).left.map(_.toString)
        rooms <- RoomLabels
          .of(Vector(TestLabels.place("slack:T/C") -> internal), Labelled.Mapped(Label.Public))
          .left
          .map(_.toString)
        v <- Visibility.of(compartments, rooms, Vector.empty, Vector.empty).left.map(_.toString)
      } yield v).fold(e => throw new java.lang.AssertionError(e), identity)
      withInbox(Uncapped, visibility) { (inbox, store) =>
        val asked = Origin.Slack("T", "C", "1.0")
        val heard = Origin.Slack("T", "C", "2.0")
        val posted = Origin.Slack("T", "C", "3.0")
        val elsewhere = Origin.Slack("T", "D", "1.0")
        val _ = inbox.ingest(asked, SourceId("m1"), said("one"), Account.Local, None)
        inbox.hear(heard, SourceId("m1"), "two", Account.Local, Said, Reach.Nowhere, None) ==>
          Right(())
        inbox.posted(posted, SourceId("root"), "three", PostedAt, Asking, Account.Grit) ==>
          Right(true)
        val _ = inbox.ingest(elsewhere, SourceId("m1"), said("four"), Account.Local, None)
        Vector(asked, heard, posted, elsewhere).map(store.labelled) ==>
          Vector(Some(internal), Some(internal), Some(internal), Some(Label.Public))
        store.declare(
          Vector(
            (
              Declarer.Deployment,
              Declared(
                ScheduleKey.of("labelled").fold(sys.error, identity),
                remind,
                SlotRule.Once(Due, hour),
                Count(1),
                confidential
              )
            )
          ),
          Due.minusSeconds(3600)
        )
        val (_, slot) = begun(inbox.startSlot(scheduled("labelled"), Some(1), Due))
        store.labelled(slot.origin(remind.name)) ==> Some(confidential)
      }
    }

    test(
      "a direct message's conversation is created at its person's clearance, whatever its room's labeller says"
    ) {
      val trial = TestLabels.compartment("trial")
      val confidential = Label.at(Level.Confidential, trial)
      val dana = TestAccounts.sourced("slack:T/U-dana-label")
      val ed = TestAccounts.sourced("slack:T/U-ed-label")
      val visibility = (for {
        compartments <- Compartments.of(Vector(trial)).left.map(_.toString)
        rooms <- RoomLabels
          .of(Vector.empty, Labelled.Mapped(Label.at(Level.Internal)))
          .left
          .map(_.toString)
        v <- Visibility
          .of(
            compartments,
            rooms,
            Vector(Group(TestLabels.group("trial"), Set(dana))),
            Vector(Grant(TestLabels.group("trial"), confidential))
          )
          .left
          .map(_.toString)
      } yield v).fold(e => throw new java.lang.AssertionError(e), identity)
      withInbox(Uncapped, visibility) { (inbox, store) =>
        val hers = Origin.Direct(dana, "1.0")
        val his = Origin.Direct(ed, "1.0")
        val _ = inbox.ingest(hers, SourceId("1.0"), said("one"), dana, None)
        val _ = inbox.ingest(his, SourceId("1.0"), said("two"), ed, None)
        Vector(hers, his).map(store.labelled) ==> Vector(Some(confidential), Some(Label.Public))
      }
    }

    test(
      "after a fall, a new message in a direct message's thread is Sealed and records nothing, a redelivery of one recorded is still its turn, and a new thread is created at the clearance now"
    ) {
      val dana = TestAccounts.sourced("slack:T/U-dana-fallen")
      val old: Origin.Direct = Origin.Direct(dana, "1.0")
      val next = Origin.Direct(dana, "2.0")
      reopening(Uncapped, naming(Set(dana)), naming(Set.empty))((inbox, _) =>
        inbox.ingest(old, SourceId("1.0"), said("one"), dana, None)
      ) { (turn, inbox, store) =>
        val refused = inbox.ingest(old, SourceId("1.1"), said("more"), dana, None)
        val again = inbox.ingest(old, SourceId("1.0"), said("one"), dana, None)
        val _ = inbox.ingest(next, SourceId("2.0"), said("two"), dana, None)
        (
          refused,
          again,
          inbox.recorded(old, Set(SourceId("1.1"))),
          store.labelled(old),
          store.labelled(next)
        ) ==> (
          Left(InboxError.Sealed(old)),
          turn,
          Right(Set()),
          Some(ConfidentialTrial),
          Some(Label.Public)
        )
      }
    }

    test(
      "over the day's cap, a new message in a sealed thread is Sealed, not OverDailyCap; one in a new thread is OverDailyCap"
    ) {
      val cap = DailyCap.of("1").fold(e => throw new java.lang.AssertionError(e), identity)
      val dana = TestAccounts.sourced("slack:T/U-dana-capped")
      val old: Origin.Direct = Origin.Direct(dana, "1.0")
      val next = Origin.Direct(dana, "2.0")
      reopening(Budget(ZoneOffset.UTC, Some(cap)), naming(Set(dana)), naming(Set.empty)) {
        (inbox, store) =>
          val _ = inbox.ingest(old, SourceId("1.0"), said("one"), dana, None)
          store.spend(BigDecimal("1"))
      } { (_, inbox, store) =>
        (
          inbox.ingest(old, SourceId("1.1"), said("more"), dana, None),
          inbox.ingest(next, SourceId("2.0"), said("two"), dana, None).left.map {
            case InboxError.OverDailyCap(_, c, _) => c
            case other => other
          },
          store.exists(next)
        ) ==> (Left(InboxError.Sealed(old)), Left(cap), false)
      }
    }

    test(
      "a direct message's conversation is created at the clearance of the person its account is linked to: through an email it shares with an account a group names, or as a full member of a realm a group names; an account linked to no one is cleared as its own"
    ) {
      val dana = TestAccounts.sourced("slack:T1/U-dana-linked")
      val danaElsewhere = TestAccounts.sourced("slack:T2/U-dana-linked")
      val ben = TestAccounts.sourced("slack:T1/U-ben-linked")
      val ed = TestAccounts.sourced("slack:T1/U-ed-linked")
      withInbox(Uncapped, naming(Set(danaElsewhere))) { (inbox, store) =>
        store.vouch(Vouched(danaElsewhere, Standing.Full(Some(Shared))))
        store.vouch(Vouched(dana, Standing.Full(Some(Shared))))
        store.vouch(Vouched(ben, Standing.Full(None)))
        val dms = Vector(dana, ben, ed).map(a => Origin.Direct(a, "1.0"))
        dms.zip(Vector(dana, ben, ed)).foreach { (dm, by) =>
          val _ = inbox.ingest(dm, SourceId("1.0"), said("hi"), by, None)
        }
        dms.map(store.labelled) ==>
          Vector(Some(ConfidentialTrial), Some(Internal), Some(Label.Public))
      }
    }

    test(
      "once a direct message's person is no longer a full member, a new message in its thread is Sealed, and a new thread is created at the clearance now"
    ) {
      val ben = TestAccounts.sourced("slack:T1/U-ben-left")
      val old: Origin.Direct = Origin.Direct(ben, "1.0")
      val next = Origin.Direct(ben, "2.0")
      withInbox(Uncapped, naming(Set.empty)) { (inbox, store) =>
        store.vouch(Vouched(ben, Standing.Full(None)))
        val _ = inbox.ingest(old, SourceId("1.0"), said("one"), ben, None)
        store.vouch(Vouched(ben, Standing.Outside))
        val refused = inbox.ingest(old, SourceId("1.1"), said("more"), ben, None)
        val _ = inbox.ingest(next, SourceId("2.0"), said("two"), ben, None)
        (refused, store.labelled(old), store.labelled(next)) ==>
          (Left(InboxError.Sealed(old)), Some(Internal), Some(Label.Public))
      }
    }

    test(
      "a direct message written through another's account is Invalid, and nothing is recorded"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val dm = Origin.Direct(TestAccounts.sourced("slack:T/U-dana-own"), "1.0")
        val other = TestAccounts.account("slack:T/U-ed-own")
        (
          inbox
            .ingest(dm, SourceId("1.0"), said("as her"), other, None)
            .left
            .map(_.getClass.getSimpleName),
          store.exists(dm)
        ) ==> (Left("Invalid"), false)
      }
    }

    test("a direct message is never heard, and grit's posts begin none: each Invalid") {
      withInbox(Uncapped) { (inbox, store) =>
        val dana = TestAccounts.sourced("slack:T/U-dana-heard")
        val dm = Origin.Direct(dana, "1.0")
        (
          inbox
            .hear(dm, SourceId("1.0"), "heard", dana, Said, Reach.Nowhere, None)
            .left
            .map(_.getClass.getSimpleName),
          inbox
            .posted(dm, SourceId("1.0"), "posted", PostedAt, Asking, Account.Grit)
            .left
            .map(_.getClass.getSimpleName),
          store.exists(dm)
        ) ==> (Left("Invalid"), Left("Invalid"), false)
      }
    }

    test(
      "what the store holds but cannot read is Invalid on every path, never Unavailable: no retry makes it good"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "unreadable")
        val first = inbox.ingest(here, SourceId("m1"), said("one"), Account.Local, None)
        store.unreadable(here)
        Vector(
          inbox.ingest(here, SourceId("m2"), said("two"), Account.Local, None).map(_ => ()),
          inbox.hear(here, SourceId("m3"), "three", Account.Local, Said, Reach.Nowhere, None),
          inbox
            .posted(here, SourceId("root"), "four", PostedAt, Asking, Account.Local)
            .map(_ => ()),
          inbox.begun(here).map(_ => ()),
          inbox.ingested(here, SourceId("m1")).map(_ => ()),
          inbox.recorded(here, Set(SourceId("m1"))).map(_ => ()),
          first.flatMap(inbox.startTurn)
        ).map(_.left.map(_.getClass.getSimpleName)) ==> Vector.fill(7)(Left("Invalid"))
      }
    }

    test(
      "a post in a channel's top level is a turn of its own after what it holds, its call not kept; a source recorded already records nothing"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val room = Origin.Room("T1", "posting")
        inbox.hear(room, SourceId("1.0"), "morning", Account.Local, Said, Reach.Nowhere, None) ==>
          Right(())
        inbox.posted(room, SourceId("2.0"), "grit's post", PostedAt, Asking, Account.Local) ==>
          Right(true)
        inbox.posted(room, SourceId("2.0"), "grit's post", PostedAt, Asking, Account.Local) ==>
          Right(false)
        inbox.posted(room, SourceId("1.0"), "not this", PostedAt, Asking, Account.Local) ==>
          Right(false)
        (store.written(room).map(_._1), store.postedBy(room)) ==>
          (Vector(Payload.Heard("morning"), Payload.Posted("grit's post")), None)
      }
    }

    test(
      "an occasion is its conversation's new turn's first entry, grit's own, believed as given"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val room = Origin.Room("T1", "occasioned")
        inbox.hear(room, SourceId("1.0"), "morning", Account.Local, Said, Reach.Nowhere, None) ==>
          Right(())
        val ahead = InboxContract.occasion("ahead:standup")
        inbox
          .occasion(room, InboxContract.Plugin, ahead, PostedAt, Integrity.Member)
          .map(_.turnSeq) ==> Right(TurnSeq.First.next)
        (store.written(room), store.dated(room), store.believed(room).lastOption) ==> (
          Vector(
            (Payload.Heard("morning"), None),
            (Payload.Occasion(TestOccasions.Brief, ahead.about, ahead.key), None)
          ),
          Vector(Said, PostedAt),
          Some(Integrity.Member)
        )
      }
    }

    test(
      "a second occasion of one key records nothing and returns the first's turn; another plugin's of that key is its own"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val room = Origin.Room("T1", "occasioned-once")
        val open = InboxContract.occasion("open:retro")
        val first = inbox.occasion(room, InboxContract.Plugin, open, PostedAt, Integrity.Member)
        val again = inbox.occasion(
          room,
          InboxContract.Plugin,
          open.copy(brief = OccasionBrief.literal("Another wording.")),
          Later,
          Integrity.Outside
        )
        val other = PluginName.literal("other")
        val theirs = inbox.occasion(room, other, open, Later, Integrity.Member)
        (first.map(_.turnSeq), again, theirs.map(_.turnSeq)) ==>
          (Right(TurnSeq.First), first, Right(TurnSeq.First.next))
        store.written(room).map(_._1) ==> Vector(
          Payload.Occasion(TestOccasions.Brief, open.about, open.key),
          Payload.Occasion(TestOccasions.Brief, open.about, open.key)
        )
      }
    }

    test("a post records nothing once its origin has anything, a repeat of itself included") {
      withInbox(Uncapped) { (inbox, store) =>
        val heard = Origin.Task("inbox", "posted-late")
        inbox.hear(heard, SourceId("r1"), "first", Account.Local, Said, Reach.Nowhere, None) ==>
          Right(())
        inbox.begun(heard) ==> Right(true)
        inbox.posted(heard, SourceId("root"), "late", PostedAt, Asking, Account.Local) ==>
          Right(false)
        (store.written(heard).map(_._1), store.postedBy(heard)) ==>
          (Vector(Payload.Heard("first")), None)
        val twice = Origin.Task("inbox", "posted-twice")
        inbox.posted(twice, SourceId("root"), "once", PostedAt, Asking, Account.Local) ==>
          Right(true)
        inbox.posted(twice, SourceId("root"), "once", PostedAt, Asking, Account.Local) ==>
          Right(false)
        store.written(twice).map(_._1) ==> Vector(Payload.Posted("once"))
      }
    }

    test(
      "once the day's spend reaches the cap a new message is refused, recording nothing, not even its conversation, as overDailyCap says beforehand; one already recorded is still its turn; a heard one and a post are still recorded; with no cap, overDailyCap names none"
    ) {
      val cap = DailyCap.of("1").fold(e => throw new java.lang.AssertionError(e), identity)
      withInbox(Budget(ZoneOffset.UTC, Some(cap))) { (inbox, store) =>
        val here = Origin.Task("inbox", "capped")
        val first = inbox.ingest(here, SourceId("m1"), said("one"), Account.Local, None)
        store.spend(BigDecimal("0.4"))
        val under = inbox.overDailyCap()
        store.spend(BigDecimal("0.6"))
        val over = inbox.overDailyCap()
        inbox.ingest(here, SourceId("m1"), said("one"), Account.Local, None) ==> first
        val refused = inbox.ingest(here, SourceId("m2"), said("two"), Account.Local, None)
        refused.left.map {
          case InboxError.OverDailyCap(spent, c, _) => (spent.calls, spent.cost, c)
          case other => other
        } ==> Left((2, Cost.Exact(BigDecimal("1.0")), cap))
        (under, over.map(_.toLeft(()))) ==> (Right(None), Right(refused.map(_ => ())))
        inbox.ingested(here, SourceId("m2")) ==> Right(None)
        val fresh = Origin.Task("inbox", "capped-first")
        inbox.ingest(fresh, SourceId("m1"), said("one"), Account.Local, None).left.map {
          case InboxError.OverDailyCap(_, c, _) => c
          case other => other
        } ==> Left(cap)
        store.exists(fresh) ==> false
        val heard = Origin.Task("inbox", "capped-heard")
        inbox.hear(
          heard,
          SourceId("m1"),
          "lunch?",
          Account.Local,
          Said,
          Reach.Nowhere,
          None
        ) ==> Right(())
        store.written(heard) ==> Vector((Payload.Heard("lunch?"), None))
        val posted = Origin.Task("inbox", "capped-posted")
        inbox.posted(posted, SourceId("root"), "posted", PostedAt, Asking, Account.Local) ==>
          Right(true)
        store.written(posted).map(_._1) ==> Vector(Payload.Posted("posted"))
      }
      withInbox(Uncapped) { (inbox, store) =>
        store.spend(BigDecimal("2"))
        inbox.overDailyCap()
      } ==> Right(None)
    }

    test(
      "a spawned child's root is recorded once, through whoever wrote its parent turn's first entry; a parent grit began, or a direct message's room, is refused, recording nothing"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "spawning")
        val ana = TestAccounts.account("task:ana-spawning")
        val bo = TestAccounts.account("task:bo-spawning")
        store.name(ana, "Ana")
        store.name(bo, "Bo")
        def begun(started: Either[InboxError, TurnRef]) =
          started.fold(e => throw new java.lang.AssertionError(e), identity)
        // Ana began the conversation; Bo's message begins the turn that spawns.
        val _ = begun(inbox.ingest(here, SourceId("p"), said("fix it"), ana, None))
        val parent = begun(inbox.ingest(here, SourceId("q"), said("and this"), bo, None))
        val room = Origin.Room("T1", "spawned-by-grit")
        val occasioned = begun(
          inbox.occasion(
            room,
            InboxContract.Plugin,
            InboxContract.occasion("ahead:spawning"),
            PostedAt,
            Integrity.Member
          )
        )
        val child = InboxContract.child(parent, "s1-0-spawning", here.room)
        val grits = InboxContract.child(occasioned, "s1-1-spawning", room.room)
        val direct = InboxContract.child(
          parent,
          "s1-2-spawning",
          Place
            .read("direct:slack/T1/U-ana")
            .fold(e => throw new java.lang.AssertionError(e), identity)
        )
        def spawn(o: Origin.Spawned) =
          store.spawns.spawned(
            o,
            InboxContract.Coder,
            "Fix the typo.",
            InboxContract.Cap,
            Integrity.Member,
            Label.Public
          )
        val first = spawn(child)
        (
          parent.turnSeq == TurnSeq.First,
          first.map(_.turnSeq),
          spawn(child),
          spawn(grits),
          spawn(direct)
        ) ==> (
          false,
          Right(TurnSeq.First),
          first,
          Left(InboxError.Invalid(InboxError.Unwritten)),
          Left(InboxError.Invalid("a child is never spawned within a direct message's room"))
        )
        (
          store.written(child),
          store.believed(child),
          store.exists(grits),
          store.exists(direct)
        ) ==> (
          Vector(
            (Payload.Spawn(InboxContract.Coder, "Fix the typo.", InboxContract.Cap), Some("Bo"))
          ),
          Vector(Integrity.Member),
          false,
          false
        )
      }
    }

    test(
      "a started child's end, reply and ring read as it left them"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "spawned-ended")
        val ana = TestAccounts.account("task:ana-spawned-ended")
        val parent = inbox
          .ingest(here, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val spawned = store.spawns
          .spawned(
            InboxContract.child(parent, "s1-0-ended", here.room),
            InboxContract.Coder,
            "Fix the typo.",
            InboxContract.Cap,
            Integrity.Member,
            Label.Public
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.started(spawned) ==> true
        store.end(spawned)
        val public = Clearance.of(Label.Public)
        val silent = store.replyAt(spawned, public)
        store.append(spawned, spawned.replyId, Payload.Message(Message.said("Fixed.", "m")))
        val _ = inbox.startTurn(parent)
        val rings = (
          store.spawns.returned(spawned, TurnEnding.Otherwise),
          store.spawns.returned(spawned, TurnEnding.Answered)
        )
        (
          store.spawns.ended(spawned),
          silent,
          store.replyAt(spawned, public),
          rings,
          store.rung(parent, spawned)
        ) ==> (
          Right(Some(TurnEnding.Otherwise)),
          Right(SpawnReply.Silent),
          Right(SpawnReply.Said("Fixed.", Integrity.Member)),
          (Right(()), Right(())),
          Vector(TurnEnding.Otherwise)
        )
      }
    }

    test(
      "a turn not started has not ended, and a turn no spawn made returns to no parent: Invalid"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "unspawned-unstarted")
        val ana = TestAccounts.account("task:ana-unspawned-unstarted")
        val unstarted = inbox
          .ingest(here, SourceId("q"), said("and this"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        (
          store.started(unstarted),
          store.spawns.ended(unstarted),
          store.spawns.returned(unstarted, TurnEnding.Answered)
        ) ==> (
          false,
          Right(None),
          Left(InboxError.Invalid("only a spawned child returns to a parent"))
        )
      }
    }

    test(
      "a spawned child's conversation begins no turn but its spawn's at any door, recorded or not: each Invalid"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "spawned-one-turn")
        val ana = TestAccounts.account("task:ana-spawned-one-turn")
        val parent = inbox
          .ingest(here, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val known = InboxContract.child(parent, "s1-0-one", here.room)
        val _ = store.spawns
          .spawned(
            known,
            InboxContract.Coder,
            "Fix the typo.",
            InboxContract.Cap,
            Integrity.Member,
            Label.Public
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val unknown = InboxContract.child(parent, "s1-0-never", here.room)
        // The spawn's own source, so a door that looked it up first would hand back its turn.
        def doors(o: Origin): Vector[Either[InboxError, Unit]] = Vector(
          inbox.ingest(o, SourceId("spawn"), said("and this"), ana, None).map(_ => ()),
          inbox
            .continued(o, SourceId("spawn"), TurnSeq.First, 2, WentOn.AtLimit, Unread, ana)
            .map(_ => ()),
          inbox.hear(o, SourceId("spawn"), "heard", ana, Said, Reach.Nowhere, None),
          inbox.posted(o, SourceId("spawn"), "posted", PostedAt, Asking, ana).map(_ => ()),
          inbox
            .occasion(
              o,
              InboxContract.Plugin,
              InboxContract.occasion("ahead:child"),
              PostedAt,
              Integrity.Member
            )
            .map(_ => ())
        )
        val refused = Left(InboxError.Invalid("a spawned child's conversation is its one turn"))
        (doors(known), doors(unknown), store.exists(unknown)) ==> (
          Vector.fill(5)(refused),
          Vector.fill(5)(refused),
          false
        )
      }
    }

    test("a spawned child whose parent never ran rings no one: NoSuchTurn") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "spawned-orphan")
        val ana = TestAccounts.account("task:ana-spawned-orphan")
        val parent = inbox
          .ingest(here, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val spawned = store.spawns
          .spawned(
            InboxContract.child(parent, "s1-0-orphan", here.room),
            InboxContract.Coder,
            "Fix the typo.",
            InboxContract.Cap,
            Integrity.Member,
            Label.Public
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.spawns.returned(spawned, TurnEnding.Otherwise) ==> Left(
          InboxError.NoSuchTurn(parent.workflowId)
        )
      }
    }

    test(
      "child finds a spawned child by name in its parent's conversation, with its spawn note's writer, and None for another conversation's"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "spawned-found")
        val there = Origin.Task("inbox", "spawned-found-elsewhere")
        val ana = TestAccounts.account("task:ana-spawned-found")
        val parent = inbox
          .ingest(here, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val other = inbox
          .ingest(there, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val name =
          WorkName.of("s1-0-found").fold(e => throw new java.lang.AssertionError(e), identity)
        val spawned = store.spawns
          .spawned(
            InboxContract.child(parent, "s1-0-found", here.room),
            InboxContract.Coder,
            "Fix the typo.",
            InboxContract.Cap,
            Integrity.Member,
            Label.Public
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        (
          store.spawns.child(parent.conversationId, name),
          store.spawns.child(other.conversationId, name)
        ) ==> (
          Right(Some(SpawnInbox.Child(spawned, InboxContract.Coder, InboxContract.Cap, ana))),
          Right(None)
        )
      }
    }

    test("a spawned child's spend is what its own conversation's calls cost") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "spawned-spend")
        val ana = TestAccounts.account("task:ana-spawned-spend")
        val parent = inbox
          .ingest(here, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val spawned = store.spawns
          .spawned(
            InboxContract.child(parent, "s1-0-spend", here.room),
            InboxContract.Coder,
            "Fix the typo.",
            InboxContract.Cap,
            Integrity.Member,
            Label.Public
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.spendIn(spawned, BigDecimal("0.01"))
        store.spendIn(TurnRef(spawned.conversationId, TurnSeq(1)), BigDecimal("0.02"))
        store.spendIn(parent, BigDecimal("0.5"))
        store.spentOf(spawned) ==> Right(Cost.Exact(BigDecimal("0.03")))
      }
    }

    test(
      "a child is refused Above when its room's label does not dominate its parent's classification, recording nothing"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "spawned-above")
        val ana = TestAccounts.account("task:ana-spawned-above")
        val parent = inbox
          .ingest(here, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val child = InboxContract.child(parent, "s1-0-above", here.room)
        (
          store.spawns.spawned(
            child,
            InboxContract.Coder,
            "Fix the typo.",
            InboxContract.Cap,
            Integrity.Member,
            Internal
          ),
          store.exists(child)
        ) ==> (Left(InboxError.Above(Delegation.Refused.Above(Internal, Label.Public))), false)
      }
    }

    test(
      "a child is refused OverDailyCap once the day's spend reaches the cap, recording nothing"
    ) {
      val cap = DailyCap.of("1").fold(e => throw new java.lang.AssertionError(e), identity)
      withInbox(Budget(ZoneOffset.UTC, Some(cap))) { (inbox, store) =>
        val here = Origin.Task("inbox", "spawned-capped")
        val ana = TestAccounts.account("task:ana-spawned-capped")
        val parent = inbox
          .ingest(here, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.spend(BigDecimal("1"))
        val child = InboxContract.child(parent, "s1-0-capped", here.room)
        (
          store.spawns
            .spawned(
              child,
              InboxContract.Coder,
              "Fix the typo.",
              InboxContract.Cap,
              Integrity.Member,
              Label.Public
            )
            .left
            .map {
              case InboxError.OverDailyCap(_, c, _) => c
              case other => other
            },
          store.exists(child)
        ) ==> (Left(cap), false)
      }
    }

    test(
      "a run of work's note is recorded once, through the account starting it, at its repository's label, and started; a rerun gives the same turn"
    ) {
      val work = InboxContract.work("recorded_run", "w-recorded")
      val kept = InboxContract.work("kept_run", "w-kept")
      val visibility = (for {
        compartments <- Compartments.of(Vector.empty).left.map(_.toString)
        rooms <- RoomLabels
          .of(Vector(kept.room -> Internal), Labelled.Mapped(Label.Public))
          .left
          .map(_.toString)
        v <- Visibility.of(compartments, rooms, Vector.empty, Vector.empty).left.map(_.toString)
      } yield v).fold(e => throw new java.lang.AssertionError(e), identity)
      withInbox(Uncapped, visibility) { (_, store) =>
        val ana = TestAccounts.account("task:ana-recorded-run")
        store.name(ana, "Ana")
        val check = grit.core.host.Argv.of("./mill", "grit.core.test").toOption
        def start(o: Origin.Work = work) =
          store.spawns.spawned(
            o,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            check,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
        val first = start()
        val _ = start(kept)
        (
          first.map(_.turnSeq),
          start(),
          first.map(store.started),
          store.written(work),
          store.believed(work),
          (store.labelled(work), store.labelled(kept))
        ) ==> (
          Right(TurnSeq.First),
          first,
          Right(true),
          Vector(
            (
              Payload.Spawn(InboxContract.Coder, "Fix the typo.", InboxContract.Cap, check),
              Some("Ana")
            )
          ),
          Vector(Integrity.Member),
          (Some(Label.Public), Some(Internal))
        )
      }
    }

    test(
      "a run of work begun by a message, or by another account's note, is Invalid alike, recording nothing"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val ana = TestAccounts.account("task:ana-taken-run")
        val bo = TestAccounts.account("task:bo-taken-run")
        val messaged = InboxContract.work("taken_run", "w-said")
        val noted = InboxContract.work("taken_run", "w-noted")
        def start(o: Origin.Work, by: Account) =
          store.spawns.spawned(
            o,
            by,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
        val _ = inbox
          .ingest(messaged, SourceId("w"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val _ = start(noted, ana).fold(e => throw new java.lang.AssertionError(e), identity)
        (
          start(messaged, ana),
          start(noted, bo),
          store.written(messaged).size,
          store.written(noted).size
        ) ==> (
          Left(InboxError.Invalid(InboxError.Taken)),
          Left(InboxError.Invalid(InboxError.Taken)),
          1,
          1
        )
      }
    }

    test(
      "a run of work's turn ending is told, ringing no parent; a conversation neither spawned nor a run of work's is Invalid"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val ana = TestAccounts.account("task:ana-told-run")
        val run = store.spawns
          .spawned(
            InboxContract.work("told_run", "w-told"),
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val asked = inbox
          .ingest(Origin.Task("inbox", "told-run"), SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        (
          store.spawns.returned(run, TurnEnding.Answered),
          store.spawns.returned(asked, TurnEnding.Answered)
        ) ==> (
          Right(()),
          Left(InboxError.Invalid("only a spawned child returns to a parent"))
        )
      }
    }

    test(
      "a run of work is refused OverDailyCap once the day's spend reaches the cap, recording nothing"
    ) {
      val cap = DailyCap.of("1").fold(e => throw new java.lang.AssertionError(e), identity)
      withInbox(Budget(ZoneOffset.UTC, Some(cap))) { (_, store) =>
        val ana = TestAccounts.account("task:ana-capped-run")
        val work = InboxContract.work("capped_run", "w-capped")
        store.spend(BigDecimal("1"))
        (
          store.spawns
            .spawned(
              work,
              ana,
              InboxContract.Coder,
              "Fix the typo.",
              None,
              InboxContract.Cap,
              Integrity.Member,
              InboxContract.FromPublic
            )
            .left
            .map {
              case InboxError.OverDailyCap(_, c, _) => c
              case other => other
            },
          store.exists(work)
        ) ==> (Left(cap), false)
      }
    }

    test(
      "a reviewed run's next turn begins with the findings note"
    ) {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-reviewed")
        store.name(ana, "Ana")
        val work = InboxContract.work("reviewed_run", "w-reviewed")
        val findings = TestWentOn.findings("the branch prints the wrong answer")
        val waiter =
          TurnRef(ConversationId("0190a000-0000-7000-8000-0000000000aa"), TurnSeq.First)
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        val next = TurnRef(first.conversationId, TurnSeq.First.next)
        (
          store.spawns.sentBack(first, findings, ana, Integrity.Member, Label.Public, Some(waiter)),
          store.started(next),
          store.written(work)
        ) ==> (
          Right(NextTurn.Started(next)),
          true,
          Vector(
            (Payload.Spawn(InboxContract.Coder, "Fix the typo.", InboxContract.Cap), Some("Ana")),
            (
              Payload.Continuation(TurnSeq.First, 2, findings, Unread, Some(waiter)),
              Some("Ana")
            )
          )
        )
      }
    }

    test("a rerun with the same findings returns the same turn and records nothing more") {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-reviewed-again")
        val work = InboxContract.work("reviewed_again", "w-reviewed-again")
        val findings = TestWentOn.findings("the tests do not run")
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        def review =
          store.spawns.sentBack(first, findings, ana, Integrity.Member, Label.Public, None)
        val next = TurnRef(first.conversationId, TurnSeq.First.next)
        val once = review
        val recorded = store.written(work).size
        (once, review, recorded, store.written(work).size) ==> (
          Right(NextTurn.Started(next)),
          Right(NextTurn.Started(next)),
          2,
          2
        )
      }
    }

    test("a run whose newest turn has not ended is Running, and nothing is recorded") {
      withInbox(Uncapped) { (inbox, store) =>
        val ana = TestAccounts.account("task:ana-reviewed-running")
        val work = InboxContract.work("reviewed_running", "w-reviewed-running")
        val findings = TestWentOn.findings("the tests do not run")
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        // A turn recorded and not started yet, as one queued behind the engine's work is.
        val waiting = inbox
          .continued(work, SourceId("w:2"), TurnSeq.First, 2, WentOn.AtLimit, Unread, ana)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        (
          store.spawns.sentBack(waiting, findings, ana, Integrity.Member, Label.Public, None),
          store.written(work).size
        ) ==> (Right(NextTurn.Running), 2)
      }
    }

    test("a run that has had six turns is Spent") {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-reviewed-spent")
        val work = InboxContract.work("reviewed_spent", "w-reviewed-spent")
        val more = TestWentOn.findings("the branch is not pushed")
        def began(next: Either[InboxError, NextTurn]): TurnRef = next match {
          case Right(NextTurn.Started(turn)) => turn
          case other => throw new java.lang.AssertionError(s"no turn began: $other")
        }
        def review(run: TurnRef, why: WentOn.Findings) =
          store.spawns.sentBack(run, why, ana, Integrity.Member, Label.Public, None)
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        // Each turn's findings differ: the same findings sent again begin no new turn.
        val sixth = (2 to 6).foldLeft(first) { (last, n) =>
          val next = began(review(last, TestWentOn.findings(s"the tests do not run ($n)")))
          store.end(next)
          next
        }
        (
          sixth.turnSeq,
          review(sixth, more),
          store.written(work).size
        ) ==> (TurnSeq(5), Right(NextTurn.Spent(6)), 6)
      }
    }

    test(
      "a run of work grit starts answers grit: only grit sends it findings, and a person starting its name is Taken"
    ) {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-grit-run")
        val work = InboxContract.work("grit_run", "w-grit-run")
        val findings = TestWentOn.findings("the tests do not run")
        def start(by: Account) =
          store.spawns.spawned(
            work,
            by,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
        val first = start(Account.Grit).fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        (
          start(ana),
          store.spawns.sentBack(first, findings, ana, Integrity.Member, Label.Public, None),
          store.spawns
            .sentBack(first, findings, Account.Grit, Integrity.Member, Label.Public, None)
            .isRight
        ) ==> (
          Left(InboxError.Invalid(InboxError.Taken)),
          Left(InboxError.NotAsker(ana)),
          true
        )
      }
    }

    test(
      "a run of work is refused Above when its repository's label does not dominate the classification it is started from, recording nothing"
    ) {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-run-above")
        val work = InboxContract.work("run_above", "w-run-above")
        (
          store.spawns.spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            Classification(Internal)
          ),
          store.exists(work)
        ) ==> (Left(InboxError.Above(Delegation.Refused.Above(Internal, Label.Public))), false)
      }
    }

    test(
      "a run of work started again under its name, with another brief, is the first run, its first brief kept"
    ) {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-started-again")
        val name = WorkName.of("w-started-again").fold(sys.error, identity)
        val types = SubagentFixtures.ok(
          Subagents.of(
            Vector(
              SubagentFixtures.ok(
                SubagentFixtures.subagent(
                  SubagentFixtures.coder,
                  SubagentFixtures.coding,
                  Integrity.WritesOut
                )
              )
            )
          )
        )
        def start(brief: String) =
          SpawnInbox
            .runOf(
              types,
              Set(SubagentFixtures.scratch),
              Integrity.WritesOut,
              WorkBrief(SubagentFixtures.coder, name, brief, None)
            )
            .flatMap(SpawnInbox.started(store.spawns, _, ana, InboxContract.FromPublic))
        val first = start("Fix the typo.")
        val run = Origin.Work(SubagentFixtures.scratch, name)
        (
          start("Fix every typo.") == first,
          first.map(_.run),
          store.written(run).map(_._1).collect { case p: Payload.Spawn => p.brief }
        ) ==> (true, Right(run), Vector("Fix the typo."))
      }
    }

    test("only the spawn note's writer reviews a run") {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-reviewed-writer")
        val bo = TestAccounts.account("task:bo-reviewed-writer")
        val work = InboxContract.work("reviewed_writer", "w-reviewed-writer")
        val findings = TestWentOn.findings("the tests do not run")
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        (
          store.spawns.sentBack(first, findings, bo, Integrity.Member, Label.Public, None),
          store.written(work).size
        ) ==> (Left(InboxError.NotAsker(bo)), 1)
      }
    }

    test("a conversation with no spawn note is not reviewed") {
      withInbox(Uncapped) { (inbox, store) =>
        val here = Origin.Task("inbox", "reviewed-message")
        val ana = TestAccounts.account("task:ana-reviewed-message")
        val message = inbox
          .ingest(here, SourceId("m"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.spawns
          .sentBack(
            message,
            TestWentOn.findings("the tests do not run"),
            ana,
            Integrity.Member,
            Label.Public,
            None
          ) ==> Left(InboxError.Invalid(InboxError.NotARun))
      }
    }

    test("a conversation that does not exist is not reviewed") {
      withInbox(Uncapped) { (_, store) =>
        store.spawns.sentBack(
          TurnRef(ConversationId("0190a000-0000-7000-8000-0000000000ff"), TurnSeq.First),
          TestWentOn.findings("the tests do not run"),
          TestAccounts.account("task:ana-reviewed-missing"),
          Integrity.Member,
          Label.Public,
          None
        ) ==> Left(InboxError.Invalid(InboxError.NotARun))
      }
    }

    test("a classification above the run's room is refused") {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-reviewed-above")
        val work = InboxContract.work("reviewed_above", "w-reviewed-above")
        val findings = TestWentOn.findings("the tests do not run")
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        (
          store.spawns.sentBack(first, findings, ana, Integrity.Member, Internal, None),
          store.written(work).size
        ) ==> (Left(InboxError.Above(Delegation.Refused.Above(Internal, Label.Public))), 1)
      }
    }

    test("the findings note is believed no higher than Member") {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-reviewed-believed")
        val work = InboxContract.work("reviewed_believed", "w-reviewed-believed")
        val findings = TestWentOn.findings("the tests do not run")
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Authority,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        (
          store.spawns
            .sentBack(first, findings, ana, Integrity.Authority, Label.Public, None),
          store.believed(work)
        ) ==> (
          Right(NextTurn.Started(TurnRef(first.conversationId, TurnSeq(1)))),
          Vector(Integrity.Authority, Integrity.Member)
        )
      }
    }

    test(
      "a reviewed turn's end reaches the turn its note names as waiter, on that turn's own topic"
    ) {
      withInbox(Uncapped) { (inbox, store) =>
        val ana = TestAccounts.account("task:ana-waited")
        val work = InboxContract.work("waited_run", "w-waited")
        val findings = TestWentOn.findings("the branch prints the wrong answer")
        val waited = inbox
          .ingest(
            Origin.Task("inbox", "waited-on"),
            SourceId("w"),
            said("how is the branch?"),
            ana,
            None
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val _ = inbox.startTurn(waited).fold(e => throw new java.lang.AssertionError(e), identity)
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        val next = InboxContract.began(
          store.spawns.sentBack(first, findings, ana, Integrity.Member, Label.Public, Some(waited))
        )
        (store.spawns.returned(next, TurnEnding.Answered), store.rung(waited, next)) ==> (
          Right(()),
          Vector(TurnEnding.Answered)
        )
      }
    }

    test("a reviewed turn whose note names no waiter rings no one") {
      withInbox(Uncapped) { (inbox, store) =>
        val ana = TestAccounts.account("task:ana-unwaited")
        val work = InboxContract.work("unwaited_run", "w-unwaited")
        val findings = TestWentOn.findings("the branch prints the wrong answer")
        val stood = inbox
          .ingest(
            Origin.Task("inbox", "not-waited-on"),
            SourceId("w"),
            said("how is the branch?"),
            ana,
            None
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val _ = inbox.startTurn(stood).fold(e => throw new java.lang.AssertionError(e), identity)
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.end(first)
        val next = InboxContract.began(
          store.spawns.sentBack(first, findings, ana, Integrity.Member, Label.Public, None)
        )
        (store.spawns.returned(next, TurnEnding.Answered), store.rung(stood, next)) ==> (
          Right(()),
          Vector.empty[TurnEnding]
        )
        store.rung(first, next) ==> Vector.empty[TurnEnding]
      }
    }

    test("a reviewed turn's note carries what its run's newest turn's branch held") {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-checked-out")
        val work = InboxContract.work("checked_out_run", "w-checked-out")
        val findings = TestWentOn.findings("the tests do not run")
        val branch = InboxContract.diff("origin/main", " 1 file changed, 1 insertion(+)")
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.branch(first, Some(branch))
        store.end(first)
        val _ = store.spawns.sentBack(first, findings, ana, Integrity.Member, Label.Public, None)
        InboxContract.checkouts(store.written(work)) ==> Vector(
          CheckoutState(Some(branch), None)
        )
      }
    }

    test(
      "a run kept above Public continues with the branch its newest turn read, read at the run's label"
    ) {
      val room = TestLabels.place("task:reviewed-internal")
      val visibility = (for {
        compartments <- Compartments.of(Vector.empty).left.map(_.toString)
        rooms <- RoomLabels
          .of(Vector(room -> Internal), Labelled.Mapped(Label.Public))
          .left
          .map(_.toString)
        v <- Visibility.of(compartments, rooms, Vector.empty, Vector.empty).left.map(_.toString)
      } yield v).fold(e => throw new java.lang.AssertionError(e), identity)
      withInbox(Uncapped, visibility) { (inbox, store) =>
        val here = Origin.Task("reviewed-internal", "parent")
        val ana = TestAccounts.account("task:ana-reviewed-internal")
        val findings = TestWentOn.findings("the tests do not run")
        val branch = InboxContract.diff("origin/main", " 1 file changed, 1 insertion(+)")
        val parent = inbox
          .ingest(here, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val child = InboxContract.child(parent, "s1-0-internal", room)
        val first = store.spawns
          .spawned(
            child,
            InboxContract.Coder,
            "Fix the typo.",
            InboxContract.Cap,
            Integrity.Member,
            Internal
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.branch(first, Some(branch))
        store.end(first)
        val _ = store.spawns.sentBack(first, findings, ana, Integrity.Member, Internal, None)
        InboxContract.checkouts(store.written(child)) ==> Vector(
          CheckoutState(Some(branch), None)
        )
      }
    }

    test("a third turn's note carries the second turn's branch, not the first's") {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-third-branch")
        val work = InboxContract.work("third_branch_run", "w-third-branch")
        val findings = TestWentOn.findings("the tests do not run")
        val again = TestWentOn.findings("the tests still do not run")
        val diffA = InboxContract.diff("origin/main", " 1 file changed, 1 insertion(+)")
        val diffB = InboxContract.diff("origin/main", " 2 files changed, 3 insertions(+)")
        val first = store.spawns
          .spawned(
            work,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        store.branch(first, Some(diffA))
        store.end(first)
        val second = InboxContract.began(
          store.spawns.sentBack(first, findings, ana, Integrity.Member, Label.Public, None)
        )
        store.end(second)
        store.branch(second, Some(diffB))
        val _ = store.spawns.sentBack(second, again, ana, Integrity.Member, Label.Public, None)
        InboxContract.checkouts(store.written(work)) ==> Vector(
          CheckoutState(Some(diffA), None),
          CheckoutState(Some(diffB), None)
        )
      }
    }

    test(
      "a run whose branch call was never answered, or answered no diff, continues with an unread checkout"
    ) {
      withInbox(Uncapped) { (_, store) =>
        val ana = TestAccounts.account("task:ana-unanswered-branch")
        val unanswered = InboxContract.work("unanswered_branch_run", "w-unanswered-branch")
        val empty = InboxContract.work("no_diff_run", "w-no-diff")
        val findings = TestWentOn.findings("the tests do not run")
        def start(o: Origin.Work): TurnRef = store.spawns
          .spawned(
            o,
            ana,
            InboxContract.Coder,
            "Fix the typo.",
            None,
            InboxContract.Cap,
            Integrity.Member,
            InboxContract.FromPublic
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val quiet = start(unanswered)
        store.end(quiet)
        val nextQuiet = InboxContract.began(
          store.spawns.sentBack(quiet, findings, ana, Integrity.Member, Label.Public, None)
        )
        val blank = start(empty)
        store.branch(blank, None)
        store.end(blank)
        val nextBlank = InboxContract.began(
          store.spawns.sentBack(blank, findings, ana, Integrity.Member, Label.Public, None)
        )
        (
          InboxContract.checkouts(store.written(unanswered)),
          InboxContract.checkouts(store.written(empty)),
          nextQuiet.turnSeq,
          nextBlank.turnSeq
        ) ==> (Vector(Unread), Vector(Unread), TurnSeq.First.next, TurnSeq.First.next)
      }
    }

    test(
      "a spawned child's reply kept above the reader's clearance is Unread, never its text, and Said to a reader cleared for it; one that wrote none is Silent to either"
    ) {
      val room = TestLabels.place("task:spawned-internal")
      val visibility = (for {
        compartments <- Compartments.of(Vector.empty).left.map(_.toString)
        rooms <- RoomLabels
          .of(Vector(room -> Internal), Labelled.Mapped(Label.Public))
          .left
          .map(_.toString)
        v <- Visibility.of(compartments, rooms, Vector.empty, Vector.empty).left.map(_.toString)
      } yield v).fold(e => throw new java.lang.AssertionError(e), identity)
      withInbox(Uncapped, visibility) { (inbox, store) =>
        val here = Origin.Task("spawned-internal", "parent")
        val ana = TestAccounts.account("task:ana-spawned-internal")
        val parent = inbox
          .ingest(here, SourceId("p"), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        def spawn(name: String) = store.spawns
          .spawned(
            InboxContract.child(parent, name, room),
            InboxContract.Coder,
            "Fix the typo.",
            InboxContract.Cap,
            Integrity.Member,
            Internal
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val replied = spawn("s1-0-internal")
        val quiet = spawn("s1-1-internal")
        store.append(replied, replied.replyId, Payload.Message(Message.said("Fixed.", "m")))
        val public = Clearance.of(Label.Public)
        val internal = Clearance.of(Internal)
        (
          store.replyAt(replied, public),
          store.replyAt(replied, internal),
          store.replyAt(quiet, public),
          store.replyAt(quiet, internal)
        ) ==> (
          Right(SpawnReply.Unread),
          Right(SpawnReply.Said("Fixed.", Integrity.Member)),
          Right(SpawnReply.Silent),
          Right(SpawnReply.Silent)
        )
      }
    }

    test(
      "a parent's children's spend caps are granted in the order they were spawned, a child kept above the reader's clearance among them; another turn's children are not its"
    ) {
      val room = TestLabels.place("task:granted-internal")
      val visibility = (for {
        compartments <- Compartments.of(Vector.empty).left.map(_.toString)
        rooms <- RoomLabels
          .of(Vector(room -> Internal), Labelled.Mapped(Label.Public))
          .left
          .map(_.toString)
        v <- Visibility.of(compartments, rooms, Vector.empty, Vector.empty).left.map(_.toString)
      } yield v).fold(e => throw new java.lang.AssertionError(e), identity)
      withInbox(Uncapped, visibility) { (inbox, store) =>
        val here = Origin.Task("granted-internal", "parent")
        val ana = TestAccounts.account("task:ana-granted")
        def ingested(source: String) = inbox
          .ingest(here, SourceId(source), said("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val parent = ingested("p")
        val other = ingested("q")
        val small =
          SpendCap.of(BigDecimal("0.02")).fold(e => throw new java.lang.AssertionError(e), identity)
        def spawn(of: TurnRef, name: String, within: Place, cap: SpendCap, at: Label) = store.spawns
          .spawned(
            InboxContract.child(of, name, within),
            InboxContract.Coder,
            "Fix the typo.",
            cap,
            Integrity.Member,
            at
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val _ = spawn(parent, "s1-0-granted", here.room, InboxContract.Cap, Label.Public)
        val _ = spawn(parent, "s1-1-granted", room, small, Internal)
        val _ = spawn(other, "s1-0-granted-other", here.room, small, Label.Public)
        val public = Clearance.of(Label.Public)
        (store.grantedAt(parent, public), store.grantedAt(ingested("r"), public)) ==> (
          Right(Vector(InboxContract.Cap, small)),
          Right(Vector.empty)
        )
      }
    }
  }
}

object InboxContract {

  /** The plugin whose occasions the contract records. */
  val Plugin: PluginName = PluginName.literal("meetings")

  /** An occasion of `key`, in a channel's top level, about the document version 7, lapsing at
    * noon.
    */
  def occasion(key: String): Occasion = Occasion(
    Origin.channel("T1", "occasioned"),
    OccasionKey.of(key).getOrElse(throw new java.lang.AssertionError(key)),
    TestOccasions.Brief,
    DocumentVersionId.of(7).getOrElse(throw new java.lang.AssertionError("7")),
    Instant.parse("2026-11-19T12:00:00Z")
  )

  private def realm(within: String): Realm =
    Realm.of("slack", within).fold(e => throw new java.lang.AssertionError(e), identity)

  /** The type every spawned child of the contract is spawned as. */
  val Coder: AgentType =
    AgentType.of("coder").fold(e => throw new java.lang.AssertionError(e), identity)

  /** The spend cap every spawned child of the contract is spawned under. */
  val Cap: SpendCap =
    SpendCap.of(BigDecimal("0.05")).fold(e => throw new java.lang.AssertionError(e), identity)

  /** The run of work `name` in the repository `repository`. */
  /** What a run of work is started from when nothing above public was read. */
  val FromPublic: Classification = Classification(Label.Public)

  def work(repository: String, name: String): Origin.Work =
    (for {
      r <- Repository.of(repository)
      n <- WorkName.of(name)
    } yield new Origin.Work(r, n)).fold(e => throw new java.lang.AssertionError(e), identity)

  /** A child of `parent`, named `name`, within `room`. */
  def child(parent: TurnRef, name: String, room: Place): Origin.Spawned =
    Origin.Spawned(
      parent,
      WorkName.of(name).fold(e => throw new java.lang.AssertionError(e), identity),
      room
    )

  /** A diff of `base`, its stat `stat`, naming `notes.txt` untracked: what git read of a run's
    * branch.
    */
  def diff(base: String, stat: String): CheckoutState.Diff =
    CheckoutState.Diff.of(base, stat, Vector("notes.txt"))

  /** The turn `next` began. */
  def began(next: Either[InboxError, NextTurn]): TurnRef = next match {
    case Right(NextTurn.Started(turn)) => turn
    case other => throw new java.lang.AssertionError(s"no turn began: $other")
  }

  /** What each of a conversation's continuation notes carries of its run's checkout, in order. */
  def checkouts(written: Vector[(Payload, Option[String])]): Vector[CheckoutState] =
    written.collect { case (Payload.Continuation(_, _, _, checkout, _), _) => checkout }

  /** The realms whose word [[Store.vouch]] records. */
  val T1: Realm = realm("T1")
  val T2: Realm = realm("T2")

  /** The domain whose emails [[Store.vouch]] keeps. */
  val Claimed: Set[Domain] =
    Set(Domain.of("example.com").fold(e => throw new java.lang.AssertionError(e), identity))

  /** What a test reads and writes of the store under an inbox: `spend` records a call that
    * cost that many dollars now; `exists`, whether a conversation from an origin exists;
    * `written`, the entries of an origin's conversation in order, each with the name its
    * author's account is named; `dated`, when each of those entries is dated; `believed`, what
    * each is believed at;
    * `periods`, an origin's conversation's periods, oldest first; `close` seals the period a
    * turn is in, its last turn that one; `name` names an account; `reached`, the reach kept
    * for each of an origin's conversation's entries, in order (none for one not heard);
    * `postedBy`, the call an origin's conversation's opening post was made by; `declare` makes
    * the declared schedules these, as of a time; `schedule`, one kept, as the store reads it;
    * `waiting`, the schedules a clock pass at a time takes up, those with a run in flight then
    * those due; `end` ends a run, which its job left, without a
    * reply, and returns once it has; `replied` records a slot's run at a version replied, as of a
    * time, as the run's reply does; `labelled`, the label an origin's conversation was created
    * at; `unreadable` leaves an origin's conversation, which exists, holding what its store
    * reads as `Invalid`; `vouch` records what an account's realm says of it now, by a voucher of
    * [[T1]] and [[T2]] claiming [[Claimed]], as an edge attesting it would; `quiet` makes a
    * room quiet, as a person's command would; `linked`, the link each of an origin's
    * conversation's entries was recorded with, in order, as its speakers read it; `append`
    * adds an entry holding a payload to a turn, after everything in its conversation, as the
    * turn itself would write it; `answers`, how many answers have reached a turn's workflow
    * for a call; `spawns`, where the inbox's spawned children are recorded; `replyAt`, a
    * child's reply read in a transaction at a clearance; `spentOf`, what a child's
    * conversation's calls cost; `spendIn` records a call of a turn that
    * cost that many dollars now; `rung`, the endings of each ring of a child that reached its
    * parent's workflow, oldest first; `branch` answers a turn's ending branch call as its edge
    * would have, with the diff its branch holds; `started`, whether a turn was started, read
    * before [[end]], which waits on it; `grantedAt`, the spend caps a parent's children were
    * granted, read at a clearance.
    */
  final case class Store(
      spend: BigDecimal => Unit,
      exists: Origin => Boolean,
      written: Origin => Vector[(Payload, Option[String])],
      dated: Origin => Vector[Instant],
      believed: Origin => Vector[Integrity],
      periods: Origin => Vector[Period],
      close: TurnRef => Unit,
      name: (Account, String) => Unit,
      reached: Origin => Vector[Option[Reach]],
      postedBy: Origin => Option[CallSlot],
      declare: (Vector[(Declarer, Declared[?])], Instant) => Unit,
      schedule: ScheduleId => Option[Schedule],
      waiting: Instant => Vector[ScheduleId],
      end: TurnRef => Unit,
      replied: (Slot, Int, Instant) => Unit,
      labelled: Origin => Option[Label],
      unreadable: Origin => Unit,
      vouch: Vouched => Unit,
      quiet: Place => Unit,
      linked: Origin => Vector[Option[Href]],
      append: (TurnRef, EntryId, Payload) => Unit,
      answers: (TurnRef, ToolCallId) => Int,
      spawns: SpawnInbox^,
      replyAt: (TurnRef, Clearance) => Either[StoreError, SpawnReply],
      spentOf: TurnRef => Either[StoreError, Cost],
      spendIn: (TurnRef, BigDecimal) => Unit,
      rung: (TurnRef, TurnRef) => Vector[TurnEnding],
      branch: (TurnRef, Option[CheckoutState.Diff]) => Unit,
      started: TurnRef => Boolean,
      grantedAt: (TurnRef, Clearance) => Either[StoreError, Vector[SpendCap]]
  )
}
