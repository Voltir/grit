package grit.core.inbox

import java.time.Instant

import grit.core.act.Delegation
import grit.core.agent.{BranchState, Subagents, WorkBrief}
import grit.core.approval.Approval
import grit.core.edge.{BranchRequest, InMemoryEdges, ToolRequests}
import grit.core.id.{
  AgentType,
  CallSlot,
  ConversationId,
  EntrySeq,
  Href,
  JobName,
  PluginName,
  ScheduleId,
  SourceId,
  ToolCallId,
  TurnRef,
  TurnSeq,
  WorkflowId
}
import grit.core.identity.{Account, Membership, Principal, TestAccounts}
import grit.core.job.{InFlight, InMemorySchedules, LastRun, Slot, Starting}
import grit.core.message.{AssistantBlock, Cost, Message, SpendCap, StopReason, Tokens, Usage}
import grit.core.occasion.{Occasion, OccasionKey}
import grit.core.place.{Place, Repository, WorkName}
import grit.core.speech.{InMemorySpeechStore, Reach}
import grit.core.spend.Budget
import grit.core.store.{
  CheckoutState,
  Conversation,
  Entry,
  InMemoryConversationStore,
  InMemoryEntryStore,
  InMemoryPeriodStore,
  InMemoryPrincipals,
  InMemoryUsageLedger,
  Origin,
  Payload,
  StoreError,
  Tx,
  WentOn
}
import grit.core.visibility.{
  Classification,
  Clearance,
  InMemoryRecorded,
  Integrity,
  Item,
  Label,
  Visibility
}
import grit.dbos.sql.TestTx

/** An in-memory [[Inbox]] and [[SpawnInbox]] for tests, keeping [[InboxContract]], over the in-memory stores it
  * is given: an ingested or heard message is an entry of its conversation, in its open period
  * ([[periods]], opened by the message when none is), its author told to `principals`, its
  * conversation created at its room's label as `visibility` gives it, a direct message's at its
  * person's clearance, the person `person` takes its account to be, and a new one is refused
  * once `ledger`'s spend today reaches `budget`'s cap, today being the day `ledger.now` falls
  * on. No turn runs: a test ends one with [[finish]], and a spawned child's ring is kept in
  * [[returns]].
  *
  * `principals` names an account's speaker by its spelling, linking no two accounts; only
  * `person` can model linking ([[grit.core.store.InMemoryVoucher.principal]]), and the default,
  * [[TestAccounts.principal]], takes every account to be a person of its own whom no realm
  * attests a member. A room's label and quiet, and the people added to groups, are read from
  * `records`, shared with the fakes that record them
  * ([[grit.core.store.InMemoryVoucher.records]]).
  */
final class InMemoryInbox(
    val conversations: InMemoryConversationStore,
    val entries: InMemoryEntryStore,
    val principals: InMemoryPrincipals,
    val ledger: InMemoryUsageLedger,
    budget: Budget,
    initially: Visibility,
    person: Account -> Principal,
    records: InMemoryRecorded,
    requests: ToolRequests
) extends Inbox,
      SpawnInbox {

  // An immutable value, written and read only on the test's own thread, through the calls it
  // makes and waits on.
  @caps.unsafe.untrackedCaptures
  private var visibility = initially

  /** Runs on under `now`, as the SQL inbox does once its engine is reopened under a changed
    * deployment: everything recorded is kept.
    */
  def reopen(now: Visibility): Unit = visibility = now

  /** Has `room` made quiet, as a person's command would. */
  def quiet(room: Place): Unit = {
    val _ = records.room(room)(_.copy(quiet = true))
  }

  /** A transaction under `visibility` alone: what the entry store meets an entry's room's cap by. */
  private def capping: Tx = TestTx.fake(Clearance.of(Label.Public), visibility)

  /** A transaction whose labels in force are `visibility`'s and what is recorded now. */
  private def inForce: Tx = TestTx.inForce(visibility, records.now)

  /** The conversations' periods, over [[entries]]. */
  val periods: InMemoryPeriodStore = new InMemoryPeriodStore(entries)

  /** The schedules whose slots [[startSlot]] starts. */
  val schedules: InMemorySchedules = new InMemorySchedules(records = records)

  /** Where each heard message could be answered, over [[entries]], [[ledger]] and [[conversations]]. */
  val speech: InMemorySpeechStore = new InMemorySpeechStore(entries, ledger, conversations)

  /** The turns started, oldest first; a turn started twice is here once. */
  // Replaced whole by the fake's own methods, which the test calls on its one thread.
  @caps.unsafe.untrackedCaptures
  var started = Vector.empty[TurnRef]

  /** The answers that reached their turns, in order: none [[answer]] refused. */
  @caps.unsafe.untrackedCaptures
  var answers = Vector.empty[(WorkflowId, ToolCallId, Approval)]

  /** When set, every call fails as the database would. */
  @caps.unsafe.untrackedCaptures
  var down = false

  /** When set, every ingest is refused with it, recording nothing: a refusal a test scripts
    * rather than arranges.
    */
  @caps.unsafe.untrackedCaptures
  var refusing: Option[InboxError] = None

  @caps.unsafe.untrackedCaptures
  private var finished = Map.empty[TurnRef, Progress.Done]

  /** Each spawned child that rang its parent, with that parent and the ending it rang with, in
    * order: once per child.
    */
  @caps.unsafe.untrackedCaptures
  var returns = Vector.empty[(TurnRef, TurnRef, TurnEnding)]

  /** Records a call of `turn` that cost `usd` dollars now, as its turn would. */
  def charge(turn: TurnRef, usd: BigDecimal): Unit = {
    val entry = grit.core.id.EntryId(s"spent:${ledger.rows.size}")
    val usage = Usage(Tokens(1), Tokens(1), Tokens.Zero, Some(usd))
    val _ = inTx(ledger.record(entry, turn, turn.workflowId, "m", None, None, usage, Tokens(1)))
  }

  /** Ends `turn` with `reply` (written as its reply entry) and `outcome`. */
  def finish(turn: TurnRef, reply: Option[Message.Assistant], outcome: String): Unit = inTx {
    reply.foreach { r =>
      val next = entries.lockNext(turn.conversationId).fold(e => sys.error(e.toString), identity)
      val level = entries.believed(turn).fold(e => sys.error(e.toString), identity)
      val _ = entries.insert(
        Entry(
          turn.replyId,
          turn.conversationId,
          turn.turnSeq,
          None,
          next.seq,
          Payload.Message(r),
          java.time.Instant.EPOCH,
          level
        )
      )
    }
    finished = finished.updated(turn, Progress.Done(reply, outcome))
  }

  private def inTx[A](body: (Tx^) ?=> A): A = body(using TestTx.fake)

  /** `body` in the fake's transaction at `clearance`, under the visibility it runs on. */
  private def inTxAt[A](clearance: Clearance)(body: (Tx^) ?=> A): A =
    body(using TestTx.fake(clearance, visibility))

  private def unavailable = Left(InboxError.Unavailable("the database is down"))

  /** `origin`'s conversation, as [[conversations]] reads it. */
  private def found(origin: Origin): Either[StoreError, Option[Conversation]] =
    inTx(conversations.find(origin))

  def ingest(
      origin: Origin,
      source: SourceId,
      message: Message.User,
      by: Account,
      link: Option[Href]
  ): Either[InboxError, TurnRef] =
    InboxError
      .unspawned(origin)
      .flatMap(_ => refusing.toLeft(()))
      .flatMap(_ => taken(origin, source, message, by, link))

  /** [[ingest]], unscripted. */
  private def taken(
      origin: Origin,
      source: SourceId,
      message: Message.User,
      by: Account,
      link: Option[Href]
  ): Either[InboxError, TurnRef] =
    origin match {
      case Origin.Direct(account, _) if (account: Account) != by =>
        Left(InboxError.Invalid("a direct message written through another's account"))
      case _ =>
        recorded(
          origin,
          source,
          Payload.Message(message),
          by,
          labelOf(origin),
          None,
          java.time.Instant.EPOCH,
          capped = true,
          link
        )
    }

  /** The label `origin`'s conversation is created at: a direct message's, its person's
    * clearance now; any other's, its room's.
    */
  private def labelOf(origin: Origin): Label = origin match {
    case Origin.Direct(account, _) =>
      Tx.clearanceOf(person(account))(using inForce)
    case Origin.Tui(_, _) | Origin.Slack(_, _, _) | Origin.Room(_, _) | Origin.Thread(_, _, _) |
        Origin.Task(_, _) | Origin.Work(_, _) | Origin.Spawned(_, _, _) =>
      Tx.roomLabel(origin.room)(using inForce)
  }

  def continued(
      origin: Origin,
      source: SourceId,
      task: TurnSeq,
      turn: Int,
      reason: WentOn,
      checkout: CheckoutState,
      by: Account
  ): Either[InboxError, TurnRef] =
    InboxError
      .unspawned(origin)
      .flatMap(_ =>
        if (down) unavailable else continuing(origin, source, task, turn, reason, checkout, by)
      )

  private def continuing(
      origin: Origin,
      source: SourceId,
      task: TurnSeq,
      turn: Int,
      reason: WentOn,
      checkout: CheckoutState,
      by: Account
  ): Either[InboxError, TurnRef] =
    inTx {
      found(origin).flatMap(
        _.fold[Either[StoreError, Option[Entry]]](Right(None))(c =>
          entries.ofTurn(TurnRef(c.id, task)).map(_.minByOption(e => EntrySeq.value(e.seq)))
        )
      )
    }.left
      .map(InboxError.stored)
      .flatMap {
        case Some(first) if principals.author(first.id).contains(by) =>
          recorded(
            origin,
            source,
            Payload.Continuation(task, turn, reason, checkout),
            by,
            labelOf(origin),
            Some(
              WentOn.believed(
                reason,
                checkout,
                first.integrity.meet(Tx.integrityOf(person(by))(using inForce))
              )
            ),
            java.time.Instant.EPOCH,
            capped = true,
            None
          )
        case _ =>
          Left(InboxError.Invalid("a task is continued only by whoever wrote its first message"))
      }

  def occasion(
      origin: Origin,
      plugin: PluginName,
      occasion: Occasion,
      at: Instant,
      believed: Integrity
  ): Either[InboxError, TurnRef] =
    InboxError.unspawned(origin).flatMap { _ =>
      if (origin.place.direct) Left(InboxError.Invalid("an occasion begins no direct message"))
      else
        recorded(
          origin,
          OccasionKey.source(plugin, occasion.key),
          Payload.Occasion(occasion.brief, occasion.about, occasion.key),
          Account.Grit,
          labelOf(origin),
          Some(believed),
          at,
          capped = false,
          None
        )
    }

  def hear(
      origin: Origin,
      source: SourceId,
      text: String,
      by: Account,
      at: java.time.Instant,
      reach: Reach,
      link: Option[Href]
  ): Either[InboxError, Unit] =
    InboxError.unspawned(origin).flatMap(_ => heardAs(origin, source, text, by, at, reach, link))

  private def heardAs(
      origin: Origin,
      source: SourceId,
      text: String,
      by: Account,
      at: java.time.Instant,
      reach: Reach,
      link: Option[Href]
  ): Either[InboxError, Unit] =
    (origin match {
      case Origin.Direct(_, _) => Left(InboxError.Invalid("a direct message is never heard"))
      case _ =>
        recorded(
          origin,
          source,
          Payload.Heard(text),
          by,
          Tx.roomLabel(origin.room)(using inForce),
          None,
          at,
          capped = false,
          link
        )
    }).flatMap { turn =>
      val kept = Reach.heardIn(origin.room, reach)(using inForce)
      inTx(speech.heard(turn, kept)) match {
        // A message recorded as a turn before is not heard, and keeps no reach.
        case Left(StoreError.Invalid(_)) | Right(()) => Right(())
        case Left(other) => Left(InboxError.stored(other))
      }
    }

  /** `payload` recorded as the first entry of a new turn of `origin`'s conversation, dated
    * `at` as the period it opens is, with `link`, unless `source` was recorded before (its turn
    * then) or, when `capped`, the day's spend refuses it.
    */
  private def recorded(
      origin: Origin,
      source: SourceId,
      payload: Payload,
      by: Account,
      label: Label,
      believed: Option[Integrity],
      at: java.time.Instant,
      capped: Boolean,
      link: Option[Href]
  ): Either[InboxError, TurnRef] =
    if (down) unavailable
    else
      inTx {
        val result: Either[StoreError, Either[InboxError, TurnRef]] = for {
          known <- found(origin)
          before <- known.fold(Right(None): Either[StoreError, Option[Entry]])(c =>
            entries.get(InboundId.of(c.id, source))
          )
          refused <- before.fold(
            sealedOf(origin, known).fold[Either[StoreError, Option[InboxError]]](
              if (capped) overDailyCapNow else Right(None)
            )(w => Right(Some(w)))
          )(_ => Right(None))
          turn <- (before, refused) match {
            case (Some(e), _) => Right(Right(TurnRef(e.conversationId, e.turnSeq)))
            case (None, Some(why)) => Right(Left(why))
            case (None, None) =>
              for {
                conversation <- conversations.findOrCreate(origin, by, label)
                id = InboundId.of(conversation.id, source)
                next <- entries.lockNext(conversation.id)
                _ <- periods.openFor(conversation.id, next.turnSeq, at)
                // As the SQL inbox: its author's integrity, met with its room's cap by the store.
                _ <- entries.insert(
                  Entry(
                    id,
                    conversation.id,
                    next.turnSeq,
                    None,
                    next.seq,
                    payload,
                    at,
                    believed.getOrElse(Tx.integrityOf(person(by))(using inForce))
                  )
                )(using capping)
              } yield {
                principals.authored(id, by, link.filter(l => Href.value(l).length <= Href.Chars))
                Right(TurnRef(conversation.id, next.turnSeq))
              }
          }
        } yield turn
        result.left.map(InboxError.stored).flatMap(identity)
      }

  /** [[InboxError.Sealed]] for a direct message whose conversation, `known`, was created at a
    * label its person's clearance does not dominate; `None` otherwise.
    */
  private def sealedOf(
      origin: Origin,
      known: Option[Conversation]
  ): Option[InboxError] = origin match {
    case d @ Origin.Direct(_, _) =>
      known.filter(c => !labelOf(origin).dominates(c.label)).map(_ => InboxError.Sealed(d))
    case Origin.Tui(_, _) | Origin.Slack(_, _, _) | Origin.Room(_, _) | Origin.Thread(_, _, _) |
        Origin.Task(_, _) | Origin.Work(_, _) | Origin.Spawned(_, _, _) =>
      None
  }

  def overDailyCap(): Either[InboxError, Option[InboxError.OverDailyCap]] =
    if (down) unavailable else inTx(overDailyCapNow.left.map(InboxError.stored))

  /** Why the spend on the day `ledger.now` falls on refuses a new message; `None` when it
    * does not.
    */
  private def overDailyCapNow(using Tx^): Either[StoreError, Option[InboxError.OverDailyCap]] =
    budget.cap match {
      case None => Right(None)
      case Some(cap) =>
        val day = budget.today(ledger.now)
        ledger
          .on(day)
          .map(spent =>
            Option.when(!budget.admits(spent))(InboxError.OverDailyCap(spent, cap, day))
          )
    }

  def posted(
      origin: Origin,
      source: SourceId,
      text: String,
      at: Instant,
      request: CallSlot,
      by: Account
  ): Either[InboxError, Boolean] =
    InboxError.unspawned(origin).flatMap(_ => postedAs(origin, source, text, at, request, by))

  private def postedAs(
      origin: Origin,
      source: SourceId,
      text: String,
      at: Instant,
      request: CallSlot,
      by: Account
  ): Either[InboxError, Boolean] =
    if (down) unavailable
    else if (origin.place.direct) Left(InboxError.Invalid("grit's posts begin no direct message"))
    else
      inTx {
        // As the SQL inbox: a channel's top level takes a post as a turn of its own, by source.
        val top = origin match {
          case Origin.Room(_, _) => true
          case _ => false
        }
        val result: Either[StoreError, Boolean] = found(origin).flatMap {
          case Some(c) if !top || entries.everything.exists(_.id == InboundId.of(c.id, source)) =>
            Right(false)
          case _ =>
            for {
              conversation <- conversations.findOrCreate(
                origin,
                by,
                Tx.roomLabel(origin.room)(using inForce)
              )
              next <- entries.lockNext(conversation.id)
              _ <- periods.openFor(conversation.id, next.turnSeq, at)
              posting <- entries.believed(request.turn)
              // As the SQL inbox: the posting turn's integrity, met with its room's cap by the
              // store.
              _ <- entries.insert(
                Entry(
                  InboundId.of(conversation.id, source),
                  conversation.id,
                  next.turnSeq,
                  None,
                  next.seq,
                  Payload.Posted(text),
                  at,
                  posting
                )
              )(using capping)
            } yield {
              if (!top)
                conversations.posts = conversations.posts.updated(conversation.id, request)
              true
            }
        }
        result.left.map(InboxError.stored)
      }

  def begun(origin: Origin): Either[InboxError, Boolean] =
    if (down) unavailable else found(origin).map(_.nonEmpty).left.map(InboxError.stored)

  def ingested(origin: Origin, source: SourceId): Either[InboxError, Option[TurnRef]] =
    if (down) unavailable
    else
      inTx {
        found(origin)
          .flatMap {
            case None => Right(None)
            case Some(c) =>
              entries
                .get(InboundId.of(c.id, source))
                .map(_.collect {
                  case e @ Entry(
                        _,
                        _,
                        _,
                        _,
                        _,
                        Payload.Message(_) | Payload.Continuation(_, _, _, _, _),
                        _,
                        _
                      ) =>
                    TurnRef(e.conversationId, e.turnSeq)
                })
          }
          .left
          .map(InboxError.stored)
      }

  def recorded(origin: Origin, sources: Set[SourceId]): Either[InboxError, Set[SourceId]] =
    if (down) unavailable
    else
      inTx {
        found(origin)
          .map {
            case None => Set.empty
            case Some(c) =>
              sources.filter(s => entries.get(InboundId.of(c.id, s)).exists(_.nonEmpty))
          }
          .left
          .map(InboxError.stored)
      }

  def progress(turn: TurnRef): Either[InboxError, Progress] =
    if (down) unavailable else Right(finished.getOrElse(turn, Progress.Open))

  /** As the SQL inbox decides, over [[schedules]]: a run is in flight while it is started and
    * not finished ([[finish]]), and replied when it finished with a reply.
    */
  def startSlot(
      schedule: ScheduleId,
      version: Option[Int],
      now: Instant
  ): Either[InboxError, Slotted] =
    if (down) unavailable
    else
      schedules.held(schedule) match {
        case None => Right(Slotted.Idle)
        case Some((job, rule, next, last, label, integrity)) =>
          val flight = last.flatMap((slot, running) => running.map(slot -> _)).map { (slot, v) =>
            val turn = runOf(Slot(schedule, slot), job, v)
            val state = turn match {
              case None => InFlight.Unknown
              case Some(t) =>
                finished.get(t) match {
                  case Some(done) => done.reply.fold(InFlight.Ended(v))(_ => InFlight.Replied)
                  case None if started.contains(t) => InFlight.Going(v)
                  case None => InFlight.Unknown
                }
            }
            (turn, state)
          }
          val kept = (e: Either[StoreError, Unit]) => e.left.map(InboxError.stored)
          Starting.of(
            rule,
            next,
            last.map((slot, _) => LastRun(slot, flight.map(_._2))),
            version,
            now
          ) match {
            case Starting.Idle => Right(Slotted.Idle)
            case Starting.Start(at, following, v, superseding) =>
              val slot = Slot(schedule, at)
              recorded(
                slot.origin(job),
                Slot.source(v),
                Payload.Message(slot.opening(job)),
                Account.Grit,
                label,
                Some(integrity),
                now,
                capped = false,
                link = None
              )
                .map { turn =>
                  schedules.start(slot, v, following)
                  if (!started.contains(turn)) started = started :+ turn
                  if (superseding) Slotted.Superseding(turn, slot) else Slotted.Started(turn, slot)
                }
            case Starting.Restart =>
              flight.flatMap(_._1) match {
                case Some(turn) =>
                  if (!started.contains(turn)) started = started :+ turn
                  Right(Slotted.Restarted(turn))
                case None => Left(InboxError.Invalid("a run restarted, with none recorded"))
              }
            case Starting.Fail =>
              last match {
                case Some((slot, _)) =>
                  kept(schedules.failed(schedule, now))
                    .map(_ => Slotted.Failed(Slot(schedule, slot)))
                case None => Left(InboxError.Invalid("a run failed, with none started"))
              }
            case Starting.Miss(at) =>
              kept(schedules.missed(schedule, now)).map(_ => Slotted.Missed(Slot(schedule, at)))
            case Starting.Passed(following) =>
              last match {
                case Some((slot, _)) =>
                  kept(schedules.passed(schedule, following, now))
                    .map(_ => Slotted.Ran(Slot(schedule, slot)))
                case None => Left(InboxError.Invalid("a slot ran, with no run started"))
              }
          }
      }

  /** The turn `slot`'s run at `version`, `job`'s, was recorded as; `None` when it was not. */
  private def runOf(slot: Slot, job: JobName, version: Int): Option[TurnRef] =
    inTx {
      conversations.all.find(_.origin == slot.origin(job)).flatMap { c =>
        entries
          .get(InboundId.of(c.id, Slot.source(version)))
          .toOption
          .flatten
          .map(e => TurnRef(e.conversationId, e.turnSeq))
      }
    }

  def spawned(
      origin: Origin.Work,
      by: Account,
      agent: AgentType,
      brief: String,
      check: Option[grit.core.host.Argv],
      spendCap: SpendCap,
      believed: Integrity,
      classification: Classification
  ): Either[InboxError, TurnRef] =
    if (down) unavailable
    else
      inTx {
        // Begun when its first entry is `by`'s spawn note, else taken: a rerun records nothing.
        found(origin).flatMap(known =>
          known
            .fold[Either[StoreError, Boolean]](Right(true))(c =>
              entries
                .at(c.id, Vector(EntrySeq.First))
                .map(_.headOption match {
                  case None => true
                  case Some(first) =>
                    first.id == InboundId.of(c.id, SpawnSource) &&
                    principals.author(first.id).contains(by)
                })
            )
            .map((_, known.fold(labelOf(origin))(_.label)))
        )
      }.left
        .map(InboxError.stored)
        .flatMap {
          case (false, _) => Left(InboxError.Invalid(InboxError.Taken))
          case (true, label) if !label.dominates(classification.label) =>
            Left(InboxError.Above(Delegation.Refused.Above(classification.label, label)))
          case (true, label) =>
            recorded(
              origin,
              SpawnSource,
              Payload.Spawn(agent, brief, spendCap, check),
              by,
              label,
              Some(believed),
              java.time.Instant.EPOCH,
              capped = true,
              None
            ).flatMap(turn => startTurn(turn).map(_ => turn))
        }

  /** The source a spawn note is recorded under. */
  private val SpawnSource = SourceId("spawn")

  def spawned(
      origin: Origin.Spawned,
      agent: AgentType,
      brief: String,
      spendCap: SpendCap,
      believed: Integrity,
      classification: Label
  ): Either[InboxError, TurnRef] =
    if (down) unavailable
    else if (origin.within.direct)
      Left(InboxError.Invalid("a child is never spawned within a direct message's room"))
    else
      inTx {
        for {
          first <- entries.ofTurn(origin.parent).map(_.minByOption(e => EntrySeq.value(e.seq)))
          known <- found(origin)
        } yield (first.flatMap(f => principals.author(f.id)).filter(_ != Account.Grit), known)
      }.left
        .map(InboxError.stored)
        .flatMap {
          case (Some(by), known) =>
            val label = known.fold(labelOf(origin))(_.label)
            if (!label.dominates(classification))
              Left(InboxError.Above(Delegation.Refused.Above(classification, label)))
            else
              recorded(
                origin,
                SourceId("spawn"),
                Payload.Spawn(agent, brief, spendCap),
                by,
                label,
                Some(believed),
                java.time.Instant.EPOCH,
                capped = true,
                None
              ).flatMap(turn => startTurn(turn).map(_ => turn))
          case (None, _) => Left(InboxError.Invalid(InboxError.Unwritten))
        }

  /** What a send-back reads of a run before it decides, as `Recorder.SentBack` reads it. */
  private final case class SentBack(
      origin: Origin,
      newest: TurnRef,
      number: Int,
      task: TurnSeq,
      label: Label,
      integrity: Integrity,
      again: Boolean
  )

  def sentBack(
      run: TurnRef,
      findings: WentOn.Findings,
      by: Account,
      believed: Integrity,
      classification: Label,
      waiter: Option[TurnRef]
  ): Either[InboxError, NextTurn] =
    if (down) unavailable
    else
      inTx(sendingBack(run, findings, by, classification)).left
        .map(InboxError.stored)
        .flatMap(identity)
        .flatMap(found =>
          if (found.again) startTurn(found.newest).map(_ => NextTurn.Started(found.newest))
          else
            ended(found.newest).flatMap {
              case None => Right(NextTurn.Running)
              case Some(_) if found.number >= SpawnInbox.Turns =>
                Right(NextTurn.Spent(SpawnInbox.Turns))
              case Some(_) => beginning(found, findings, by, believed, waiter)
            }
        )

  /** The run `run` names as a send-back reads it: its newest turn, that turn's number, its task,
    * and its spawn note's label and worth, whether the newest turn already began with `findings`.
    */
  private def sendingBack(
      run: TurnRef,
      findings: WentOn.Findings,
      by: Account,
      classification: Label
  )(using Tx^): Either[StoreError, Either[InboxError, SentBack]] =
    for {
      known <- conversations.get(run.conversationId)
      note <- known.fold(Right(None): Either[StoreError, Option[Entry]])(c =>
        entries.at(c.id, Vector(EntrySeq.First)).map(_.headOption)
      )
      newest <- known.fold(Right(None): Either[StoreError, Option[TurnRef]])(c => newestOf(c.id))
      first <- newest.fold(Right(None): Either[StoreError, Option[Entry]])(firstEntryOf)
    } yield (known, note, newest) match {
      case (Some(c), Some(note), Some(newest)) if isRun(c.id, note) =>
        if (!principals.author(note.id).contains(by)) Left(InboxError.NotAsker(by))
        else if (!c.label.dominates(classification))
          Left(InboxError.Above(Delegation.Refused.Above(classification, c.label)))
        else
          Right(
            SentBack(
              c.origin,
              newest,
              numberOf(first),
              note.turnSeq,
              c.label,
              note.integrity,
              again(first, findings)
            )
          )
      case _ => Left(InboxError.Invalid(InboxError.NotARun))
    }

  /** The next turn of the run `found` reads, recorded as [[SpawnInbox.sentBack]] records it,
    * carrying the branch its newest turn read, and started. The read is made in the fake's
    * transaction at the run's label, as the inbox reads it: a run kept above Public still
    * continues with the branch its turn read.
    */
  private def beginning(
      found: SentBack,
      findings: WentOn.Findings,
      by: Account,
      believed: Integrity,
      waiter: Option[TurnRef]
  ): Either[InboxError, NextTurn] = {
    val checkout = inTxAt(Clearance.of(found.label)) {
      val read: Either[StoreError, Option[BranchState]] =
        conversations
          .get(found.newest.conversationId)
          .flatMap(
            _.fold[Either[StoreError, Option[BranchState]]](Right(None))(c =>
              BranchRequest.read(requests, c, found.newest.turnSeq)
            )
          )
      read.toOption.flatten.fold(CheckoutState.Unread)(BranchRequest.checkout)
    }
    recorded(
      found.origin,
      SourceId(s"reviewed:${found.number + 1}"),
      Payload.Continuation(found.task, found.number + 1, findings, checkout, waiter),
      by,
      found.label,
      Some(WentOn.believed(findings, checkout, found.integrity.meet(believed))),
      java.time.Instant.EPOCH,
      capped = true,
      None
    ).flatMap(turn => startTurn(turn).map(_ => NextTurn.Started(turn)))
  }

  /** The newest turn of `conversation`; `None` when it has none. */
  private def newestOf(conversation: ConversationId)(using
      Tx^
  ): Either[StoreError, Option[TurnRef]] =
    entries.list(conversation).map(_.map(_.turnSeq).maxOption.map(TurnRef(conversation, _)))

  /** `turn`'s first entry, the one furthest back in it; `None` when it has none. */
  private def firstEntryOf(turn: TurnRef)(using Tx^): Either[StoreError, Option[Entry]] =
    entries.ofTurn(turn).map(_.minByOption(e => EntrySeq.value(e.seq)))

  /** Whether `note`, `conversation`'s first entry, is the run's spawn note: a spawn payload
    * recorded under the spawn's source, as the SQL inbox reads it.
    */
  private def isRun(conversation: ConversationId, note: Entry): Boolean =
    note.id == InboundId.of(conversation, SpawnSource) && (note.payload match {
      case Payload.Spawn(_, _, _, _) => true
      case _ => false
    })

  /** The number `first` gives its turn: the continuation's, or 1 for a turn begun otherwise. */
  private def numberOf(first: Option[Entry]): Int = first.map(_.payload) match {
    case Some(Payload.Continuation(_, turn, _, _, _)) => turn
    case _ => 1
  }

  /** Whether `first` is a continuation for `findings`' reason: a rerun of the same send-back. */
  private def again(first: Option[Entry], findings: WentOn.Findings): Boolean =
    first.exists(_.payload match {
      case Payload.Continuation(_, _, reason, _, _) => reason == findings
      case _ => false
    })

  /** The child a turn of `conversation` spawned, named `name`, as [[SpawnInbox.child]] reads it:
    * the conversation whose origin is that spawn, its spawn note's type, cap and writer, and its
    * newest turn.
    */
  def child(
      conversation: ConversationId,
      name: WorkName
  ): Either[InboxError, Option[SpawnInbox.Child]] =
    if (down) unavailable
    else
      inTx {
        conversations.all
          .find(_.origin match {
            case Origin.Spawned(parent, spawned, _) =>
              parent.conversationId == conversation && spawned == name
            case _ => false
          })
          .fold[Either[StoreError, Option[SpawnInbox.Child]]](Right(None))(c =>
            for {
              note <- entries.at(c.id, Vector(EntrySeq.First)).map(_.headOption)
              newest <- newestOf(c.id)
            } yield (note, newest) match {
              case (Some(n), Some(turn)) =>
                (n.payload, principals.author(n.id)) match {
                  case (Payload.Spawn(agent, _, cap, _), Some(by)) =>
                    Some(SpawnInbox.Child(turn, agent, cap, by))
                  case _ => None
                }
              case _ => None
            }
          )
      }.left.map(InboxError.stored)

  def ended(child: TurnRef): Either[InboxError, Option[TurnEnding]] =
    if (down) unavailable else Right(finished.get(child).map(_.ending))

  /** As the SQL inbox reads it: a reply entry kept at its conversation's label, `Unread` when
    * the transaction's clearance does not read that label in its room (the entry store under
    * this fake keeps no label of its own).
    */
  def reply(child: TurnRef)(using tx: Tx^): Either[StoreError, SpawnReply] =
    Right(entries.everything.find(_.id == child.replyId) match {
      case None => SpawnReply.Silent
      case Some(e) =>
        val read = conversations.all
          .find(_.id == child.conversationId)
          .forall(c => Tx.clearance(tx).reads(Item.InRoom(c.origin.room), c.label))
        e.payload match {
          case _ if !read => SpawnReply.Unread
          case Payload.Message(a: Message.Assistant) =>
            SpawnReply.Said(AssistantBlock.text(a.blocks), e.integrity)
          case _ => SpawnReply.Silent
        }
    })

  def spent(turn: TurnRef)(using Tx^): Either[StoreError, Cost] =
    ledger.conversation(turn.conversationId).map(_.cost)

  def granted(parent: TurnRef)(using Tx^): Either[StoreError, Vector[SpendCap]] =
    Right(
      conversations.all
        .filter(c =>
          c.origin match {
            case Origin.Spawned(p, _, _) => p == parent
            case _ => false
          }
        )
        .flatMap(c =>
          entries.everything.collectFirst {
            case e if e.conversationId == c.id =>
              e.payload match {
                case Payload.Spawn(_, _, cap, _) => Some(cap)
                case _ => None
              }
          }.flatten
        )
        .toVector
    )

  def returned(child: TurnRef, ending: TurnEnding): Either[InboxError, Unit] =
    if (down) unavailable
    else
      inTx {
        for {
          found <- conversations.get(child.conversationId)
          first <- firstEntryOf(child)
        } yield (found, SpawnInbox.waiterOf(first))
      }.left.map(InboxError.stored).flatMap {
        case (Some(_), Some(w)) => rang(w, child, ending)
        case (Some(Conversation(_, Origin.Spawned(parent, _, _), _, _, _)), None) =>
          rang(parent, child, ending)
        case (Some(Conversation(_, Origin.Work(_, _), _, _, _)), None) => Right(())
        case _ => Left(InboxError.Invalid("only a spawned child returns to a parent"))
      }

  /** Rings `to` that `child` ended as `ending`, kept once per child; `NoSuchTurn` when `to` never
    * ran.
    */
  private def rang(to: TurnRef, child: TurnRef, ending: TurnEnding): Either[InboxError, Unit] =
    if (!started.contains(to)) Left(InboxError.NoSuchTurn(to.workflowId))
    else {
      if (!returns.exists(_._2 == child)) returns = returns :+ (to, child, ending)
      Right(())
    }

  def startTurn(turn: TurnRef): Either[InboxError, Unit] =
    if (down) unavailable
    else
      inTx(conversations.get(turn.conversationId)).left.map(InboxError.stored).flatMap { c =>
        c.flatMap(c => Slot.of(c.origin)) match {
          case Some(slot) => Left(InboxError.SlotRun(slot))
          case None =>
            if (!started.contains(turn)) started = started :+ turn
            Right(())
        }
      }

  def answer(
      workflow: WorkflowId,
      call: ToolCallId,
      approval: Approval,
      by: Account
  ): Either[InboxError, Unit] =
    if (down) unavailable
    else
      TurnRef.fromWorkflowId(workflow).toRight(InboxError.NoSuchTurn(workflow)).flatMap { turn =>
        inTx(for {
          kept <- entries.ofTurn(turn)
          conversation <- conversations.get(turn.conversationId)
        } yield {
          val first = kept.headOption.map(first => principals.author(first.id).map(person))
          conversation
            .map(_.origin)
            .fold(Right(None))(_.asker(first)(account => Right(Some(person(account)))))
            .map(asker => InboxError.answering(workflow, call, by, kept, asker, ledger.now))
        }).flatten.left
          .map(InboxError.stored)
          .flatMap(_.toLeft(()))
          .map(_ => answers = answers :+ ((workflow, call, approval)))
      }
}

object InMemoryInbox {

  /** Empty in-memory stores, under `visibility`, taking an account's person to be as `person`
    * says and what a trusted realm attests it as `membership` says, reading what `records`
    * holds of rooms and groups, and reading a run sent findings back to through `requests`. Its
    * transactions are opened at public clearance, so it reads only a run kept at Public.
    */
  def fresh(
      budget: Budget = Budget(java.time.ZoneOffset.UTC, None),
      visibility: Visibility = Visibility.Shipped,
      person: Account -> Principal = TestAccounts.principal,
      records: InMemoryRecorded = new InMemoryRecorded(),
      membership: Account -> Membership = _ => Membership.None,
      requests: ToolRequests = new InMemoryEdges
  ): InMemoryInbox = {
    val conversations = new InMemoryConversationStore
    new InMemoryInbox(
      conversations,
      new InMemoryEntryStore(room =
        Some(id => conversations.all.find(_.id == id).map(_.origin.room))
      ),
      new InMemoryPrincipals(membership),
      new InMemoryUsageLedger,
      budget,
      visibility,
      person,
      records,
      requests
    )
  }

  /** `asked` started in `inbox` as grit's own, believed at `WritesOut`, from `from`, as
    * [[SpawnInbox.runOf]] reads it among `types` and `hosted`; its first turn ended replying
    * `reply`: that turn.
    */
  def ranBefore(
      inbox: InMemoryInbox,
      types: Subagents,
      hosted: Set[Repository],
      asked: WorkBrief,
      from: Classification,
      reply: String
  ): TurnRef = {
    val turn = SpawnInbox
      .runOf(types, hosted, Integrity.WritesOut, asked)
      .flatMap(SpawnInbox.started(inbox, _, Account.Grit, from))
      .fold(e => throw new java.lang.AssertionError(s"$e"), _.turn)
    val said: Message.Assistant = Message.Assistant(
      Vector(AssistantBlock.Text(reply)),
      StopReason.EndTurn,
      Usage.Zero,
      "m"
    )
    inbox.finish(turn, Some(said), s"${TurnEnding.Replied}: $reply")
    turn
  }
}
