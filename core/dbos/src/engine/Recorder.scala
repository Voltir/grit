package grit.dbos.engine

import java.time.Instant

import grit.core.act.Delegation
import grit.core.id.{
  AgentType,
  ConversationId,
  EntryId,
  EntrySeq,
  Href,
  PluginName,
  SourceId,
  TriageRef,
  TurnRef,
  TurnSeq
}
import grit.core.identity.Account
import grit.core.inbox.{InboundId, InboxError, SpawnInbox}
import grit.core.message.{Message, SpendCap}
import grit.core.occasion.{Occasion, OccasionKey}
import grit.core.place.WorkName
import grit.core.speech.{Reach, SpeechStore}
import grit.core.spend.{Budget, Spending}
import grit.core.stitch.Opening
import grit.core.store.{
  CheckoutState,
  ConversationStore,
  Entry,
  EntryStore,
  Origin,
  Payload,
  PeriodStore,
  StoreError,
  Tx,
  WentOn
}
import grit.core.visibility.{Classification, Integrity, Label}
import grit.dbos.sql.{SqlIdentities, SqlRooms, SqlStatements}

/** How the inbox records what an edge hands it, each in the transaction open: what it writes,
  * and what that starts, never started here. A message is refused once `spending` says the
  * day's spend has reached `budget`'s cap, where the inbox caps it.
  */
private[engine] final class Recorder(
    conversations: ConversationStore,
    entries: EntryStore,
    periods: PeriodStore,
    speech: SpeechStore,
    spending: Spending,
    budget: Budget
) {

  /** `text` recorded as heard in `origin`'s room at `at`, `reach` where grit could answer it,
    * and what that starts: a message recorded before as heard is heard again (its triage
    * starts again, which runs once), one recorded before as said to grit is not.
    */
  def heard(
      origin: Origin,
      source: SourceId,
      text: String,
      by: Account,
      at: Instant,
      reach: Reach,
      link: Option[Href]
  )(using Tx^): Either[StoreError, Starts.Heard] =
    roomOf(origin)
      .flatMap(label =>
        recorded(origin, source, Payload.Heard(text), by, label, None, at, capped = false, link)
      )
      .flatMap {
        case Left(_) => Right(Starts.Heard(None, None))
        case Right(turn) =>
          for {
            entry <- entries.get(InboundId.of(turn.conversationId, source))
            period <- periods.of(turn)
            triage <- entry.map(_.payload) match {
              // A message recorded as a turn before is not heard, and not triaged.
              case Some(Payload.Heard(_)) =>
                speech
                  .heard(turn, Reach.heardIn(origin.room, reach))
                  .map(_ => period.map(p => TriageRef(p.ref, turn.turnSeq)))
              case _ => Right(None)
            }
            opening <- openingOf(turn)
          } yield Starts.Heard(opening, triage)
      }

  /** `message` recorded as said to grit at `at`, and what that starts; refused over the day's
    * cap when it is new, or as [[recorded]] refuses it.
    */
  def said(
      origin: Origin,
      source: SourceId,
      message: Message.User,
      by: Account,
      at: Instant,
      link: Option[Href]
  )(using Tx^): Either[StoreError, Either[InboxError, Starts.Said]] =
    conversations
      .find(origin)
      .flatMap {
        // No conversation yet: the message is new, and is refused over the cap before its
        // conversation is created.
        case None =>
          overDailyCapAt(at).flatMap {
            case Some(refused) => Right(Left(refused))
            case None =>
              roomOf(origin).flatMap(label =>
                recorded(
                  origin,
                  source,
                  Payload.Message(message),
                  by,
                  label,
                  None,
                  at,
                  capped = true,
                  link
                )
              )
          }
        case Some(_) =>
          roomOf(origin).flatMap(label =>
            recorded(
              origin,
              source,
              Payload.Message(message),
              by,
              label,
              None,
              at,
              capped = true,
              link
            )
          )
      }
      .flatMap {
        case Left(refused) => Right(Left(refused))
        case Right(turn) => openingOf(turn).map(opening => Right(Starts.Said(opening, turn)))
      }

  /** grit's note beginning turn `turn` of the task turn `task` of `origin`'s conversation began,
    * recorded at `at` through `by` as [[grit.core.inbox.Inbox.continued]] says, believed at the
    * task's first entry's integrity met with `by`'s now; refused as it says.
    */
  def continued(
      origin: Origin,
      source: SourceId,
      task: TurnSeq,
      turn: Int,
      reason: WentOn,
      checkout: CheckoutState,
      by: Account,
      at: Instant
  )(using Tx^): Either[StoreError, Either[InboxError, TurnRef]] =
    conversations.find(origin).flatMap {
      case None => Right(Left(InboxError.Invalid("no conversation to continue a task in")))
      case Some(c) =>
        for {
          first <- firstOf(TurnRef(c.id, task))
          integrity <- integrityOf(by)
          result <- first match {
            case Some((f, account)) if account == SqlIdentities.written(by) =>
              recorded(
                origin,
                source,
                Payload.Continuation(task, turn, reason, checkout),
                by,
                c.label,
                Some(WentOn.believed(reason, checkout, f.integrity.meet(integrity))),
                at,
                capped = true,
                None
              )
            case _ =>
              Right(
                Left(
                  InboxError.Invalid("a task is continued only by whoever wrote its first message")
                )
              )
          }
        } yield result
    }

  /** `turn`'s message as an [[Opening]] of its conversation, read in the transaction open;
    * `None` when it is not one.
    */
  def openingOf(turn: TurnRef)(using Tx^): Either[StoreError, Option[Opening]] =
    for {
      conversation <- conversations.get(turn.conversationId)
      all <- entries.list(turn.conversationId)
    } yield conversation.flatMap(Opening.of(_, all, turn))

  /** Why the day's spend at `now` refuses a new message; `None` when it does not. */
  def overDailyCapAt(now: Instant)(using Tx^): Either[StoreError, Option[InboxError.OverDailyCap]] =
    budget.cap match {
      case None => Right(None)
      case Some(cap) =>
        val day = budget.today(now)
        spending
          .on(day)
          .map(spent =>
            Option.when(!budget.admits(spent))(InboxError.OverDailyCap(spent, cap, day))
          )
    }

  /** The label a conversation an edge's message begins from `origin` is created at. */
  def roomOf(origin: Origin)(using Tx^): Either[StoreError, Label] =
    SqlRooms.label(origin)

  /** `turn`'s first entry, the one furthest back in it; `None` when the transaction reads none. */
  private[engine] def firstEntryOf(turn: TurnRef)(using Tx^): Either[StoreError, Option[Entry]] =
    entries.ofTurn(turn).map(_.minByOption(e => EntrySeq.value(e.seq)))

  /** `turn`'s first entry and the account that wrote it, as `grit.inbound` keeps it; `None` for
    * a turn with no first entry this transaction reads, or one no account is kept for.
    */
  private def firstOf(turn: TurnRef)(using Tx^): Either[StoreError, Option[(Entry, String)]] =
    for {
      first <- firstEntryOf(turn)
      wrote <- first.fold[Either[StoreError, Option[String]]](Right(None))(f =>
        SqlStatements
          .many("SELECT account FROM grit.inbound WHERE entry_id = ?")(
            _.setString(1, EntryId.value(f.id))
          )(_.getString(1))
          .map(_.headOption)
      )
    } yield first.zip(wrote)

  /** A run of work's root recorded at `at` as [[grit.core.inbox.SpawnInbox.spawned]] says,
    * through `by`, believed at `believed`, and refused as it says, before its conversation is
    * made.
    */
  def spawned(
      origin: Origin.Work,
      by: Account,
      agent: AgentType,
      brief: String,
      check: Option[grit.core.host.Argv],
      spendCap: SpendCap,
      believed: Integrity,
      classification: Classification,
      at: Instant
  )(using Tx^): Either[StoreError, Either[InboxError, TurnRef]] =
    for {
      known <- conversations.find(origin)
      // Begun when it has no entry yet, or begins with `by`'s note; anything else has taken it.
      begun <- known.fold[Either[StoreError, Boolean]](Right(true))(c =>
        noteOf(c.id).map {
          case Recorder.Begun.Unbegun => true
          case Recorder.Begun.Noted(_, _, wrote) => wrote.contains(by)
          case Recorder.Begun.Otherwise => false
        }
      )
      label <- known.fold(roomOf(origin))(c => Right(c.label))
      // Refused before its conversation is made, so a refusal records nothing.
      over <- known.fold(overDailyCapAt(at))(_ => Right(None))
      turn <- (begun, label.dominates(classification.label), over) match {
        case (false, _, _) => Right(Left(InboxError.Invalid(InboxError.Taken)))
        case (true, false, _) =>
          Right(Left(InboxError.Above(Delegation.Refused.Above(classification.label, label))))
        case (true, true, Some(refused)) => Right(Left(refused))
        case (true, true, None) =>
          recorded(
            origin,
            Recorder.SpawnSource,
            Payload.Spawn(agent, brief, spendCap, check),
            by,
            label,
            Some(believed),
            at,
            capped = true,
            None
          )
      }
    } yield turn

  /** The newest turn of `conversation`, as [[Recorder.run]] reads it; `None` when it has none. */
  private def newestOf(conversation: ConversationId)(using
      Tx^
  ): Either[StoreError, Option[TurnRef]] =
    SqlStatements
      .one("SELECT max(turn_seq) FROM grit.entries WHERE conversation_id = ?::uuid")(
        _.setString(1, ConversationId.value(conversation))
      )(_.getLong(1))
      .map(_.map(newest => TurnRef(conversation, TurnSeq(newest))))

  /** The child a turn of `conversation` spawned, named `name`, as [[SpawnInbox.child]] reads it:
    * the conversation whose origin is that spawn, its spawn note's type, cap and writer, and its
    * newest turn.
    */
  private[engine] def child(
      conversation: ConversationId,
      name: WorkName
  )(using Tx^): Either[StoreError, Option[SpawnInbox.Child]] =
    spawnedBy(conversation, name).flatMap {
      case None => Right(None)
      case Some(id) =>
        for {
          note <- noteOf(id)
          newest <- newestOf(id)
        } yield (note, newest) match {
          case (Recorder.Begun.Noted(note, cap, Some(by)), Some(turn)) =>
            note.payload match {
              case Payload.Spawn(agent, _, _, _) => Some(SpawnInbox.Child(turn, agent, cap, by))
              case _ => None
            }
          case _ => None
        }
    }

  /** The conversation a turn of `conversation` began as the spawn of `name`, by the name and
    * parent its origin keeps; `None` when it began none. A spawned child's origin names its
    * parent's turn, whose sequence its name hashes, so the name is unique within the parent.
    */
  private def spawnedBy(conversation: ConversationId, name: WorkName)(using
      Tx^
  ): Either[StoreError, Option[ConversationId]] =
    SqlStatements
      .one(
        """SELECT id FROM grit.conversations
          | WHERE origin @> jsonb_build_object(
          |   'kind', 'spawned', 'conversation', ?::text, 'name', ?::text)""".stripMargin
      )(ps => {
        ps.setString(1, ConversationId.value(conversation))
        ps.setString(2, WorkName.value(name))
      })(_.getString(1))
      .map(_.map(ConversationId(_)))

  /** The run of work `origin` names when its spawn note was written through `by`: its newest
    * turn and the cap its note holds; `None` for no such conversation, one begun otherwise, or
    * one begun through another account.
    */
  def run(origin: Origin.Work, by: Account)(using
      Tx^
  ): Either[StoreError, Option[(TurnRef, SpendCap)]] =
    conversations.find(origin).flatMap {
      case None => Right(None)
      case Some(c) =>
        noteOf(c.id).flatMap {
          case Recorder.Begun.Noted(_, cap, Some(wrote)) if wrote == by =>
            newestOf(c.id).map(_.map(newest => (newest, cap)))
          case _ => Right(None)
        }
    }

  /** The run the conversation of `run` names, as a send-back reads it ([[Recorder.sentBack]]'s
    * first steps, in the transaction open, the run's newest turn read there afresh): the newest
    * turn, its number, the run's task, and its spawn note's label and worth, whether the newest
    * turn already began with `findings`.
    */
  private[engine] def sendBack(
      run: TurnRef,
      findings: WentOn.Findings,
      by: Account,
      classification: Label
  )(using Tx^): Either[StoreError, Either[InboxError, Recorder.SentBack]] =
    conversations.get(run.conversationId).flatMap {
      case None => Right(Left(InboxError.Invalid(InboxError.NotARun)))
      case Some(c) =>
        for {
          begun <- noteOf(c.id)
          newest <- newestOf(c.id)
          first <- newest.fold[Either[StoreError, Option[Entry]]](Right(None))(firstEntryOf)
        } yield (begun, newest) match {
          case (Recorder.Begun.Noted(note, _, Some(wrote)), Some(newest)) if wrote == by =>
            if (!c.label.dominates(classification))
              Left(InboxError.Above(Delegation.Refused.Above(classification, c.label)))
            else
              Right(
                Recorder.SentBack(
                  c.origin,
                  newest,
                  Recorder.numberOf(first),
                  note.turnSeq,
                  c.label,
                  note.integrity,
                  Recorder.again(first, findings)
                )
              )
          case (Recorder.Begun.Noted(_, _, _), _) => Left(InboxError.NotAsker(by))
          case _ => Left(InboxError.Invalid(InboxError.NotARun))
        }
    }

  /** `found`'s next turn recorded at `at` as [[grit.core.inbox.SpawnInbox.sentBack]] records
    * it: grit's note of `findings`, carrying `checkout`, written through `by`, believed at
    * `found`'s spawn note met with `believed` and then as [[WentOn.believed]] allows, `waiter`
    * the turn rung once it ends.
    */
  private[engine] def sentBack(
      found: Recorder.SentBack,
      findings: WentOn.Findings,
      by: Account,
      believed: Integrity,
      checkout: CheckoutState,
      waiter: Option[TurnRef],
      at: Instant
  )(using Tx^): Either[StoreError, Either[InboxError, TurnRef]] =
    recorded(
      found.origin,
      SourceId(s"reviewed:${found.number + 1}"),
      Payload.Continuation(found.task, found.number + 1, findings, checkout, waiter),
      by,
      found.label,
      Some(WentOn.believed(findings, checkout, found.integrity.meet(believed))),
      at,
      capped = true,
      None
    )

  /** How `conversation` begins, as the transaction reads it: no entry yet, a spawn note with the
    * cap it holds and the account it was written through, or anything else.
    */
  private def noteOf(conversation: ConversationId)(using Tx^): Either[StoreError, Recorder.Begun] =
    entries
      .at(conversation, Vector(EntrySeq.First))
      .flatMap(_.headOption match {
        case None => Right(Recorder.Begun.Unbegun)
        case Some(first) =>
          first.payload match {
            case Payload.Spawn(_, _, cap, _)
                if first.id == InboundId.of(conversation, Recorder.SpawnSource) =>
              firstOf(TurnRef(conversation, first.turnSeq))
                .flatMap(
                  _.fold(Right(None))((_, account) => SqlIdentities.read(account).map(Some(_)))
                )
                .map(Recorder.Begun.Noted(first, cap, _))
            case _ => Right(Recorder.Begun.Otherwise)
          }
      })

  /** A spawned child's root recorded at `at` as [[grit.core.inbox.SpawnInbox.spawned]] says,
    * through the account that wrote its parent's first entry, believed at `believed`, and
    * refused as it says, before its conversation is made.
    */
  def spawned(
      origin: Origin.Spawned,
      agent: AgentType,
      brief: String,
      spendCap: SpendCap,
      believed: Integrity,
      classification: Label,
      at: Instant
  )(using Tx^): Either[StoreError, Either[InboxError, TurnRef]] =
    if (origin.within.direct)
      Right(Left(InboxError.Invalid("a child is never spawned within a direct message's room")))
    else
      firstOf(origin.parent)
        .flatMap(_.fold(Right(None))((_, account) => SqlIdentities.read(account).map(Some(_))))
        .map(_.filter(_ != Account.Grit))
        .flatMap {
          case Some(by) =>
            for {
              known <- conversations.find(origin)
              label <- known.fold(roomOf(origin))(c => Right(c.label))
              over <- known.fold(overDailyCapAt(at))(_ => Right(None))
              turn <- (label.dominates(classification), over) match {
                case (false, _) =>
                  Right(Left(InboxError.Above(Delegation.Refused.Above(classification, label))))
                case (true, Some(refused)) => Right(Left(refused))
                case (true, None) =>
                  recorded(
                    origin,
                    Recorder.SpawnSource,
                    Payload.Spawn(agent, brief, spendCap),
                    by,
                    label,
                    Some(believed),
                    at,
                    capped = true,
                    None
                  )
              }
            } yield turn
          case None => Right(Left(InboxError.Invalid(InboxError.Unwritten)))
        }

  /** `occasion`, `plugin`'s, recorded at `at` as [[grit.core.inbox.Inbox.occasion]] says, grit's
    * own, believed at `believed`, never refused over the cap.
    */
  def occasion(
      origin: Origin,
      plugin: PluginName,
      occasion: Occasion,
      at: Instant,
      believed: Integrity
  )(using Tx^): Either[StoreError, Either[InboxError, TurnRef]] =
    roomOf(origin).flatMap(label =>
      recorded(
        origin,
        OccasionKey.source(plugin, occasion.key),
        Payload.Occasion(occasion.brief, occasion.about, occasion.key),
        Account.Grit,
        label,
        Some(believed),
        at,
        capped = false,
        None
      )
    )

  /** `payload` recorded as the first entry of a new turn, in the transaction open, dated `at`
    * as the period it opens is, its conversation created at `label` if it is new, believed at
    * `believed`, else at what `by` is believed at ([[integrityOf]]): its existing turn when `source`
    * was recorded before, else, when `capped`, refused over the cap of the day `at` falls on,
    * else a new turn.
    */
  def recorded(
      origin: Origin,
      source: SourceId,
      payload: Payload,
      by: Account,
      label: Label,
      believed: Option[Integrity],
      at: Instant,
      capped: Boolean,
      link: Option[Href]
  )(using Tx^): Either[StoreError, Either[InboxError, TurnRef]] =
    for {
      conversation <- conversations.findOrCreate(origin, by, label)
      id = InboundId.of(conversation.id, source)
      // Serialises ingest per conversation: a concurrent ingest waits here, then sees
      // this one's entry and its sequence numbers.
      next <- entries.lockNext(conversation.id)
      existing <- entries.get(id)
      refused <- existing.fold(
        sealedOf(origin, conversation.label).flatMap(
          _.fold[Either[StoreError, Option[InboxError]]](
            if (capped) overDailyCapAt(at) else Right(None)
          )(why => Right(Some(why)))
        )
      )(_ => Right(None))
      turn <- (existing, refused) match {
        case (Some(entry), _) => Right(Right(TurnRef(entry.conversationId, entry.turnSeq)))
        case (None, Some(why)) => Right(Left(why))
        case (None, None) =>
          (for {
            _ <- periods.openFor(conversation.id, next.turnSeq, at)
            integrity <- believed.fold(integrityOf(by))(Right(_))
          } yield integrity).flatMap { integrity =>
            entries
              .insert(
                Entry(
                  id,
                  conversation.id,
                  next.turnSeq,
                  None,
                  next.seq,
                  payload,
                  at,
                  integrity
                )
              )
              .flatMap(_ => Recorder.authored(id, by, link))
              .map(_ => Right(TurnRef(conversation.id, next.turnSeq)))
          }
      }
    } yield turn

  /** Why a new message in `origin`'s conversation, created at `label`, is refused as
    * [[InboxError.Sealed]]: a direct message's thread whose label its person's clearance now
    * does not dominate; `None` for any other.
    */
  private def sealedOf(origin: Origin, label: Label)(using
      Tx^
  ): Either[StoreError, Option[InboxError]] =
    origin match {
      case d @ Origin.Direct(_, _) =>
        SqlRooms
          .label(d)
          .map(now => Option.when(!now.dominates(label))(InboxError.Sealed(d)))
      case Origin.Tui(_, _) | Origin.Slack(_, _, _) | Origin.Room(_, _) | Origin.Thread(_, _, _) |
          Origin.Task(_, _) | Origin.Work(_, _) | Origin.Spawned(_, _, _) =>
        Right(None)
    }

  /** What `by`'s words are believed at as they enter grit, before their room's cap
    * ([[Tx.integrityOf]] of whom it is linked to now); an account never seen is
    * [[Integrity.Outside]], anyone else's.
    */
  private def integrityOf(by: Account)(using Tx^): Either[StoreError, Integrity] =
    SqlIdentities.person(by).map(_.fold(Integrity.Outside)(Tx.integrityOf(_)))
}

private[dbos] object Recorder {

  /** The source a spawned child's root is recorded under: one root to its conversation. */
  val SpawnSource: SourceId = SourceId("spawn")

  /** How a conversation begins ([[Recorder.noteOf]]). */
  private enum Begun {
    case Unbegun
    case Noted(first: Entry, cap: SpendCap, by: Option[Account])
    case Otherwise
  }

  /** What a send-back reads of a run before it decides ([[Recorder.sendBack]]): the run's origin and
    * spawn note's label and worth, its newest turn and that turn's number, the run's task, and
    * whether the newest turn already began with the findings.
    */
  private[engine] final case class SentBack(
      origin: Origin,
      newest: TurnRef,
      number: Int,
      task: TurnSeq,
      label: Label,
      integrity: Integrity,
      again: Boolean
  )

  /** The number `first` gives its turn: the continuation's, or 1 for a turn begun otherwise. */
  private def numberOf(first: Option[Entry]): Int = first.map(_.payload) match {
    case Some(Payload.Continuation(_, turn, _, _, _)) => turn
    case _ => 1
  }

  /** Whether `first` is a continuation for `findings`' reason: a rerun of the same review. */
  private def again(first: Option[Entry], findings: WentOn.Findings): Boolean =
    first.exists(_.payload match {
      case Payload.Continuation(_, _, reason, _, _) => reason == findings
      case _ => false
    })

  /** Records that the inbound entry `id` was written through `by`, with `link`, kept as a new
    * person's one account when not seen before.
    */
  private[dbos] def authored(id: EntryId, by: Account, link: Option[Href])(using
      Tx^
  ): Either[StoreError, Unit] =
    SqlIdentities.enroll(Set(by)).flatMap { _ =>
      SqlStatements
        .update("INSERT INTO grit.inbound (entry_id, account, link) VALUES (?, ?, ?)") { ps =>
          ps.setString(1, EntryId.value(id))
          ps.setString(2, SqlIdentities.written(by))
          // One over Href.Chars is not kept (Inbox.ingest), so the column's CHECK never refuses.
          ps.setString(3, link.map(Href.value).filter(_.length <= Href.Chars).orNull)
        }
        .map(_ => ())
    }
}
