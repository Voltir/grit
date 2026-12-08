package grit.app.main

import java.time.Instant
import java.util.UUID

import scala.util.Using

import grit.core.admin.{Answer, Command}
import grit.core.agent.BranchState
import grit.core.approval.Approval
import grit.core.durable.Durable
import grit.core.edge.{BranchRequest, OutcomeJson, Permit, ToolRequest}
import grit.core.id.{
  CallSlot,
  CloseRef,
  ConversationId,
  EntryId,
  Href,
  PrincipalId,
  ToolCallId,
  TurnRef,
  TurnSeq,
  WorkflowId
}
import grit.core.identity.{Account, Standing, TestAccounts, Vouched}
import grit.core.inbox.{Inbox, InboxContract, SpawnInbox, TurnEnding}
import grit.core.message.{Tokens, Usage}
import grit.core.period.{CloseReason, Period, TestClosings}
import grit.core.place.{Place, WorkName}
import grit.core.speech.Reach
import grit.core.spend.Budget
import grit.core.store.{CheckoutState, Entry, Origin, Payload, StoreError, Tx}
import grit.core.tool.Retry
import grit.core.visibility.{Integrity, Subject, Visibility}
import grit.dbos.engine.{Engine, LiveEngine}
import grit.dbos.sql.{DbConfig, LiveDb, SqlToolRequests, TestPostgres, TestTx}
import grit.turn.Turn

/** The inbox contract, kept by SqlInbox against a real Postgres, under a launched engine (a
  * turn's progress is read from DBOS's tables, which launching creates) whose every workflow
  * body is [[Parked]].
  */
object SqlInboxContractTests extends InboxContract, caps.SharedCapability {

  /** A workflow body that returns at once, writing nothing. The contract reads only what the
    * inbox itself records, so no workflow it starts may write beside a test while it runs: a
    * turn the queue took up under load, its own or one an earlier test's engine left
    * enqueued, wrote its model calls to the day's spend a capped test counts.
    */
  private val Parked: WorkflowId -> Durable^ ?-> String =
    id => (_: Durable^) ?=> s"parked: ${WorkflowId.value(id)}"

  private lazy val config = TestPostgres.freshDatabase("sql_inbox_contract")

  /** `origin`'s conversation, in the database `config` names, made to name as its creator an
    * account no account could be, which the store reads as `Invalid`.
    */
  private def unreadable(engine: Engine^, config: DbConfig, origin: Origin): Unit = {
    val id = engine.db
      .read(Subject.Public)(engine.conversations.find(origin))
      .fold(e => sys.error(e.toString), _.map(_.id))
      .getOrElse(sys.error(s"no conversation of $origin"))
    LiveDb.transaction(config) { (tx: Tx^) ?=>
      val conn: java.sql.Connection^{tx} = Tx.connection(tx)
      Vector(
        "INSERT INTO grit.principals (id, kind) VALUES ('unreadable', 'person') ON CONFLICT DO NOTHING",
        "INSERT INTO grit.identities (account, home) VALUES ('no one', 'unreadable') ON CONFLICT DO NOTHING",
        s"UPDATE grit.conversations SET created_by = 'no one' WHERE id = '${ConversationId.value(id)}'::uuid"
      ).foreach(sql => Using.resource(conn.prepareStatement(sql))(ps => ps.executeUpdate()))
    }
  }

  /** A full member of [[InboxContract.T1]], who makes a room quiet in [[quieted]]. */
  private val Quieter: Account = TestAccounts.account("slack:T1/U-quieter")

  /** `room` made quiet through `engine`'s administration by [[Quieter]], attested a full member
    * first, as a person's command is.
    */
  private def quieted(engine: Engine^, room: Place): Unit = {
    engine.jot
      .write(Subject.Public)(
        engine
          .voucher(Set(InboxContract.T1, InboxContract.T2), InboxContract.Claimed)
          .vouch(Vouched(Quieter, Standing.Full(None)))
      )
      .fold(e => sys.error(e.toString), _ => ())
    engine.administration.run(Quieter, room, Command.Quiet(true), Instant.EPOCH) match {
      case Right(Answer.Refused(why)) => sys.error(s"quieting refused: $why")
      case Right(_) => ()
      case Left(e) => sys.error(e.toString)
    }
  }

  /* The suite's one engine, launched on its shared database under the shipped visibility and
   * no cap, which most tests ask for: an engine's stop takes about a second, so one per test
   * was most of the suite's time. Holding it makes the suite a capability. */
  private lazy val shared: Engine^ = {
    val engine = LiveEngine.open(config, Turn.Epoch)
    engine.launch(Parked, Parked, Parked, Parked, Parked, Parked, Vector.empty)
    engine
  }

  override def utestAfterAll(): Unit = shared.close()

  /** Over the suite's shared engine under the shipped visibility and no cap, and over an engine
    * and a database of its own under any other: an engine refuses to start under compartments
    * that drop one its database ran under, and a capped test counts the day's spend.
    */
  protected def withInbox[A](budget: Budget, visibility: Visibility)(
      body: (Inbox, InboxContract.Store^) => A
  ): A =
    if (visibility == Visibility.Shipped && budget == LiveEngine.Uncapped)
      under(shared, config)(body)
    else
      over(TestPostgres.freshDatabase("sql_inbox_contract_own"), budget, visibility)(body)

  /** Over a database of its own, its engine closed after `before` and launched again under
    * `now`.
    */
  protected def reopening[A, B](budget: Budget, was: Visibility, now: Visibility)(
      before: (Inbox, InboxContract.Store^) => A
  )(after: (A, Inbox, InboxContract.Store^) => B): B = {
    val db = TestPostgres.freshDatabase("sql_inbox_contract_reopened")
    val a = over(db, budget, was)(before)
    over(db, budget, now)((inbox, store) => after(a, inbox, store))
  }

  /** Runs `body` with the inbox of an engine launched on `db` under `visibility`, taking new
    * messages as `budget` allows, and the store under it; the engine closed after.
    */
  private def over[A](db: DbConfig, budget: Budget, visibility: Visibility)(
      body: (Inbox, InboxContract.Store^) => A
  ): A = {
    val engine = LiveEngine.open(
      db,
      Turn.Epoch,
      budget,
      visibility
    )
    try {
      engine.launch(Parked, Parked, Parked, Parked, Parked, Parked, Vector.empty)
      under(engine, db)(body)
    } finally engine.close()
  }

  /** Runs `body` with `engine`'s inbox, launched on `db`, and the store under it. */
  private def under[A](engine: Engine^, db: DbConfig)(
      body: (Inbox, InboxContract.Store^) => A
  ): A = {
    def spend(usd: BigDecimal): Unit =
      spendIn(TurnRef(ConversationId(UUID.randomUUID().toString), TurnSeq.First), usd)
    def spendIn(turn: TurnRef, usd: BigDecimal): Unit = {
      val usage = Usage(Tokens(1), Tokens(1), Tokens.Zero, Some(usd))
      engine.jot
        .write(Subject.Public)(
          engine.ledger
            .record(
              EntryId(s"spent:${UUID.randomUUID()}"),
              turn,
              turn.workflowId,
              "m",
              None,
              None,
              usage,
              Tokens(1)
            )
        )
        .fold(e => sys.error(e.toString), identity)
    }
    def exists(origin: Origin): Boolean =
      engine.db
        .read(Subject.Public)(engine.conversations.find(origin))
        .fold(e => sys.error(e.toString), _.nonEmpty)
    // A spawned child's entries are read as its room may read them, as the fake reads them
    // above Public; anything else, as a public reader.
    def written(origin: Origin): Vector[(Payload, Option[String])] =
      engine.db
        .read(origin match {
          case Origin.Spawned(_, _, room) => Subject.Room(room)
          case _ => Subject.Public
        })(for {
          found <- engine.conversations.find(origin)
          all <- found.fold(Right(Vector.empty): Either[StoreError, Vector[Entry]])(c =>
            engine.entries.list(c.id)
          )
          names <- engine.principals.speakers(all.map(_.id))
        } yield all.map(e => (e.payload, names.of(e.id))))
        .fold(e => sys.error(e.toString), identity)
    def linked(origin: Origin): Vector[Option[Href]] =
      engine.db
        .read(Subject.Public)(for {
          found <- engine.conversations.find(origin)
          all <- found.fold(Right(Vector.empty): Either[StoreError, Vector[Entry]])(c =>
            engine.entries.list(c.id)
          )
          read <- engine.principals.speakers(all.map(_.id))
        } yield all.map(e => read.link(e.id)))
        .fold(e => sys.error(e.toString), identity)
    def dated(origin: Origin): Vector[java.time.Instant] =
      engine.db
        .read(Subject.Public)(
          engine.conversations
            .find(origin)
            .flatMap(
              _.fold(Right(Vector.empty): Either[StoreError, Vector[Entry]])(c =>
                engine.entries.list(c.id)
              )
            )
        )
        .fold(e => sys.error(e.toString), _.map(_.createdAt))
    def believed(origin: Origin): Vector[Integrity] =
      engine.db
        .read(Subject.Public)(
          engine.conversations
            .find(origin)
            .flatMap(
              _.fold(Right(Vector.empty): Either[StoreError, Vector[Entry]])(c =>
                engine.entries.list(c.id)
              )
            )
        )
        .fold(e => sys.error(e.toString), _.map(_.integrity))
    def periods(origin: Origin): Vector[Period] =
      engine.db
        .read(Subject.Public)(
          engine.conversations
            .find(origin)
            .flatMap(
              _.fold(Right(Vector.empty): Either[StoreError, Vector[Period]])(c =>
                engine.periods.all(c.id)
              )
            )
        )
        .fold(e => sys.error(e.toString), identity)
    def close(turn: TurnRef): Unit =
      engine.jot
        .write(Subject.Public)(
          engine.periods
            .of(turn)
            .flatMap(
              _.toRight(StoreError.Invalid(s"no period holds $turn")).flatMap(p =>
                engine.periods.seal(
                  CloseRef(p.ref, turn.turnSeq, Instant.EPOCH),
                  CloseReason.Lapsed,
                  TestClosings.prose("closed"),
                  Instant.EPOCH
                )
              )
            )
        )
        .fold(e => sys.error(e.toString), _ => ())
    def name(account: Account, name: String): Unit =
      engine.jot
        .write(Subject.Public)(engine.principals.name(account, name))
        .fold(e => sys.error(e.toString), identity)
    def reached(origin: Origin): Vector[Option[Reach]] =
      engine.db
        .read(Subject.Public)(for {
          found <- engine.conversations.find(origin)
          all <- found.fold(Right(Vector.empty): Either[StoreError, Vector[Entry]])(c =>
            engine.entries.list(c.id)
          )
          reaches <- all.foldLeft[Either[StoreError, Vector[Option[Reach]]]](
            Right(Vector.empty)
          ) { (acc, e) =>
            acc.flatMap(done =>
              engine.speech.reach(TurnRef(e.conversationId, e.turnSeq)).map(done :+ _)
            )
          }
        } yield reaches)
        .fold(e => sys.error(e.toString), identity)
    def postedBy(origin: Origin): Option[CallSlot] =
      engine.db
        .read(Subject.Public)(
          engine.conversations
            .find(origin)
            .flatMap(
              _.fold(Right(None): Either[StoreError, Option[CallSlot]])(c =>
                engine.conversations.postedBy(c.id)
              )
            )
        )
        .fold(e => sys.error(e.toString), identity)
    def append(turn: TurnRef, id: EntryId, payload: Payload): Unit =
      engine.jot
        .write(Subject.Turn(turn))(for {
          next <- engine.entries.lockNext(turn.conversationId)
          _ <- engine.entries.insert(
            Entry(
              id,
              turn.conversationId,
              turn.turnSeq,
              None,
              next.seq,
              payload,
              Instant.now(),
              Integrity.Member
            )
          )
        } yield ())
        .fold(e => sys.error(e.toString), identity)
    def answers(turn: TurnRef, call: ToolCallId): Int =
      LiveDb.transaction(db) { (tx: Tx^) ?=>
        val conn: java.sql.Connection^{tx} = Tx.connection(tx)
        Using.resource(
          conn.prepareStatement(
            "SELECT count(*) FROM dbos.notifications WHERE destination_uuid = ? AND topic = ?"
          )
        ) { ps =>
          ps.setString(1, WorkflowId.value(turn.workflowId))
          ps.setString(2, Approval.topic(call))
          Using.resource(ps.executeQuery())(rs => if (rs.next()) rs.getInt(1) else 0)
        }
      }
    // Each ring's message as DBOS stored it, read as an ending; one that is none fails the read.
    def rung(parent: TurnRef, child: TurnRef): Vector[TurnEnding] =
      LiveDb.transaction(db) { (tx: Tx^) ?=>
        val conn: java.sql.Connection^{tx} = Tx.connection(tx)
        Using.resource(
          conn.prepareStatement(
            "SELECT message FROM dbos.notifications WHERE destination_uuid = ? AND topic = ? " +
              "ORDER BY created_at_epoch_ms"
          )
        ) { ps =>
          ps.setString(1, WorkflowId.value(parent.workflowId))
          ps.setString(2, SpawnInbox.topic(child))
          Using.resource(ps.executeQuery()) { rs =>
            Iterator
              .continually(rs.next())
              .takeWhile(identity)
              .map { _ =>
                val stored = rs.getString(1)
                val text = scala.util.Try(ujson.read(stored).str).getOrElse(stored)
                TurnEnding
                  .read(text)
                  .getOrElse(throw new java.lang.AssertionError(s"a ring of no ending: $stored"))
              }
              .toVector
          }
        }
      }
    // Each turn's ending branch call answered as its edge would have (SqlSpawnsTests's
    // dispatch), with the diff its branch holds.
    def branch(turn: TurnRef, diff: Option[CheckoutState.Diff]): Unit = {
      val at = engine.db
        .read(Subject.Public)(engine.conversations.get(turn.conversationId))
        .fold(e => sys.error(e.toString), identity)
        .fold(sys.error(s"no conversation of $turn"))(_.origin.place)
      val slot = BranchRequest.slot(turn)
      val request = ToolRequest(
        slot,
        ToolRequest.Protocol,
        turn.conversationId,
        at,
        PrincipalId.Local,
        BranchRequest.Tool,
        Permit.Free,
        Retry.Rerun,
        BranchRequest.arguments(None),
        Set.empty,
        None,
        TestTx.atPublic
      )
      val state = BranchState(
        WorkName.of("w-branch").fold(e => sys.error(e.toString), identity),
        grit.core.place.BranchPrefix.Grit,
        diff,
        None
      )
      val answer = ujson.write(OutcomeJson.answer(BranchRequest.answer(state)))
      LiveDb
        .transaction(db) { (tx: Tx^) ?=>
          new SqlToolRequests().dispatch(Vector(request)).map { _ =>
            Using.resource(
              Tx.connection(tx)
                .prepareStatement(
                  "UPDATE grit.tool_requests SET state = 'answered', outcome = ?::jsonb, " +
                    "answered_at = clock_timestamp() WHERE key = ?"
                )
            ) { ps =>
              ps.setString(1, answer)
              ps.setString(2, slot.key)
              ps.executeUpdate()
              ()
            }
          }
        }
        .fold(e => sys.error(e.toString), identity)
    }
    def started(turn: TurnRef): Boolean =
      LiveDb.transaction(db) { (tx: Tx^) ?=>
        val conn: java.sql.Connection^{tx} = Tx.connection(tx)
        Using.resource(
          conn.prepareStatement("SELECT count(*) FROM dbos.workflow_status WHERE workflow_uuid = ?")
        ) { ps =>
          ps.setString(1, WorkflowId.value(turn.workflowId))
          Using.resource(ps.executeQuery())(rs => rs.next() && rs.getInt(1) > 0)
        }
      }
    body(
      engine.inbox,
      InboxContract.Store(
        spend,
        exists,
        written,
        dated,
        believed,
        periods,
        close,
        name,
        reached,
        postedBy,
        (declared, now) =>
          engine.jot
            .write(Subject.Public)(engine.schedules.declare(declared, now))
            .fold(e => sys.error(e.toString), identity),
        id =>
          engine.db
            .read(Subject.Public)(engine.schedules.read(id))
            .fold(e => sys.error(e.toString), identity),
        now =>
          engine.db
            .read(Subject.Public) {
              for {
                flying <- engine.schedules.inFlight(1000)
                due <- engine.schedules.due(now, 1000)
              } yield flying ++ due
            }
            .fold(e => sys.error(e.toString), _.map(_._1)),
        turn => {
          val _ = engine.awaitTurn(turn)
        },
        (slot, version, at) =>
          engine.jot
            .write(Subject.Public)(engine.schedules.replied(slot, version, at))
            .fold(e => sys.error(e.toString), identity),
        origin =>
          engine.db
            .read(Subject.Public)(engine.conversations.find(origin))
            .fold(e => sys.error(e.toString), _.map(_.label)),
        origin => unreadable(engine, db, origin),
        vouched =>
          engine.jot
            .write(Subject.Public)(
              engine
                .voucher(Set(InboxContract.T1, InboxContract.T2), InboxContract.Claimed)
                .vouch(vouched)
            )
            .fold(e => sys.error(e.toString), _ => ()),
        room => quieted(engine, room),
        linked,
        append,
        answers,
        engine,
        (child, clearance) => LiveDb.transaction(db, clearance)(engine.reply(child)),
        child => LiveDb.transaction(db)(engine.spent(child)),
        spendIn,
        rung,
        branch,
        started,
        (parent, clearance) => LiveDb.transaction(db, clearance)(engine.granted(parent))
      )
    )
  }
}
