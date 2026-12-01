package grit.dbos.engine

import javax.sql.DataSource

import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

import grit.core.clock.Clock
import grit.core.durable.StepRecord
import grit.core.edge.{Console, Desk, DeskError, Desks, Holder, RecordedStep, TurnStatus}
import grit.core.host.{Machines, ProcessIdentity}
import grit.core.id.{ConversationId, PrincipalId, TurnRef, WorkflowId}
import grit.core.identity.Account
import grit.core.inbox.Inbox
import grit.core.place.Place
import grit.core.spend.Budget
import grit.core.store.{Db, Jot, Origin, StoreError, Tx}
import grit.core.visibility.Visibility
import grit.dbos.sql.{DbConfig, Opener, Pool, SqlDb, SqlEntryStore, SqlJot}

import dev.dbos.transact.DBOSClient
import dev.dbos.transact.exceptions.DBOSNonExistentWorkflowException
import dev.dbos.transact.workflow.{StepInfo, WorkflowState}
import com.zaxxer.hikari.HikariDataSource

/** An edge's view of a database's engine (ADR 0015): its inbox, reads, streams and turn
  * status, and the edge it registers, whether this process runs the engine ([[Engine]]) or
  * attached to one another process runs ([[Link.attach]]). Everything crosses Postgres
  * (ADR 0002), so it works while no engine runs; turns then wait.
  */
trait Link extends Console, Desks { self: Stores^ =>

  /** The pool its transactions run on. */
  private[engine] def dataSource: DataSource

  /** DBOS's client, through which it reads and waits on workflows. */
  private[engine] def client: DBOSClient

  /** The replies an edge has yet to post outside grit, and the parts it has. */
  val deliveries: grit.core.edge.Deliveries

  /** The messages an edge marks as being answered while their turns run. */
  val acknowledgements: grit.core.edge.Acknowledgements

  /** The review prompts an edge posts, and the labels their rater gives. */
  val reviews: grit.core.review.Reviews[grit.core.review.Prompt, grit.core.review.Verdict]

  /** Where each conversation happens, as an edge links back to one. */
  val origins: grit.core.edge.Origins

  /** Each plugin's documents put up for review, as an edge posts them. */
  val documentReviewsOf: grit.core.id.PluginName -> grit.core.review.Reviews[
    grit.core.review.DocumentReview,
    grit.core.review.ReviewWord
  ]

  /** The changes to who may see what that people make by command, and what they read of them. */
  val administration: grit.core.admin.Administration

  /** The voucher for `realms` ([[grit.core.store.Voucher]]), keeping an attested email only in
    * one of `domains`: what a deployment records its trusted attesters' answers with, for the
    * realms it trusts each for and the domains it claims.
    */
  final def voucher(
      realms: Set[grit.core.identity.Realm],
      domains: Set[grit.core.identity.Domain]
  ): grit.core.store.Voucher =
    new grit.dbos.sql.SqlVoucher(realms, domains)

  /** `plugins`' commands, as an edge runs them for the people it serves (ADR 0053). */
  final def commands(plugins: Vector[grit.core.plugin.Plugin]): grit.core.edge.PluginCommands^ =
    new grit.dbos.sql.SqlPluginCommands(dataSource, opener, plugins, reads, keeper, claims)

  /** The rooms an edge's bot is a member of, as the edge reports its joins and leaves. */
  val joins: grit.core.edge.Joins

  /** The working sessions an edge records for the people it serves. */
  val sessions: grit.core.edge.EdgeSessions

  /** What an edge waits on in the store for the people it serves; closed with the link. */
  val watch: grit.core.edge.EdgeWatch

  /** The coding runs an edge starts for the people it serves (ADR 0068): of the types
    * `subagents` declares, in the repositories among `hosted`, a run's status waiting among
    * [[watch]]'s watches; what an ended run comes to is `delegated`'s.
    */
  def spawns(
      subagents: grit.core.agent.Subagents,
      hosted: Set[grit.core.place.Repository],
      delegated: (
          TurnRef,
          grit.core.message.SpendCap,
          grit.core.inbox.TurnEnding,
          grit.core.inbox.SpawnReply,
          grit.core.message.Cost,
          Option[grit.core.agent.BranchState]
      ) -> grit.core.act.Delegated
  ): grit.core.edge.EdgeSpawns^

  /** Waits for `turn` to finish and returns its workflow's output. A turn that threw
    * rethrows here.
    */
  final def awaitTurn(turn: TurnRef): String =
    client.retrieveWorkflow[String, Exception](WorkflowId.value(turn.workflowId)).getResult()

  final def conversation(origin: Origin, by: Account): Either[StoreError, ConversationId] =
    Link.transaction(dataSource, opener)(
      grit.dbos.sql.SqlRooms
        .label(origin)
        .flatMap(conversations.findOrCreate(origin, by, _))
        .map(_.id)
    )

  final def find(origin: Origin): Either[StoreError, Option[ConversationId]] =
    Link.transaction(dataSource, opener)(conversations.find(origin).map(_.map(_.id)))

  final def status(turn: TurnRef): TurnStatus =
    try {
      val id = WorkflowId.value(turn.workflowId)
      val handle = client.retrieveWorkflow[String, Exception](id)
      Option(handle.getStatus()).map(_.status()) match {
        case None => TurnStatus.Unknown
        case Some(state) if state.isActive() => TurnStatus.Running(steps(turn))
        case Some(WorkflowState.SUCCESS) => TurnStatus.Finished(handle.getResult())
        case Some(state) => TurnStatus.Finished(s"workflow ${state.name.toLowerCase}")
      }
    } catch { case NonFatal(e) => TurnStatus.Finished(s"unreadable: ${e.getMessage}") }

  final def steps(turn: TurnRef): Vector[RecordedStep] =
    try Link.recorded(client, turn.workflowId)
    catch { case NonFatal(_) => Vector.empty }

  final def stream(turn: TurnRef, key: String): Iterator[String] = {
    val pieces = client.readStream(WorkflowId.value(turn.workflowId), key).asScala
    // DBOS 1.1 throws here for a workflow it does not have, where 1.0 ended the stream.
    def more: Boolean =
      try pieces.hasNext
      catch { case _: DBOSNonExistentWorkflowException => false }
    Iterator
      .unfold(())(_ => Option.when(more)((pieces.next(), ())))
      .collect { case piece: String => piece }
  }
}

object Link {

  /** A link to the engine another process runs on the database `config` names, as grit of
    * application version `version` (as [[Engine.start]] takes it) in the process `identity`
    * names: no DBOS executor here,
    * only its client, the stores and the inbox, which takes new messages as `budget` allows,
    * dating each, and reading the day its cap counts, by `clock`, and labels the conversations
    * it creates as `visibility` labels their rooms, its turns enqueued on the queue
    * [[grit.dbos.workflow.Turns.queueOf]] gives under `machines`, which must be the engine's.
    * Throws when the database cannot be reached, or when no engine has migrated DBOS's
    * schema there yet (none, or DBOS 1.0's): the next engine to start migrates it.
    */
  private[grit] def attach(
      config: DbConfig,
      version: String,
      identity: ProcessIdentity,
      budget: Budget,
      visibility: Visibility,
      machines: Machines,
      clock: Clock^
  ): Link^ = {
    val pool = Pool.open(config, readOnly = false)
    try
      new Attached(
        config,
        pool,
        version,
        identity,
        budget,
        visibility,
        machines,
        clock
      )
    catch {
      case e: Throwable =>
        pool.close()
        throw e
    }
  }

  /** The steps the workflow `id` recorded, in order, through `client`, as a reader of its
    * history sees them ([[RecordedStep]]); a step DBOS keeps no name for is left out. Throws
    * what `client` throws.
    */
  private[dbos] def recorded(client: DBOSClient, id: WorkflowId): Vector[RecordedStep] =
    recorded(client.listWorkflowSteps(WorkflowId.value(id)))

  /** `steps`, as DBOS lists a workflow's, in order, as a reader of its history sees them
    * ([[RecordedStep]]); a step DBOS keeps no name for is left out.
    */
  private[dbos] def recorded(steps: java.util.List[StepInfo]): Vector[RecordedStep] =
    steps.asScala.toVector
      .sortBy(_.functionId())
      .flatMap { step =>
        Option(step.functionName()).map { name =>
          val output = Option(step.output()).collect { case s: String => s }
          RecordedStep(
            StepRecord(name, output, Option(step.startedAt())),
            Option(step.completedAt())
          )
        }
      }

  /** Runs `body` in a transaction of its own on `dataSource`, at `opener`'s maintenance:
    * committed on `Right`, rolled back otherwise; the opener's error, and no body run, when the
    * transaction cannot open.
    */
  private[engine] def transaction[A](dataSource: DataSource, opener: Opener)(
      body: (Tx^) ?=> Either[StoreError, A]
  ): Either[StoreError, A] =
    try {
      Using.resource(dataSource.getConnection()) { conn =>
        conn.setAutoCommit(false)
        val result =
          try opener.maintained(conn).flatMap(tx => body(using tx))
          catch { case NonFatal(e) => conn.rollback(); throw e }
        if (result.isRight) conn.commit() else conn.rollback()
        result
      }
    } catch { case NonFatal(e) => Left(SqlEntryStore.databaseError(e)) }
}

/** What every [[Link]] holds over its own pool, `dataSource`: its short transactions, its
  * edges' stores, an inbox enqueueing each turn on the queue
  * [[grit.dbos.workflow.Turns.queueOf]] gives under `machines`, dating by `clock`, and the
  * desks it opens; whatever runs the workflows, this process or another.
  */
private[engine] abstract class Linked(
    config: DbConfig,
    private[engine] val dataSource: HikariDataSource,
    identity: ProcessIdentity,
    val budget: Budget,
    visibility: Visibility,
    machines: Machines,
    /** What it was opened with to tell the time by: the clock its inbox and desks date by. */
    val clock: Clock^
) extends Stores(visibility),
      Link {

  /** Short read transactions, for code outside a step. */
  val db: Db = new SqlDb(dataSource, opener)

  /** Short write transactions, for a step that records what it did as it goes. */
  val jot: Jot = new SqlJot(dataSource, opener)

  val administration: grit.core.admin.Administration =
    new grit.dbos.sql.SqlAdministration(jot, opener)

  val joins: grit.core.edge.Joins = new grit.dbos.sql.SqlJoins(jot)

  val sessions: grit.core.edge.EdgeSessions =
    new grit.dbos.sql.SqlEdgeSessions(jot, dataSource, opener)

  private[dbos] val watching: SqlWatch = new SqlWatch(config, dataSource, opener)

  val watch: grit.core.edge.EdgeWatch = watching

  // An edge's side: it reaches the engine only through Postgres (ADR 0002). Built with no
  // application name, so what it enqueues is unclaimed (application_name NULL), which DBOS
  // dequeues for an executor's application by `application_name = 'grit' OR IS NULL`.
  private[engine] val client = new DBOSClient(dataSource)

  private[engine] val sqlInbox: SqlInbox^ =
    new SqlInbox(
      dataSource,
      client,
      conversations,
      entries,
      periods,
      speech,
      spending,
      budget,
      sqlSchedules,
      visibility,
      machines,
      clock,
      requests
    )

  val inbox: Inbox = sqlInbox

  def spawns(
      subagents: grit.core.agent.Subagents,
      hosted: Set[grit.core.place.Repository],
      delegated: (
          TurnRef,
          grit.core.message.SpendCap,
          grit.core.inbox.TurnEnding,
          grit.core.inbox.SpawnReply,
          grit.core.message.Cost,
          Option[grit.core.agent.BranchState]
      ) -> grit.core.act.Delegated
  ): grit.core.edge.EdgeSpawns^ =
    new SqlSpawns(
      sqlInbox,
      watching,
      dataSource,
      opener,
      clock,
      subagents,
      hosted,
      conversations,
      requests,
      delegated
    )

  /** The desks opened through this link: [[closeLinked]] closes them. */
  private val desks = new java.util.concurrent.ConcurrentLinkedQueue[AutoCloseable]()

  /** The engine holding the database's lock. */
  def holder(): Option[Holder] = EngineLock.holder(dataSource)

  /** `principal`'s desk, hosting `places` (ADR 0017), kept until [[closeLinked]]; `Left` when
    * the database cannot be reached.
    */
  protected final def opened(principal: PrincipalId, places: Set[Place]): Either[DeskError, Desk^] =
    SqlDesk.open(
      config,
      dataSource,
      client,
      principal,
      places,
      identity,
      opener
    ) match {
      case Left(e) => Left(e)
      case Right(desk) =>
        // The desk's only capability is its own connection, which close() closes: nothing it
        // holds outlives the link that keeps it here.
        val _ = desks.add(caps.unsafe.unsafeAssumePure(desk))
        Right(desk)
    }

  /** Lapses every watch and closes every desk; the pool and the client stay open. */
  protected final def closeLinked(): Unit = {
    watching.close()
    desks.forEach(_.close())
  }
}

/** A [[Link]] to an engine another process runs. */
private[engine] final class Attached(
    config: DbConfig,
    pool: HikariDataSource,
    epoch: String,
    identity: ProcessIdentity,
    metering: Budget,
    visibility: Visibility,
    machines: Machines,
    dating: Clock^
) extends Linked(config, pool, identity, metering, visibility, machines, dating) {

  def register(principal: PrincipalId, places: Set[Place]): Either[DeskError, Desk^] =
    holder() match {
      case Some(h) if h.epoch != epoch =>
        Left(
          DeskError(
            s"the engine (pid ${h.pid} on ${h.machine}) runs epoch ${h.epoch}, and this grit $epoch: " +
              "it cannot serve that engine's turns"
          )
        )
      case _ => opened(principal, places)
    }

  def close(): Unit =
    try closeLinked()
    finally
      try client.close()
      finally dataSource.close()
}
