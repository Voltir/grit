package grit.dbos.engine

import java.time.Instant
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.FiniteDuration

import grit.core.clock.Clock
import grit.core.durable.Durable
import grit.core.host.{Machines, ProcessIdentity}
import grit.core.id.{AgentType, ConversationId, PluginName, TurnRef, WorkflowId}
import grit.core.identity.Account
import grit.core.inbox.{InboxError, NextTurn, SpawnInbox, SpawnReply, TurnEnding}
import grit.core.message.{Cost, SpendCap}
import grit.core.occasion.Occasion
import grit.core.place.WorkName
import grit.core.spend.Budget
import grit.core.store.{Origin, StoreError, Tx, WentOn}
import grit.core.visibility.{Classification, Integrity, Label, Visibility}
import grit.dbos.sql.DbConfig
import grit.dbos.workflow.{
  Closes,
  DurableWorkflow,
  Posts,
  Running,
  Runs,
  Settles,
  Shadows,
  Stitches,
  Triages,
  Turns
}

import dev.dbos.transact.DBOS
import dev.dbos.transact.txstep.JdbcStepFactory
import com.zaxxer.hikari.HikariDataSource
import org.slf4j.LoggerFactory

/** What a launch runs on and an edge reaches: the stores, the link and the runtime of a
  * database's [[Engine]] or of one machine's [[Executor]].
  */
trait Executes extends Stores, Link, Runtime

/** A DBOS executor in this process, `dbos`, over a [[Linked]] pool: the bodies it registers,
  * and its stopping, which ends with its lock released.
  */
private[engine] abstract class Executing(
    dbos: DBOS,
    config: DbConfig,
    pool: HikariDataSource,
    identity: ProcessIdentity,
    metering: Budget,
    visibility: Visibility,
    machines: Machines,
    dating: Clock^
) extends Linked(config, pool, identity, metering, visibility, machines, dating),
      Executes {

  /** [[grit.core.inbox.SpawnInbox.spawned]], through this executor's inbox. */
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
    sqlInbox.spawned(origin, by, agent, brief, check, spendCap, believed, classification)

  /** [[grit.core.inbox.SpawnInbox.spawned]], through this executor's inbox. */
  def spawned(
      origin: Origin.Spawned,
      agent: AgentType,
      brief: String,
      spendCap: SpendCap,
      believed: Integrity,
      classification: Label
  ): Either[InboxError, TurnRef] =
    sqlInbox.spawned(origin, agent, brief, spendCap, believed, classification)

  /** [[grit.core.inbox.SpawnInbox.sentBack]], through this executor's inbox. */
  def sentBack(
      run: TurnRef,
      findings: WentOn.Findings,
      by: Account,
      believed: Integrity,
      classification: Label,
      waiter: Option[TurnRef]
  ): Either[InboxError, NextTurn] =
    sqlInbox.sentBack(run, findings, by, believed, classification, waiter)

  /** [[grit.core.inbox.SpawnInbox.child]], through this executor's inbox. */
  def child(
      conversation: ConversationId,
      name: WorkName
  ): Either[InboxError, Option[SpawnInbox.Child]] =
    sqlInbox.child(conversation, name)

  /** [[grit.core.inbox.SpawnInbox.ended]], through this executor's inbox. */
  def ended(child: TurnRef): Either[InboxError, Option[TurnEnding]] = sqlInbox.ended(child)

  /** [[grit.core.inbox.SpawnInbox.reply]], through this executor's inbox. */
  def reply(child: TurnRef)(using Tx^): Either[StoreError, SpawnReply] = sqlInbox.reply(child)

  /** [[grit.core.inbox.SpawnInbox.spent]], through this executor's inbox. */
  def spent(turn: TurnRef)(using Tx^): Either[StoreError, Cost] = sqlInbox.spent(turn)

  /** [[grit.core.inbox.SpawnInbox.granted]], through this executor's inbox. */
  def granted(parent: TurnRef)(using Tx^): Either[StoreError, Vector[SpendCap]] =
    sqlInbox.granted(parent)

  /** [[grit.core.inbox.SpawnInbox.returned]], through this executor's inbox. */
  def returned(child: TurnRef, ending: TurnEnding): Either[InboxError, Unit] =
    sqlInbox.returned(child, ending)

  /** Where each opening is placed, by the `stitch` workflow [[launch]] registers. */
  val placements: grit.core.stitch.Placements = new DbosPlacements(client)

  /** [[grit.core.inbox.Inbox.startTurn]], through this executor's [[inbox]]. */
  def startTurn(turn: TurnRef): Either[InboxError, Unit] = inbox.startTurn(turn)

  /** [[grit.core.inbox.Inbox.occasion]], through this executor's [[inbox]]. */
  def occasion(
      origin: Origin,
      plugin: PluginName,
      occasion: Occasion,
      at: Instant,
      believed: Integrity
  ): Either[InboxError, TurnRef] = inbox.occasion(origin, plugin, occasion, at, believed)

  /** The workflow bodies running in this process: stopping waits for them. */
  private val running = new Running

  /** Registers each body as its workflow's. Before `dbos.launch()`. */
  protected final def registered(
      turn: WorkflowId => Durable^ ?=> String,
      close: WorkflowId => Durable^ ?=> String,
      settle: WorkflowId => Durable^ ?=> String,
      post: WorkflowId => Durable^ ?=> String,
      triage: WorkflowId => Durable^ ?=> String,
      stitch: WorkflowId => Durable^ ?=> String,
      shadow: WorkflowId => Durable^ ?=> String,
      run: WorkflowId => Durable^ ?=> String
  ): Unit = {
    val steps = new JdbcStepFactory(dbos, dataSource)
    DurableWorkflow.register(dbos, steps, opener, Turns.WorkflowName, turn, running)
    DurableWorkflow.register(dbos, steps, opener, Closes.WorkflowName, close, running)
    DurableWorkflow.register(dbos, steps, opener, Settles.WorkflowName, settle, running)
    DurableWorkflow.register(dbos, steps, opener, Posts.WorkflowName, post, running)
    DurableWorkflow.register(dbos, steps, opener, Triages.WorkflowName, triage, running)
    DurableWorkflow.register(dbos, steps, opener, Stitches.WorkflowName, stitch, running)
    DurableWorkflow.register(dbos, steps, opener, Shadows.WorkflowName, shadow, running)
    DurableWorkflow.register(dbos, steps, opener, Runs.WorkflowName, run, running)
  }

  /** Set once, by the first [[stop]]. */
  private val stopping = new AtomicReference[Option[StoppedBy]](None)

  /** Counted down when the first [[stop]] has released the lock. */
  private val stopped = new CountDownLatch(1)

  /** Why it stopped, from the moment it begins to stop; `None` while it runs. */
  def stoppedBy: Option[StoppedBy] = stopping.get()

  /** What stopping does before anything else; nothing here. */
  protected def quiesce(): Unit = ()

  /** Releases the lock it runs under: the last thing stopping does. */
  protected def release(): Unit

  /** Checks `check` every `beat`, on a daemon thread, until it stops; a check naming a reason
    * stops it for that reason, logged as `holding` (the lock it holds, in a person's words)
    * says. Once, as it opens.
    */
  protected final def beating(beat: FiniteDuration, holding: String)(
      check: () => Option[StoppedBy]
  ): Unit = {
    val log = LoggerFactory.getLogger("grit.engine")
    val thread = new Thread(() => {
      var alive = true
      while (alive && stoppedBy.isEmpty) {
        try Thread.sleep(beat.toMillis)
        catch { case _: InterruptedException => () }
        if (stoppedBy.isEmpty) check().foreach { by =>
          alive = false
          by match {
            case StoppedBy.NewEngine =>
              log.warn(s"the engine started again: stopping $holding, since its build may differ")
            case _ =>
              log.warn(s"lost $holding: stopping, so no workflow runs beside its new holder")
          }
          stop(by)
        }
      }
    })
    thread.setName("grit-heartbeat")
    thread.setDaemon(true)
    thread.start()
  }

  /** Stops for `by`: [[quiesce]], lapses every watch, closes every desk, stops DBOS, waits up
    * to [[Engine.BodiesWithin]] for every workflow body still running (interrupted by the stop)
    * to return, closes its pool, then [[release]]s. Once; a later or concurrent call returns
    * only when the first has released.
    */
  protected final def stop(by: StoppedBy): Unit =
    if (stopping.compareAndSet(None, Some(by))) {
      try {
        quiesce()
        closeLinked()
        try client.close()
        finally DbosShutdown(dbos, dataSource)
        if (!running.awaitNone(Engine.BodiesWithin))
          LoggerFactory
            .getLogger("grit.engine")
            .warn(s"workflow bodies still running after ${Engine.BodiesWithin}: releasing the lock")
      } finally
        try dataSource.close()
        finally
          try release()
          finally stopped.countDown()
    } else stopped.await()
}
