package grit.dbos.engine

import java.sql.Connection
import javax.sql.DataSource

import scala.util.Using
import scala.util.control.NonFatal

import grit.core.clock.Clock
import grit.core.durable.Durable
import grit.core.edge.{Desk, DeskError}
import grit.core.host.{MachineName, Machines, ProcessIdentity}
import grit.core.id.{PrincipalId, WorkflowId}
import grit.core.place.Place
import grit.core.plugin.Plugin
import grit.core.spend.Budget
import grit.core.triage.Shadowing
import grit.core.visibility.{Compartment, Compartments, Visibility}
import grit.dbos.sql.{DbConfig, Opener, Pool, SqlLabels}
import grit.dbos.workflow.Turns

import dev.dbos.transact.DBOS
import com.zaxxer.hikari.HikariDataSource

/** grit's workflows for one machine of a database another process is the engine of
  * (ADR 0015, ADR 0070): a DBOS executor whose id is the machine's name, dequeuing only that
  * machine's queue ([[grit.dbos.workflow.Turns.queueOf]]) and recovering at launch only what
  * it began; with an engine's stores, inbox and desks, but no schema applied, no compartments,
  * row or queue written, and no sweep. Its lock's heartbeat also reads the engine's newest
  * start: on losing its lock, or on a start newer than the one it opened against, it stops as
  * [[Executor.close]] does.
  */
final class Executor private (
    dbos: DBOS,
    pool: HikariDataSource,
    lock: MachineLock^,
    config: DbConfig,
    val machine: MachineName,
    against: Build.Started,
    identity: ProcessIdentity,
    metering: Budget,
    visibility: Visibility,
    machines: Machines,
    dating: Clock^
) extends Executing(dbos, config, pool, identity, metering, visibility, machines, dating) {

  def register(principal: PrincipalId, places: Set[Place]): Either[DeskError, Desk^] =
    opened(principal, places)

  /** Registers each body as its workflow's, then starts running what its machine's queue holds,
    * first what it began and did not finish; it declares nothing of `plugins` or `shadowing`,
    * which are the engine's to sweep. Once. Throws as DBOS's own launch throws when it cannot
    * start.
    */
  override def launch(
      turn: WorkflowId => Durable^ ?=> String,
      close: WorkflowId => Durable^ ?=> String,
      settle: WorkflowId => Durable^ ?=> String,
      post: WorkflowId => Durable^ ?=> String,
      triage: WorkflowId => Durable^ ?=> String,
      stitch: WorkflowId => Durable^ ?=> String,
      plugins: Vector[Plugin],
      shadow: WorkflowId => Durable^ ?=> String,
      shadowing: Vector[Shadowing],
      run: WorkflowId => Durable^ ?=> String
  ): Unit = {
    registered(turn, close, settle, post, triage, stitch, shadow, run)
    // The engine has registered this machine's queue, and made this epoch the latest version
    // (Engine.launch), which is all DBOS needs to dequeue here what grit enqueues.
    dbos.launch()
  }

  /** Stops DBOS, waits up to [[Engine.BodiesWithin]] for running bodies, closes its pool, then
    * releases its lock.
    */
  def close(): Unit = stop(StoppedBy.Close)

  protected def release(): Unit = lock.close()

  /** Checks the lock, then the engine's newest start, every beat. Once, from [[Executor.open]]. */
  private def beat(): Unit =
    beating(lock.beat, s"machine ${MachineName.value(machine)}'s lock") { () =>
      if (!lock.beatOnce()) Some(StoppedBy.LockLost)
      else
        // A read that fails is read again at the next beat: the lock says this still runs.
        Executor.newest(dataSource) match {
          case Right(Some(started)) if started != against => Some(StoppedBy.NewEngine)
          case _ => None
        }
    }
}

object Executor {

  /** `machine`'s executor on the database `config` names, as grit of application version
    * `version` (as [[Engine.start]] takes it) at `build` (this process's own unless a test
    * names another) in the process `identity` names, under `visibility`, its queues as
    * `machines` gives them, `machine` not being their engine's; or why not, checked in this
    * order, nothing written: as [[MachineLock.take]] refuses; [[ExecutorRefused.NoEngineYet]]
    * when no engine has started there; [[ExecutorRefused.OtherVersion]] unless `version` and
    * `build` are the newest engine start's, both `Known` and clean;
    * [[ExecutorRefused.OtherCompartments]] unless `visibility`'s compartments are the newest
    * recorded. It guarantees the build the engine last started with, not that build's
    * deployment code: two kalandra builds of one deployment version look alike. Throws, having
    * released the lock, when the database fails after the lock is taken.
    */
  private[grit] def open(
      config: DbConfig,
      machine: MachineName,
      version: String,
      identity: ProcessIdentity,
      budget: Budget,
      visibility: Visibility,
      machines: Machines,
      clock: Clock^,
      build: Build = Build.current
  ): Either[ExecutorRefused, Executor^] =
    MachineLock.take(config, machine) match {
      case Left(why) => Left(ExecutorRefused.Lock(why))
      case Right(lock) =>
        try
          checked(config, version, build, visibility) match {
            case Left(refused) =>
              lock.close()
              Left(refused)
            case Right(against) =>
              val dbos = new DBOS(
                Engine
                  .executing(config, version)
                  .withExecutorId(MachineName.value(machine))
                  .withListenQueues(Turns.queueOn(machines, machine))
              )
              val pool = Pool.open(config, readOnly = false)
              val executor =
                try
                  new Executor(
                    dbos,
                    pool,
                    lock,
                    config,
                    machine,
                    against,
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
              executor.beat()
              Right(executor)
          }
        catch {
          case e: Throwable =>
            lock.close()
            throw e
        }
    }

  /** The engine start an executor of `version` at `build` under `visibility` may open against,
    * read on a session of its own and writing nothing; or why it may not.
    */
  private def checked(
      config: DbConfig,
      version: String,
      build: Build,
      visibility: Visibility
  ): Either[ExecutorRefused, Build.Started] =
    Using.resource(config.connect("grit-executor")) { conn =>
      newestOn(conn) match {
        case None => Left(ExecutorRefused.NoEngineYet)
        case Some(started) =>
          val clean = build match {
            case Build.Known(_, dirty) => !dirty
            case Build.Unknown => false
          }
          if (!clean || started.epoch != version || started.build != build)
            Left(ExecutorRefused.OtherVersion(started, version, build))
          else {
            conn.setAutoCommit(false)
            val recorded =
              try
                new Opener(visibility).maintained(conn).flatMap(tx => SqlLabels.recorded(using tx))
              finally conn.rollback()
            recorded match {
              case Left(e) => sys.error(s"the compartments could not be read: $e")
              case Right(r) if r != visibility.compartments =>
                Left(ExecutorRefused.OtherCompartments(r, visibility.compartments))
              case Right(_) => Right(started)
            }
          }
      }
    }

  /** The newest engine start `dataSource`'s database records, if any; `Left` when it cannot be
    * read.
    */
  private def newest(dataSource: DataSource): Either[String, Option[Build.Started]] =
    try Right(Using.resource(dataSource.getConnection())(newestOn))
    catch { case NonFatal(e) => Left(Option(e.getMessage).getOrElse(e.toString)) }

  /** The newest engine start the database `conn` is on records; `None` when none has started
    * there, its schema not even applied. Throws when it cannot be read.
    */
  private def newestOn(conn: Connection): Option[Build.Started] =
    Using.resource(conn.createStatement()) { st =>
      val applied = Using.resource(
        st.executeQuery("SELECT to_regclass('grit.engine_starts') IS NOT NULL")
      )(rs => rs.next() && rs.getBoolean(1))
      if (!applied) None
      else
        Using.resource(
          st.executeQuery(
            """SELECT started_at, machine, pid, epoch, commit, dirty FROM grit.engine_starts
              | ORDER BY started_at DESC, id DESC LIMIT 1""".stripMargin
          )
        )(rs => Option.when(rs.next())(Build.started(rs)))
    }
}

/** Why a machine's executor did not open. */
enum ExecutorRefused extends caps.Pure {

  case Lock(why: NotTaken)

  case NoEngineYet

  /** The engine last started as `engine`; this process is `version` at `build`. */
  case OtherVersion(engine: Build.Started, version: String, build: Build)

  case OtherCompartments(recorded: Compartments, declared: Compartments)

  /** One line for a person. */
  def message: String = this match {
    case Lock(NotTaken.Held(_) | NotTaken.HeldUnnamed) =>
      "this machine's executor is already running on this database: quit it first"
    case Lock(NotTaken.Unreachable(why)) => s"the database cannot be reached: $why"
    case NoEngineYet =>
      "no engine has started on this database yet: start the deployment's engine first"
    case OtherVersion(engine, version, build) =>
      s"the engine last started at ${engine.at} as ${engine.epoch} at ${ExecutorRefused.named(engine.build)}, " +
        s"and this grit is $version at ${ExecutorRefused.named(build)}: run the engine's own build, " +
        "committed and clean"
    case OtherCompartments(recorded, declared) =>
      s"this database runs under the compartments ${ExecutorRefused.named(recorded)}, and this " +
        s"deployment declares ${ExecutorRefused.named(declared)}: start the engine under these first"
  }
}

object ExecutorRefused {

  /** `build` as [[ExecutorRefused.message]] names it. */
  private def named(build: Build): String = build match {
    case Build.Known(commit, dirty) => if (dirty) s"$commit (dirty)" else commit
    case Build.Unknown => "an unknown build"
  }

  /** `compartments` as [[ExecutorRefused.message]] names them. */
  private def named(compartments: Compartments): String =
    compartments.declared.toVector.map(Compartment.name).sorted.mkString("{", ", ", "}")
}
