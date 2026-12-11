package grit.dbos.engine

import scala.util.Using
import scala.util.control.NonFatal

import grit.core.clock.Clock
import grit.core.durable.{Durable, StepRecord}
import grit.core.host.{MachineName, Machines, ProcessIdentity}
import grit.core.id.{SourceId, TurnRef, WorkflowId}
import grit.core.identity.Account
import grit.core.inbox.Inbox
import grit.core.message.Message
import grit.core.place.{Repository, WorkName}
import grit.core.spend.Budget
import grit.core.store.{Origin, StoreError, Tx}
import grit.core.visibility.Visibility
import grit.dbos.internal.{EngineStarts, Reader}
import grit.dbos.sql.{DbConfig, LiveDb}

/** An engine on a live test database, for suites that need one. */
object LiveEngine {

  /** The process every test engine and edge says it is: fixed, so a test can name it. */
  val Identity: ProcessIdentity = ProcessIdentity(ok(MachineName.of("test-machine")), 4242)

  /** No cap, days in UTC: what a test engine takes new messages under unless it says. */
  val Uncapped: Budget = Budget(java.time.ZoneOffset.UTC, None)

  /** A placement that places nothing: the `stitch` body of a suite that does not test
    * placements.
    */
  val Unplaced: WorkflowId -> Durable^ ?-> String =
    id => (_: Durable^) ?=> s"unplaced: ${WorkflowId.value(id)}"

  /** Everything on the engine's machine, `local`: what a test engine runs under unless it says. */
  val Local: Machines = Machines.on(MachineName.Local)

  private def ok[A](e: Either[String, A]): A = e.fold(sys.error, identity)

  /** The machine a test pins a repository to. */
  val Laptop: MachineName = ok(MachineName.of("laptop"))

  /** The repository `grit` on [[Laptop]], three runs at once there; everything else on the
    * engine's, `local`.
    */
  val Pinned: Machines =
    ok(
      Machines.of(MachineName.Local, Vector(ok(Repository.of("grit")) -> Laptop), Map(Laptop -> 3))
    )

  /** A run of work in the repository [[Pinned]] puts on [[Laptop]]. */
  val PinnedWork: Origin = Origin.Work(ok(Repository.of("grit")), ok(WorkName.of("w1")))

  /** The build a test's engine and a machine's executor both run: known and clean, so an
    * executor opens against it whatever the checkout's state.
    */
  val Clean: Build = Build.Known("test", dirty = false)

  /** `text` heard from the local account at `origin` through `inbox`, and its turn started. */
  def ingested(inbox: Inbox, origin: Origin, text: String): TurnRef =
    inbox
      .ingest(origin, SourceId(text), Message.User(text), Account.Local, None)
      .flatMap(t => inbox.startTurn(t).map(_ => t))
      .fold(e => sys.error(s"inbox: $e"), identity)

  /** The workflow `id`'s queue, status and executor, as DBOS records them. */
  def queued(config: DbConfig, id: WorkflowId): Option[(String, String, Option[String])] =
    LiveDb
      .transaction(config) { (tx: Tx^) ?=>
        val conn: java.sql.Connection^{tx} = Tx.connection(tx)
        Using.resource(
          conn.prepareStatement(
            "SELECT queue_name, status, executor_id FROM dbos.workflow_status WHERE workflow_uuid = ?"
          )
        ) { ps =>
          ps.setString(1, WorkflowId.value(id))
          Using.resource(ps.executeQuery()) { rs =>
            Right(
              Option.when(rs.next())(
                (rs.getString(1), rs.getString(2), Option(rs.getString(3)))
              )
            )
          }
        }
      }
      .fold(e => sys.error(s"$e"), identity)

  /** The engine of `config`'s database under application version `version` (a deployment's
    * `runsUnder` when the test launches one), running under
    * `visibility` and `machines`, its inbox dated by `clock`, its start recorded at `build`; throws, naming the holder, when another engine holds its lock (a test that
    * opens two at once has a bug), or naming the compartment `visibility` drops.
    */
  def open(
      config: DbConfig,
      version: String,
      budget: Budget = Uncapped,
      visibility: Visibility = Visibility.Shipped,
      clock: Clock^ = Clock.system(),
      machines: Machines = Local,
      build: Build = Build.current
  ): Engine^ =
    opened(config, version, budget, visibility, machines, clock, 1, build)

  /** As [[open]], after a process that held its lock was halted: the lock is free only once
    * the server notices the halted process's connection gone, which can take a moment under
    * load. Tries every half second for up to 30 seconds; throws, naming the holder, after.
    */
  def reopen(config: DbConfig, version: String): Engine^ =
    opened(config, version, Uncapped, Visibility.Shipped, Local, Clock.system(), 60, Build.current)

  /** The engine, trying `tries` times, half a second apart, while its lock is held. */
  private def opened(
      config: DbConfig,
      version: String,
      budget: Budget,
      visibility: Visibility,
      machines: Machines,
      clock: Clock^,
      tries: Int,
      build: Build
  ): Engine^ =
    Engine.open(config, version, Identity, budget, visibility, machines, clock, build) match {
      case Right(engine) => engine
      case Left(Unopened.Lock(_)) if tries > 1 =>
        Thread.sleep(500)
        opened(config, version, budget, visibility, machines, clock, tries - 1, build)
      case Left(refused) =>
        sys.error(s"the engine could not open: ${refused.message(clock.now())}")
    }

  /** `id`'s recorded steps, with their outputs, as [[Reader.steps]] reads them from `config`'s
    * database: for a suite outside grit.dbos, which may not name the reader.
    */
  def steps(config: DbConfig, id: WorkflowId): Either[StoreError, Vector[StepRecord]] = {
    val reader = Reader.open(config)
    try reader.steps(id)
    finally reader.close()
  }

  /** How many engine starts `config`'s database has recorded; throws when it cannot be read. */
  def starts(config: DbConfig): Int =
    LiveDb.transaction(config)(EngineStarts.all()).fold(e => sys.error(s"starts: $e"), _.size)

  /** Ends the server session holding `config`'s engine row, as a database restart would: its
    * lock goes with it.
    */
  def terminateHolder(config: DbConfig): Unit =
    LiveDb.connected(config) { c =>
      Using.resource(c.createStatement()) { s =>
        Using.resource(
          s.executeQuery("SELECT pg_terminate_backend(backend_pid) FROM grit.engines")
        )(_ => ())
      }
    }

  /** `config`'s engine lock, taken on a session of the test's own as soon as it is free,
    * waiting for it: no engine can take it until the handle is closed.
    */
  def seize(config: DbConfig): AutoCloseable = {
    val conn = config.connect("test-seize")
    try {
      Using.resource(conn.prepareStatement("SELECT pg_advisory_lock(?)")) { ps =>
        ps.setLong(1, EngineLock.Key)
        Using.resource(ps.executeQuery())(_ => ())
      }
      conn
    } catch {
      case NonFatal(e) =>
        conn.close()
        throw e
    }
  }
}
