package grit.dbos.engine

import java.util.concurrent.atomic.AtomicBoolean

import scala.annotation.unused
import scala.concurrent.duration.*
import scala.util.Using

import grit.core.clock.Clock
import grit.core.durable.Durable
import grit.core.id.{SourceId, TurnRef, WorkflowId}
import grit.core.identity.Account
import grit.core.inbox.Inbox
import grit.core.message.Message
import grit.core.store.{Origin, Tx}
import grit.core.visibility.{Subject, Visibility}
import grit.dbos.sql.{
  DbConfig,
  LiveDb,
  Pool,
  SqlConversationStore,
  SqlEntryStore,
  SqlPeriodStore,
  SqlStatements,
  SqlToolRequests,
  TestPostgres
}

import dev.dbos.transact.DBOSClient
import org.postgresql.ds.PGSimpleDataSource
import utest.*

/** The engine lock (ADR 0015) against a real Postgres: one engine per database, a holder
  * named to whoever is refused, and an engine that stops when its lock is gone.
  */
object EngineLockTests extends TestSuite {

  /** A beat short enough for a test to watch several. */
  private val beat = 200.millis

  /** `config` with its schema applied and no engine running, as a first start leaves it. */
  private def fresh(name: String): DbConfig = {
    val c = TestPostgres.freshDatabase(name)
    LiveEngine.open(c, "test").close()
    c
  }

  /** The engine of `config`, beating every [[beat]]. */
  private def engine(config: DbConfig): Engine^ =
    EngineLock.take(config, beat) match {
      case Right(lock) =>
        Engine.start(
          config,
          lock,
          "test",
          LiveEngine.Identity,
          LiveEngine.Uncapped,
          Visibility.Shipped,
          LiveEngine.Local,
          Clock.system()
        ) match {
          case Right(e) => e
          case Left(refused) => sys.error(refused.message(java.time.Instant.now()))
        }
      case Left(refused) => sys.error(s"not taken: $refused")
    }

  /** Runs `sql` on `config`'s database; the rows it changed. */
  private def run(config: DbConfig, sql: String): Int =
    LiveDb.transaction(config) { (tx: Tx^) ?=>
      val conn: java.sql.Connection^{tx} = Tx.connection(tx)
      Using.resource(conn.createStatement())(_.executeUpdate(sql))
    }

  /** The one value `sql` reads from `config`'s database. */
  private def read(config: DbConfig, sql: String): Option[String] =
    LiveDb.transaction(config) { (tx: Tx^) ?=>
      val conn: java.sql.Connection^{tx} = Tx.connection(tx)
      Using.resource(conn.createStatement()) { st =>
        Using.resource(st.executeQuery(sql))(rs => Option.when(rs.next())(rs.getString(1)))
      }
    }

  /** Whether `config`'s lock is free: taken and at once released. */
  private def free(config: DbConfig): Boolean =
    EngineLock.take(config) match {
      case Right(lock) => lock.close(); true
      case Left(_) => false
    }

  /** Waits up to `within` for `ok`; whether it came. */
  private def eventually(within: FiniteDuration)(ok: => Boolean): Boolean = {
    val until = System.nanoTime() + within.toNanos
    var done = ok
    while (!done && System.nanoTime() < until) { Thread.sleep(50); done = ok }
    done
  }

  import LiveEngine.terminateHolder

  private def noop(id: WorkflowId)(using @unused d: Durable^): String = WorkflowId.value(id)

  private def started(inbox: Inbox^, source: String): TurnRef =
    (for {
      t <- inbox.ingest(
        Origin.Task("lock", source),
        SourceId(source),
        Message.User(source),
        Account.Local,
        None
      )
      _ <- inbox.startTurn(t)
    } yield t).fold(e => sys.error(s"inbox: $e"), identity)

  private def status(config: DbConfig, turn: TurnRef): Option[String] =
    read(
      config,
      s"SELECT status FROM dbos.workflow_status WHERE workflow_uuid = '${WorkflowId.value(turn.workflowId)}'"
    )

  val tests = Tests {
    test("a second engine on one database is refused, naming the first's machine and pid") {
      val config = fresh("lock_second")
      val first = engine(config)
      try
        EngineLock.take(config).left.map(_.named.map(h => (h.machine, h.pid, h.epoch))) ==>
          Left(Some(("test-machine", 4242L, "test")))
      finally first.close()
    }

    test("a closed lock is free at once: taken by another session straight after, 50 times") {
      val config = fresh("lock_reopen")
      // A session already open, so nothing but the close itself comes between the two.
      val refused = Using.resource(
        java.sql.DriverManager.getConnection(config.jdbcUrl, config.user, config.password)
      ) { other =>
        def tryLock(sql: String): Boolean =
          Using.resource(other.prepareStatement(sql)) { ps =>
            ps.setLong(1, EngineLock.Key)
            Using.resource(ps.executeQuery())(rs => rs.next() && rs.getBoolean(1))
          }
        (1 to 50).count { _ =>
          EngineLock.take(config) match {
            case Right(lock) => lock.close()
            case Left(refused) => sys.error(s"not taken: $refused")
          }
          val got = tryLock("SELECT pg_try_advisory_lock(?)")
          if (got) tryLock("SELECT pg_advisory_unlock(?)")
          !got
        }
      }
      refused ==> 0
    }

    test("a row left by a dead engine is not named as the holder") {
      val config = fresh("lock_dead_row")
      val dead = engine(config)
      try {
        terminateHolder(config)
        assert(eventually(5.seconds)(free(config)))
      } finally dead.close()
      // The dead engine's row is still there; the next holder has not written its own.
      val next = EngineLock.take(config) match {
        case Right(lock) => lock
        case Left(refused) => sys.error(s"$refused")
      }
      try EngineLock.take(config) ==> Left(NotTaken.HeldUnnamed)
      finally next.close()
    }

    test("two databases on one server do not contend") {
      val one = engine(fresh("lock_one"))
      try {
        val two = EngineLock.take(fresh("lock_two"))
        two.foreach(_.close())
        assert(two.isRight)
      } finally one.close()
    }

    test(
      "an engine keeps its lock on a session of its own, outside its pool, across more transactions than the pool has sessions and a sweep"
    ) {
      val config = fresh("lock_pool")
      val held = engine(config)
      try {
        Vector.fill(5 * Pool.Size)(held.db.read(Subject.Public)(SqlStatements.now).isRight) ==>
          Vector.fill(5 * Pool.Size)(true)
        assert(held.sweep(java.time.Instant.now()).isRight)
        read(
          config,
          """SELECT a.application_name FROM pg_locks l JOIN pg_stat_activity a ON a.pid = l.pid
            | WHERE l.locktype = 'advisory' AND l.granted
            |   AND l.database = (SELECT oid FROM pg_database WHERE datname = current_database())""".stripMargin
        ) ==> Some("grit-lock")
        EngineLock.take(config).left.map(_.named.map(_.pid)) ==> Left(Some(4242L))
      } finally held.close()
      assert(free(config))
    }

    test("a holder's heartbeat advances") {
      val config = fresh("lock_beat")
      val held = engine(config)
      try {
        val before = read(config, "SELECT heartbeat_at::text FROM grit.engines")
        assert(
          eventually(5.seconds)(
            read(config, "SELECT heartbeat_at::text FROM grit.engines") != before
          )
        )
      } finally held.close()
    }

    test(
      "an engine whose lock connection is terminated stops the turn it is running, which stays pending"
    ) {
      val config = fresh("lock_lost_running")
      val interrupted = new AtomicBoolean(false)
      val running = new AtomicBoolean(false)
      val lost = engine(config)
      try {
        lost.launch(
          _ =>
            d ?=> {
              d.step("block") { () =>
                running.set(true)
                try { Thread.sleep(60000); "slept" }
                catch { case _: InterruptedException => interrupted.set(true); "interrupted" }
              }
            },
          noop,
          noop,
          noop,
          noop,
          LiveEngine.Unplaced,
          Vector.empty
        )
        val turn = started(lost.inbox, "running")
        assert(eventually(20.seconds)(running.get()))
        terminateHolder(config)
        assert(eventually(beat * 3 + 2.seconds)(interrupted.get()))
        assert(eventually(5.seconds)(free(config)))
        status(config, turn) ==> Some("PENDING")
      } finally lost.close()
    }

    test("an engine whose lock is lost dequeues nothing after") {
      val config = fresh("lock_lost_queue")
      val lost = engine(config)
      val ran = new AtomicBoolean(false)
      try {
        lost.launch(
          id => d ?=> { ran.set(true); WorkflowId.value(id) },
          noop,
          noop,
          noop,
          noop,
          LiveEngine.Unplaced,
          Vector.empty
        )
        terminateHolder(config)
        // The lock is free at once, but the engine notices only at its next beat and runs until
        // then (ADR 0015's two-engine window): "after" is after it stopped for the loss. A close
        // during that stop returns once it has finished, DBOS shut down.
        assert(eventually(beat * 3 + 2.seconds)(lost.stoppedBy == Some(StoppedBy.LockLost)))
        lost.close()
        // Enqueued by an edge after the engine stopped: nothing here may run it.
        val ds = new PGSimpleDataSource()
        ds.setURL(config.jdbcUrl)
        ds.setUser(config.user)
        ds.setPassword(config.password)
        val client = new DBOSClient(ds)
        val turn =
          try {
            val entries = new SqlEntryStore()
            started(
              new SqlInbox(
                ds,
                client,
                new SqlConversationStore(),
                entries,
                new SqlPeriodStore(entries),
                new grit.dbos.sql.SqlSpeechStore,
                new grit.dbos.sql.SqlUsageLedger(),
                LiveEngine.Uncapped,
                new grit.dbos.sql.SqlSchedules(new grit.dbos.sql.SqlTombstones),
                Visibility.Shipped,
                LiveEngine.Local,
                grit.core.clock.Clock.system(),
                new SqlToolRequests()
              ),
              "after"
            )
          } finally client.close()
        Thread.sleep(1000) // ten of the engine's polls (Queues.PollEvery)
        (ran.get(), status(config, turn)) ==> (false, Some("ENQUEUED"))
      } finally lost.close()
    }

    test("closing an engine releases its lock only after its running bodies return") {
      val config = fresh("lock_close_order")
      val running = new AtomicBoolean(false)
      val interrupted = new AtomicBoolean(false)
      val let = new AtomicBoolean(false)
      val closing = engine(config)
      closing.launch(
        _ =>
          d ?=> {
            d.step("stubborn") { () =>
              running.set(true)
              // Holds on past its interrupt until the test lets it go, as a step that ignores
              // it would.
              try Thread.sleep(60000)
              catch { case _: InterruptedException => interrupted.set(true) }
              while (!let.get()) Thread.onSpinWait()
              "done"
            }
          },
        noop,
        noop,
        noop,
        noop,
        LiveEngine.Unplaced,
        Vector.empty
      )
      val _ = started(closing.inbox, "stubborn")
      assert(eventually(20.seconds)(running.get()))
      val closer = new Thread(() => closing.close())
      closer.start()
      // DBOS has stopped and interrupted the body, which is still running.
      assert(eventually(20.seconds)(interrupted.get()))
      Thread.sleep(500)
      val during = free(config)
      let.set(true)
      closer.join()
      (during, free(config)) ==> (false, true)
    }

    test(
      "an engine whose lock connection is terminated says it stopped by losing its lock, and a close after returns only once its running bodies have"
    ) {
      val config = fresh("lock_lost_then_closed")
      val interrupted = new AtomicBoolean(false)
      val returned = new AtomicBoolean(false)
      val losing = engine(config)
      val running = new AtomicBoolean(false)
      losing.launch(
        _ =>
          d ?=> {
            d.step("stubborn") { () =>
              running.set(true)
              // Holds on for half a second past its interrupt, as a step that ignores it would:
              // longer than a close that did not wait for it would take to return.
              try Thread.sleep(60000)
              catch { case _: InterruptedException => interrupted.set(true) }
              val until = System.nanoTime() + 500.millis.toNanos
              while (System.nanoTime() < until) {}
              returned.set(true)
              "done"
            }
          },
        noop,
        noop,
        noop,
        noop,
        LiveEngine.Unplaced,
        Vector.empty
      )
      val _ = started(losing.inbox, "stubborn")
      assert(eventually(20.seconds)(running.get()))
      terminateHolder(config)
      // The heartbeat is closing the engine, and has interrupted the body, still running.
      assert(eventually(20.seconds)(interrupted.get()))
      losing.close()
      (losing.stoppedBy, returned.get()) ==> (Some(StoppedBy.LockLost), true)
    }

    test("an engine whose row is deleted stops, and frees the lock") {
      val config = fresh("lock_row_deleted")
      val held = engine(config)
      try {
        run(config, "DELETE FROM grit.engines") ==> 1
        assert(eventually(5.seconds)(free(config)))
      } finally held.close()
    }

    test("the engine holding the lock runs new turns, though the database has seen a newer epoch") {
      val config = TestPostgres.freshDatabase("lock_older_epoch")
      def launched(epoch: String): Engine^ = {
        assert(eventually(5.seconds)(free(config)))
        val e = LiveEngine.open(config, epoch)
        e.launch(
          id => d ?=> s"ran ${WorkflowId.value(id)}",
          noop,
          noop,
          noop,
          noop,
          LiveEngine.Unplaced,
          Vector.empty
        )
        e
      }
      // Epoch "test" is registered first, then a newer one, so "test" is not DBOS's latest.
      launched("test").close()
      launched("2099-01-01").close()
      val older = launched("test")
      try {
        val turn = started(older.inbox, "older")
        val _ = eventually(10.seconds)(status(config, turn).contains("SUCCESS"))
        status(config, turn) ==> Some("SUCCESS")
      } finally older.close()
    }
  }
}
