package grit.app.main

import java.time.Instant
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicReference

import scala.annotation.unused
import scala.concurrent.duration.*
import scala.util.Using

import grit.core.clock.Clock
import grit.core.durable.Durable
import grit.core.host.MachineName
import grit.core.id.{CloseRef, DocKey, PeriodRef, PeriodSeq, PluginName, SourceId, WorkflowId}
import grit.core.identity.Account
import grit.core.message.Message
import grit.core.period.{CloseOrdinal, CloseReason, Probability, TestClosings}
import grit.core.place.{Directory, WorkName}
import grit.core.plugin.{Plugin, PostRef}
import grit.core.store.{Origin, Sealed}
import grit.core.visibility.Subject
import grit.dbos.engine.{Engine, LiveEngine}
import grit.dbos.sql.{DbConfig, LiveDb, TestPostgres}
import grit.host.git.GitFixture
import grit.kit.deployment.{Deployment, RepositoryWork}
import grit.kit.environment.Secrets
import grit.kit.run.{Kit, KitFailure}
import grit.lifecycle.post.{PostEnv, Posting}

import utest.*

/** Against Postgres and DBOS: a machine's serving ([[Kit.serveMachine]]) beside an engine in
  * this process, which reopens after losing its lock and runs what is queued for its machine,
  * and refuses a machine it would run nothing on; and a pinned conversation's period, closed
  * late while its machine was down, still posted.
  */
object MachineServeLiveTests extends TestSuite {

  private val laptop = LiveEngine.Laptop

  private def nothing(id: WorkflowId)(using @unused d: Durable^): String = WorkflowId.value(id)

  /** Hosting `work`'s repository on [[laptop]], one run at a time there. */
  private def pinned(work: RepositoryWork): Deployment =
    ServedRepositoryLiveTests.deployment(work, Some(laptop -> 1))

  /** [[Kit.servingMachine]] of `d` for [[laptop]] over `config`'s database, holding the clones
    * `clones` declares, as grit at [[LiveEngine.Clean]], on a thread of its own until [[stop]].
    */
  private final class Serving(d: Deployment, config: DbConfig, clones: Map[String, String]) {
    private val stopped = new CountDownLatch(1)
    private val ended = new AtomicReference[Option[Either[KitFailure, Unit]]](None)
    private val thread = {
      val env = ServedDeployment.env(config) ++ clones
      val secrets =
        Secrets.of(env, d, Right("test-machine")).fold(r => sys.error(r.message), identity)
      new Thread(() =>
        ended.set(
          Some(
            Kit.servingMachine(d, secrets, laptop, env, Clock.system(), stopped, LiveEngine.Clean)
          )
        )
      )
    }
    thread.setDaemon(true)
    thread.start()

    /** Stops serving and waits up to a minute for it to end; what it returned, if it did. */
    def stop(): Option[Either[KitFailure, Unit]] = {
      stopped.countDown()
      thread.join(60.seconds.toMillis)
      ended.get()
    }
  }

  /** The server pid of the session holding [[laptop]]'s lock on `config`'s database, if one
    * does. Every `it` JVM shares one server, and another suite's laptop holds a lock of the same
    * name on its own.
    */
  private def lockHolder(config: DbConfig): Option[Int] =
    LiveDb.connected(config) { c =>
      Using.resource(c.createStatement()) { s =>
        Using.resource(
          s.executeQuery(
            """SELECT pid FROM pg_stat_activity
              | WHERE application_name = 'grit-lock-laptop' AND datname = current_database()""".stripMargin
          )
        )(rs => Option.when(rs.next())(rs.getInt(1)))
      }
    }

  private def terminate(config: DbConfig, pid: Int): Unit =
    LiveDb.connected(config) { c =>
      Using.resource(c.createStatement()) { s =>
        Using.resource(s.executeQuery(s"SELECT pg_terminate_backend($pid)"))(_ => ())
      }
    }

  /** Waits up to `within` for `ok`; whether it came. */
  private def eventually(within: FiniteDuration)(ok: => Boolean): Boolean = {
    val until = System.nanoTime() + within.toNanos
    var done = ok
    while (!done && System.nanoTime() < until) { Thread.sleep(100); done = ok }
    done
  }

  /** One message said at `origin`, then its conversation's first period sealed as closed at
    * `at`.
    */
  private def sealedAt(engine: Engine^, origin: Origin, text: String, at: Instant): Unit = {
    val t = engine.inbox
      .ingest(origin, SourceId(text), Message.User(text), Account.Local, None)
      .fold(e => sys.error(s"$e"), identity)
    val ref = PeriodRef(t.conversationId, PeriodSeq.of(1L).getOrElse(sys.error("seq")))
    engine.jot.write(Subject.Public)(
      engine.periods.seal(
        CloseRef(ref, t.turnSeq, Instant.EPOCH),
        CloseReason.Resolved(Probability.One),
        TestClosings.prose(s"$text. More."),
        at
      )
    ) ==> Right(Sealed.Closed(ref.closingId))
  }

  /** `engine` launched with posting to `plugins` and every other body doing nothing. */
  private def posting(engine: Engine^, plugins: Vector[Plugin]): Unit =
    engine.launch(
      nothing,
      nothing,
      nothing,
      Posting.body(
        plugins,
        PostEnv(
          engine.periods,
          engine.cursors,
          engine.cache,
          engine.keeper,
          engine.tombstones,
          engine.jot,
          Clock.system()
        )
      ),
      nothing,
      LiveEngine.Unplaced,
      plugins
    )

  val tests = Tests {
    test(
      "a machine's serving whose lock connection is terminated opens again, and runs a turn queued for the machine"
    ) {
      GitFixture.inRepository { repo =>
        val config = TestPostgres.freshDatabase("machine_serve_reopens")
        val d = pinned(RepositoryWork(GitFixture.repository, None))
        val engine = LiveEngine.open(
          config,
          d.runsUnder,
          machines = d.machines,
          build = LiveEngine.Clean
        )
        try {
          engine.launch(
            nothing,
            nothing,
            nothing,
            nothing,
            nothing,
            LiveEngine.Unplaced,
            Vector.empty
          )
          val serving = new Serving(d, config, ServedRepositoryLiveTests.holding(repo))
          val seen =
            try {
              val first = eventually(60.seconds)(lockHolder(config).nonEmpty)
              val was = lockHolder(config)
              was.foreach(terminate(config, _))
              val reopened =
                eventually(60.seconds)(lockHolder(config).exists(p => !was.contains(p)))
              val work = Origin.Work(
                GitFixture.repository,
                WorkName.of("after").fold(sys.error, identity)
              )
              val turn = LiveEngine.ingested(engine.inbox, work, "after the reopening")
              val ran = eventually(60.seconds)(
                LiveEngine.queued(config, turn.workflowId).exists(_._2 == "SUCCESS")
              )
              (first, reopened, ran, LiveEngine.queued(config, turn.workflowId))
            } finally { val _ = serving.stop() }
          (seen, serving.stop()) ==> (
            (
              (true, true, true, Some(("turns-laptop", "SUCCESS", Some("laptop")))),
              Some(Right(()))
            )
          )
        } finally engine.close()
      }
    }

    test(
      "a machine hosting nothing, and the engine's own though it hosts the repository, are refused before anything runs"
    ) {
      val clone = RepositoryWork(GitFixture.repository, None)
      val env = ServedDeployment.env(DbConfig("jdbc:postgresql://127.0.0.1:1/none", "u", "p"))
      val desk = MachineName.of("desk").fold(sys.error, identity)
      val onEngine = ServedRepositoryLiveTests.deployment(clone)
      (
        Kit.serveMachine(pinned(clone), env + ("GRIT_MACHINE" -> "desk")),
        Kit.serveMachine(onEngine, env + ("GRIT_MACHINE" -> MachineName.value(MachineName.Local)))
      ) ==> (
        (Left(KitFailure.NothingHosted(desk)), Left(KitFailure.NothingHosted(MachineName.Local)))
      )
    }

    test(
      "a pinned conversation's period, closed after a later period of another conversation was posted, is still posted"
    ) {
      val config = TestPostgres.freshDatabase("machine_late_close")
      val engine = LiveEngine.open(config, "test", machines = LiveEngine.Pinned)
      try {
        val noting =
          new PluginLiveTests.Noting(PluginName.of("noting").getOrElse(sys.error("noting")))
        posting(engine, Vector(noting))
        val tui = Origin.Tui(Directory.of("/machine").fold(sys.error, identity), "s")
        sealedAt(engine, tui, "the other's", Instant.parse("2026-09-22T10:00:00Z"))
        val first = PostRef(noting.name, 1, CloseOrdinal.Start, 0)
        val firstPosted = engine.sweep(Instant.now()).map(_.posted)
        val firstDone = eventually(30.seconds)(
          LiveEngine.queued(config, first.workflowId).exists(_._2 == "SUCCESS")
        )
        // Its machine was down: its period closes only now, though its talk came first.
        sealedAt(engine, LiveEngine.PinnedWork, "the pinned", Instant.parse("2026-09-21T10:00:00Z"))
        val second = engine.sweep(Instant.now()).map(_.posted)
        val secondDone = second.toOption.flatMap(_.headOption).exists { run =>
          eventually(30.seconds)(
            LiveEngine.queued(config, run.workflowId).exists(_._2 == "SUCCESS")
          )
        }
        val kept = engine.db
          .read(Subject.Public)(engine.reads(noting.name).documents.newest(10))
          .map(_.map(d => DocKey.value(d.key)).sorted)
        (firstPosted, firstDone, second.map(_.size), secondDone, kept) ==> (
          (Right(Vector(first)), true, Right(1), true, Right(Vector("1", "2")))
        )
      } finally engine.close()
    }
  }
}
