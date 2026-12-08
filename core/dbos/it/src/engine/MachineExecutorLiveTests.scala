package grit.dbos.engine

import java.util.concurrent.TimeUnit

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

import grit.core.clock.Clock
import grit.core.durable.Durable
import grit.core.id.{TurnRef, WorkflowId}
import grit.core.visibility.{Compartment, Compartments, RoomLabels, Visibility}
import grit.dbos.sql.{DbConfig, LiveDb, TestPostgres}

import utest.*

/** A machine's executor (ADR 0070) against a real Postgres: its lock, the refusals it opens
  * under, and a child JVM ([[MachineChild]]) that runs, crashes, recovers and stops as a
  * laptop's would, beside an engine in this one.
  */
object MachineExecutorLiveTests extends TestSuite {

  import LiveEngine.{Clean, Laptop, Pinned, PinnedWork, ingested, queued}

  private val nothing = (id: WorkflowId) => (_: Durable^) ?=> WorkflowId.value(id)

  /** `config`'s engine under [[Pinned]] at [[Clean]], launched with bodies that do nothing. */
  private def engine(config: DbConfig, visibility: Visibility = Visibility.Shipped): Engine^ = {
    val e =
      LiveEngine.open(config, "test", visibility = visibility, machines = Pinned, build = Clean)
    e.launch(nothing, nothing, nothing, nothing, nothing, LiveEngine.Unplaced, Vector.empty)
    e
  }

  /** [[MachineChild]] started on `config`'s database with `flags`. */
  private def child(config: DbConfig, flags: String*): Process = {
    val command = Vector(sys.env("GRIT_TEST_JAVA")) ++
      sys.env("GRIT_TEST_FORK_ARGS").split(" ").filter(_.nonEmpty) ++
      Vector("-cp", sys.env("GRIT_TEST_CLASSPATH"), "grit.dbos.engine.MachineChild") ++ flags
    val builder = new ProcessBuilder(command.asJava)
      .redirectErrorStream(true)
      .redirectOutput(ProcessBuilder.Redirect.DISCARD)
    val env = builder.environment()
    env.put("GRIT_DATABASE_URL", config.jdbcUrl)
    env.put("GRIT_DATABASE_USER", config.user)
    env.put("GRIT_DATABASE_PASSWORD", config.password)
    builder.start()
  }

  /** `process`'s exit code, waiting up to `within`; `None` if it is still running. */
  private def exited(process: Process, within: FiniteDuration): Option[Int] =
    Option.when(process.waitFor(within.toMillis, TimeUnit.MILLISECONDS))(process.exitValue())

  /** Waits up to `within` for `ok`; whether it came. */
  private def eventually(within: FiniteDuration)(ok: => Boolean): Boolean = {
    val until = System.nanoTime() + within.toNanos
    var done = ok
    while (!done && System.nanoTime() < until) { Thread.sleep(100); done = ok }
    done
  }

  private def status(config: DbConfig, turn: TurnRef): Option[(String, String, Option[String])] =
    queued(config, turn.workflowId)

  /** The executor of [[Laptop]] opened in this process as grit `version` at `build` under
    * `visibility`, closed at once if it opened.
    */
  private def tried(
      config: DbConfig,
      version: String = "test",
      build: Build = Clean,
      visibility: Visibility = Visibility.Shipped
  ): Either[ExecutorRefused, Unit] =
    Executor.open(
      config,
      Laptop,
      version,
      LiveEngine.Identity,
      LiveEngine.Uncapped,
      visibility,
      Pinned,
      Clock.system(),
      build
    ) match {
      case Left(refused) => Left(refused)
      case Right(executor) => Right(executor.close())
    }

  /** A visibility declaring `names`, and nothing else. */
  private def declaring(names: String*): Visibility =
    names.toVector
      .foldLeft[Either[String, Vector[Compartment]]](Right(Vector.empty))((acc, n) =>
        acc.flatMap(cs => Compartment.of(n).map(cs :+ _))
      )
      .flatMap(cs => Compartments.of(cs).left.map(c => s"twice: ${Compartment.name(c)}"))
      .flatMap(cs =>
        Visibility.of(cs, RoomLabels.Public, Vector.empty, Vector.empty).left.map(_.toString)
      )
      .fold(sys.error, identity)

  /** How many rows `table` holds in `config`'s database. */
  private def count(config: DbConfig, table: String): Int =
    LiveDb.connected(config) { c =>
      Using.resource(c.createStatement()) { s =>
        Using.resource(s.executeQuery(s"SELECT count(*) FROM $table"))(rs => {
          rs.next(); rs.getInt(1)
        })
      }
    }

  /** Ends the server session holding [[Laptop]]'s lock on `config`'s database. Every `it` JVM
    * shares one server, and another suite's laptop holds a lock of the same name on its own.
    */
  private def terminateLock(config: DbConfig): Unit =
    LiveDb.connected(config) { c =>
      Using.resource(c.createStatement()) { s =>
        Using.resource(
          s.executeQuery(
            """SELECT pg_terminate_backend(pid) FROM pg_stat_activity
              | WHERE application_name = 'grit-lock-laptop' AND datname = current_database()""".stripMargin
          )
        )(_ => ())
      }
    }

  val tests = Tests {
    test("a machine's lock taken twice is held the second time") {
      val config = TestPostgres.freshDatabase("machine_lock_twice")
      MachineLock.take(config, Laptop) match {
        case Left(why) => sys.error(s"not taken: $why")
        case Right(first) =>
          try {
            val second = MachineLock.take(config, Laptop)
            second.foreach(_.close())
            second ==> Left(NotTaken.HeldUnnamed)
          } finally first.close()
      }
    }

    test("a machine's lock and the engine's do not contend") {
      val config = TestPostgres.freshDatabase("machine_lock_engine")
      MachineLock.take(config, Laptop) match {
        case Left(why) => sys.error(s"not taken: $why")
        case Right(machine) =>
          try {
            val engine = EngineLock.take(config)
            engine.foreach(_.close())
            engine.isRight ==> true
          } finally machine.close()
      }
    }

    test("a pinned turn runs on its machine's executor, under the machine's name") {
      val config = TestPostgres.freshDatabase("machine_runs")
      val e = engine(config)
      val laptop = child(config)
      try {
        val turn = ingested(e.inbox, PinnedWork, "pinned")
        val ran = eventually(60.seconds)(status(config, turn).exists(_._2 == "SUCCESS"))
        (ran, status(config, turn)) ==> (true, Some(("turns-laptop", "SUCCESS", Some("laptop"))))
      } finally {
        laptop.destroyForcibly()
        e.close()
      }
    }

    test(
      "a turn whose machine halted inside its step stays pending there, across an engine's restart, until the machine starts again"
    ) {
      val config = TestPostgres.freshDatabase("machine_recovers")
      val first = engine(config)
      val halting = child(config, "--halt-in-step")
      val (turn, code, halted) =
        try {
          val turn = ingested(first.inbox, PinnedWork, "halted")
          val code = exited(halting, 60.seconds)
          (turn, code, status(config, turn))
        } finally {
          halting.destroyForcibly()
          first.close()
        }
      val second = engine(config)
      try {
        // Ten of the engine's polls (Queues.PollEvery), and its recovery at launch.
        Thread.sleep(1000)
        val afterRestart = status(config, turn)
        val laptop = child(config)
        try {
          val recovered = eventually(60.seconds)(status(config, turn).exists(_._2 == "SUCCESS"))
          (code, halted, afterRestart, recovered, status(config, turn)) ==> (
            (
              Some(MachineChild.Halted),
              Some(("turns-laptop", "PENDING", Some("laptop"))),
              Some(("turns-laptop", "PENDING", Some("laptop"))),
              true,
              Some(("turns-laptop", "SUCCESS", Some("laptop")))
            )
          )
        } finally laptop.destroyForcibly()
      } finally second.close()
    }

    test("an executor opens only on a database an engine has started") {
      val config = TestPostgres.freshDatabase("machine_no_engine")
      tried(config) ==> Left(ExecutorRefused.NoEngineYet)
    }

    test(
      "an executor of another version or build than the engine's newest start is refused, and leaves its lock free"
    ) {
      val config = TestPostgres.freshDatabase("machine_other_version")
      engine(config).close()
      val refused = Vector(
        tried(config, version = "other"),
        tried(config, build = Build.Known("other", dirty = false)),
        tried(config, build = Build.Known("test", dirty = true)),
        tried(config, build = Build.Unknown)
      ).map {
        case Left(ExecutorRefused.OtherVersion(started, v, b)) =>
          Some((started.epoch, started.build, v, b))
        case _ => None
      }
      val free = MachineLock.take(config, Laptop) match {
        case Left(_) => false
        case Right(lock) => lock.close(); true
      }
      (refused, free) ==> (
        (
          Vector(
            Some(("test", Clean, "other", Clean)),
            Some(("test", Clean, "test", Build.Known("other", dirty = false))),
            Some(("test", Clean, "test", Build.Known("test", dirty = true))),
            Some(("test", Clean, "test", Build.Unknown))
          ),
          true
        )
      )
    }

    test(
      "an executor declaring other compartments than the database runs under is refused, writing none"
    ) {
      val config = TestPostgres.freshDatabase("machine_other_compartments")
      engine(config, declaring("trial")).close()
      val before = count(config, "grit.compartments")
      val dropped = tried(config, visibility = declaring())
      val added = tried(config, visibility = declaring("trial", "extra"))
      (dropped, added, count(config, "grit.compartments")) ==> (
        (
          Left(
            ExecutorRefused
              .OtherCompartments(declaring("trial").compartments, declaring().compartments)
          ),
          Left(
            ExecutorRefused.OtherCompartments(
              declaring("trial").compartments,
              declaring("trial", "extra").compartments
            )
          ),
          before
        )
      )
    }

    test(
      "an executor whose lock connection is terminated stops by losing its lock, leaving its running turn pending"
    ) {
      val config = TestPostgres.freshDatabase("machine_lock_lost")
      val e = engine(config)
      val blocking = child(config, "--block-in-step")
      try {
        val turn = ingested(e.inbox, PinnedWork, "blocked")
        val running = eventually(60.seconds)(status(config, turn).exists(_._3.contains("laptop")))
        terminateLock(config)
        (running, exited(blocking, 60.seconds), status(config, turn)) ==> (
          (true, Some(MachineChild.LockLost), Some(("turns-laptop", "PENDING", Some("laptop"))))
        )
      } finally {
        blocking.destroyForcibly()
        e.close()
      }
    }

    test("an executor stops when the engine starts again after it opened") {
      val config = TestPostgres.freshDatabase("machine_new_engine")
      val first = engine(config)
      val laptop = child(config)
      try {
        val turn = ingested(first.inbox, PinnedWork, "before")
        val ran = eventually(60.seconds)(status(config, turn).exists(_._2 == "SUCCESS"))
        first.close()
        val second = engine(config)
        try (ran, exited(laptop, 30.seconds)) ==> (true, Some(MachineChild.NewEngine))
        finally second.close()
      } finally laptop.destroyForcibly()
    }
  }
}
