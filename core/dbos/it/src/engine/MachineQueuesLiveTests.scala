package grit.dbos.engine

import java.time.Instant

import scala.concurrent.duration.*
import scala.util.Using

import grit.core.clock.Clock
import grit.core.durable.Durable
import grit.core.host.{MachineName, Machines}
import grit.core.id.{SourceId, TurnRef, TurnSeq, WorkflowId}
import grit.core.identity.Account
import grit.core.inbox.Inbox
import grit.core.message.Message
import grit.core.period.{LifecycleSettings, Probability, Windows}
import grit.core.place.{Directory, Repository, Weight, WorkName}
import grit.core.store.{Origin, Tx}
import grit.core.visibility.Visibility
import grit.dbos.sql.{DbConfig, LiveDb, SqlLifecycleStore, TestPostgres}
import grit.dbos.workflow.Turns

import dev.dbos.transact.DBOSClient
import dev.dbos.transact.workflow.QueueName
import org.postgresql.ds.PGSimpleDataSource
import utest.*

/** Each conversation's workflows on the queue of the machine holding its repository (ADR 0070),
  * against a real Postgres under a launched engine that listens to its own queue alone.
  */
object MachineQueuesLiveTests extends TestSuite {

  private def ok[A](e: Either[String, A]): A = e.fold(sys.error, identity)

  private val gritRepo = ok(Repository.of("grit"))
  private val laptop = ok(MachineName.of("laptop"))

  /** grit on the laptop, three runs at once there; everything else on the engine's, `local`. */
  private val pinned: Machines =
    ok(Machines.of(MachineName.Local, Vector(gritRepo -> laptop), Map(laptop -> 3)))

  private val work = Origin.Work(gritRepo, ok(WorkName.of("w1")))

  private val nothing = (id: WorkflowId) => (_: Durable^) ?=> WorkflowId.value(id)

  private def launched(engine: Engine^): Unit =
    engine.launch(nothing, nothing, nothing, nothing, nothing, LiveEngine.Unplaced, Vector.empty)

  private def ingested(inbox: Inbox, origin: Origin, text: String): TurnRef =
    inbox
      .ingest(origin, SourceId(text), Message.User(text), Account.Local, None)
      .flatMap(t => inbox.startTurn(t).map(_ => t))
      .fold(e => sys.error(s"inbox: $e"), identity)

  /** The workflow `id`'s queue, status and executor, as DBOS records them. */
  private def queued(config: DbConfig, id: WorkflowId): Option[(String, String, Option[String])] =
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

  /** The concurrency DBOS stores for the queue `name`; `None` for none. */
  private def concurrency(config: DbConfig, name: String): Option[Int] =
    LiveDb
      .transaction(config) { (tx: Tx^) ?=>
        val conn: java.sql.Connection^{tx} = Tx.connection(tx)
        Using.resource(
          conn.prepareStatement("SELECT concurrency FROM dbos.queues WHERE name = ?")
        ) { ps =>
          ps.setString(1, name)
          Using.resource(ps.executeQuery()) { rs =>
            Right(Option.when(rs.next())(rs.getInt(1)).filter(_ => !rs.wasNull()))
          }
        }
      }
      .fold(e => sys.error(s"$e"), identity)

  val tests = Tests {
    test("a run of work in a repository held on another machine waits on that machine's queue") {
      val config = TestPostgres.freshDatabase("machine_pinned")
      val engine = LiveEngine.open(config, "test", machines = pinned)
      try {
        launched(engine)
        val turn = ingested(engine.inbox, work, "pinned")
        Thread.sleep(5000)
        queued(config, turn.workflowId) ==> Some(("turns-laptop", "ENQUEUED", None))
      } finally engine.close()
    }

    test("a terminal session's turn runs on the engine's queue, by the engine's executor") {
      val config = TestPostgres.freshDatabase("machine_local")
      val engine = LiveEngine.open(config, "test", machines = pinned)
      try {
        launched(engine)
        val tui = Origin.Tui(ok(Directory.of("/home/a/repo")), "s1")
        val turn = ingested(engine.inbox, tui, "local")
        engine.awaitTurn(turn) ==> WorkflowId.value(turn.workflowId)
        queued(config, turn.workflowId) ==> Some(("turns", "SUCCESS", Some("local")))
      } finally engine.close()
    }

    test(
      "a pinned conversation's settle and close, enqueued by the sweep, go on its machine's queue"
    ) {
      val config = TestPostgres.freshDatabase("machine_sweep")
      val engine = LiveEngine.open(config, "test", machines = pinned)
      try {
        launched(engine)
        // Ten minutes idle, a minute to settle, resolved at 0.8: asked at 90 s, closed past ten
        // minutes.
        val settled = Probability.of(0.8).getOrElse(sys.error("0.8"))
        val settings = Windows
          .of(10.minutes, 1.day, 1.day)
          .flatMap(LifecycleSettings.of(_, 4096, 1.minute, settled, 3, Weight.Default))
          .getOrElse(sys.error("settings"))
        LiveDb.transaction(config)(new SqlLifecycleStore().set(settings))
        val _ = engine.inbox
          .ingest(work, SourceId("swept"), Message.User("swept"), Account.Local, None)
          .fold(e => sys.error(s"inbox: $e"), identity)
        val asked = engine.sweep(Instant.now().plusSeconds(90)).map(_.asked.map(_.workflowId))
        val closed =
          engine.sweep(Instant.now().plusSeconds(11 * 60)).map(_.enqueued.map(_.workflowId))
        (asked.map(_.size), closed.map(_.size)) ==> (Right(1), Right(1))
        (asked.toSeq.flatten ++ closed.toSeq.flatten).map(queued(config, _).map(_._1)) ==>
          Vector(Some("turns-laptop"), Some("turns-laptop"))
      } finally engine.close()
    }

    test(
      "a link attached under the engine's machines enqueues a pinned turn on its machine's queue"
    ) {
      val config = TestPostgres.freshDatabase("machine_attached")
      val engine = LiveEngine.open(config, "test", machines = pinned)
      try {
        launched(engine)
        val link = Link.attach(
          config,
          "test",
          LiveEngine.Identity,
          LiveEngine.Uncapped,
          Visibility.Shipped,
          pinned,
          Clock.system()
        )
        try {
          val turn = ingested(link.inbox, work, "attached")
          queued(config, turn.workflowId).map(_._1) ==> Some("turns-laptop")
        } finally link.close()
      } finally engine.close()
    }

    test("a machine's queue is stored at its run limit, the engine's with none") {
      val config = TestPostgres.freshDatabase("machine_limit")
      val engine = LiveEngine.open(config, "test", machines = pinned)
      try {
        launched(engine)
        (concurrency(config, "turns-laptop"), concurrency(config, "turns")) ==> (Some(3), None)
      } finally engine.close()
    }

    test("live work on a turns queue no machine declared is stranded, and is not once declared") {
      val config = TestPostgres.freshDatabase("machine_stranded")
      val gone = ok(MachineName.of("gone"))
      val before = LiveEngine.open(config, "test", machines = pinned)
      val turn =
        try {
          launched(before)
          val t = TurnRef(LiveDb.conversation(config, work).id, TurnSeq.First)
          val ds = new PGSimpleDataSource()
          ds.setURL(config.jdbcUrl)
          ds.setUser(config.user)
          ds.setPassword(config.password)
          Using.resource(new DBOSClient(ds)) { client =>
            val _ = client.enqueueWorkflow[String, Exception](
              Turns.enqueueOptions(t, QueueName.of("turns-gone")),
              // As the inbox's: the array is empty and DBOS only reads it.
              caps.unsafe.unsafeAssumePure(Array.empty[AnyRef])
            )
          }
          before.stranded() ==> Right(Vector(Stranded("turns-gone", 1)))
          t
        } finally before.close()
      val declared = ok(Machines.of(MachineName.Local, Vector(gritRepo -> gone), Map(gone -> 1)))
      val after = LiveEngine.open(config, "test", machines = declared)
      try {
        launched(after)
        (after.stranded(), queued(config, turn.workflowId).map(_._1)) ==>
          (Right(Vector.empty), Some("turns-gone"))
      } finally after.close()
    }
  }
}
