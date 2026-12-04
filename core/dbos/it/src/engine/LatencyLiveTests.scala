package grit.dbos.engine

import scala.annotation.unused

import grit.core.durable.Durable
import grit.core.id.{SourceId, WorkflowId}
import grit.core.identity.Account
import grit.core.message.Message
import grit.core.store.Origin
import grit.dbos.sql.TestPostgres

import utest.*

/** How long an engine leaves work idle between its steps, against a real Postgres: DBOS's own
  * waits are a second each (a queue's poll, a result's poll, its listener's stop), which a
  * person waits through on every turn and every restart.
  */
object LatencyLiveTests extends TestSuite {

  private def body(id: WorkflowId)(using @unused d: Durable^): String = WorkflowId.value(id)

  private def millisOf(work: => Unit): Long = {
    val start = System.nanoTime()
    work
    (System.nanoTime() - start) / 1000000
  }

  private def launched(engine: Engine^): Unit =
    engine.launch(body, body, body, body, body, LiveEngine.Unplaced, Vector.empty)

  val tests = Tests {
    test("a turn that does nothing is dequeued and awaited within 800 ms of its start") {
      val engine = LiveEngine.open(TestPostgres.freshDatabase("latency_turn"), "test")
      try {
        launched(engine)
        // The first turn also waits for the queues to be read after launch; the second is
        // the steady state.
        val took = Vector("first", "second").map { source =>
          val turn = engine.inbox
            .ingest(
              Origin.Slack("T1", "C1", source),
              SourceId(source),
              Message.User(source),
              Account.Local,
              None
            )
            .fold(e => sys.error(s"$e"), identity)
          millisOf {
            engine.inbox.startTurn(turn).fold(e => sys.error(s"$e"), identity)
            val _ = engine.awaitTurn(turn)
          }
        }
        assert(took.last < 800)
      } finally engine.close()
    }

    test("three idle engines close in under a second in all") {
      val closes = (1 to 3).map { i =>
        val engine = LiveEngine.open(TestPostgres.freshDatabase(s"latency_close_$i"), "test")
        try launched(engine)
        catch { case e: Throwable => engine.close(); throw e }
        millisOf(engine.close())
      }
      assert(closes.sum < 1000)
    }
  }
}
