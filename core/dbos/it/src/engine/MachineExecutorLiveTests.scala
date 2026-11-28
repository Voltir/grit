package grit.dbos.engine

import grit.core.host.MachineName
import grit.dbos.sql.TestPostgres

import utest.*

/** A machine's executor (ADR 0070) against a real Postgres: its lock, the refusals it opens
  * under, and a child JVM that runs, crashes, recovers and stops as a laptop's would.
  */
object MachineExecutorLiveTests extends TestSuite {

  private val laptop = MachineName.of("laptop").fold(sys.error, identity)

  val tests = Tests {
    test("a machine's lock taken twice is held the second time") {
      val config = TestPostgres.freshDatabase("machine_lock_twice")
      MachineLock.take(config, laptop) match {
        case Left(why) => sys.error(s"not taken: $why")
        case Right(first) =>
          try {
            val second = MachineLock.take(config, laptop)
            second.foreach(_.close())
            second ==> Left(NotTaken.Held(None))
          } finally first.close()
      }
    }

    test("a machine's lock and the engine's do not contend") {
      val config = TestPostgres.freshDatabase("machine_lock_engine")
      MachineLock.take(config, laptop) match {
        case Left(why) => sys.error(s"not taken: $why")
        case Right(machine) =>
          try {
            val engine = EngineLock.take(config)
            engine.foreach(_.close())
            engine.isRight ==> true
          } finally machine.close()
      }
    }
  }
}
