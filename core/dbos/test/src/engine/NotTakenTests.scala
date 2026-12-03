package grit.dbos.engine

import java.time.Instant

import grit.core.edge.Holder

import utest.*

/** What a process refused the engine lock tells a person. */
object NotTakenTests extends TestSuite {

  val tests = Tests {
    test("a refusal names the holder's pid and machine, and how long ago it last beat") {
      val holder = Holder(
        "cave",
        41233,
        "2026-09-27",
        Instant.parse("2026-09-27T14:02:11Z"),
        Instant.parse("2026-09-27T14:05:00Z")
      )
      val said = NotTaken.Held(holder).message(Instant.parse("2026-09-27T14:05:04Z"))
      assert(
        said.startsWith("grit is already running on this database: pid 41233 on cave, started ")
      )
      assert(
        said.endsWith(
          ", last heartbeat 4s ago. Quit it, or set GRIT_DATABASE_URL to another database."
        )
      )
    }

    test("a holder that has not written its row is still a refusal, without a name") {
      NotTaken.HeldUnnamed.message(Instant.EPOCH) ==>
        "grit is already running on this database (it has not said where yet)."
    }

    test("a refusal logged while waiting for the lock names its holder and gives no advice") {
      val holder = Holder(
        "cave",
        41233,
        "2026-09-27",
        Instant.parse("2026-09-27T14:02:11Z"),
        Instant.parse("2026-09-27T14:05:00Z")
      )
      val logged = NotTaken.Held(holder).logged(Instant.parse("2026-09-27T14:05:04Z"))
      assert(logged.startsWith("held by pid 41233 on cave, started "))
      assert(logged.endsWith(", last heartbeat 4s ago"))
      NotTaken.HeldUnnamed.logged(Instant.EPOCH) ==> "held by a process that has not said where yet"
      NotTaken.Unreachable("refused").logged(Instant.EPOCH) ==>
        "the database cannot be reached: refused"
    }

    test("a refusal names its holder only when a row names one") {
      val holder = Holder(
        "cave",
        41233,
        "2026-09-27",
        Instant.parse("2026-09-27T14:02:11Z"),
        Instant.parse("2026-09-27T14:05:00Z")
      )
      (
        NotTaken.Held(holder).named,
        NotTaken.HeldUnnamed.named,
        NotTaken.Unreachable("refused").named
      ) ==>
        (Some(holder), None, None)
    }
  }
}
