package grit.core.host

import java.time.Instant

import scala.concurrent.duration.*

import grit.core.place.Place
import grit.std.either.Proven

import utest.*

/** [[CapacityStanding]]: whose holds each view names, and the text made from it. */
object CapacityStandingTests extends TestSuite {

  private def amount(memory: String, cpu: String): Amount = Proven.right(Amount.of(memory, cpu))

  private def ask(capacity: String, memory: String, cpu: String): ResourceRequest =
    ResourceRequest(Proven.right(CapacityName.of(capacity)), amount(memory, cpu))

  private def place(text: String): Place = Proven.right(Place.read(text))

  private val now = Instant.parse("2026-12-08T12:00:00Z")

  private val here = place("fs:/work/a")

  private val compile = CapacityHolder.of("./mill __.compile", here)
  private val below = CapacityHolder.of("scripts/check", place("fs:/work/a/b"))
  private val elsewhere = CapacityHolder.of("./mill __.test", place("fs:/work/c"))

  private val standing = CapacityStanding(
    Proven.right(
      Allocatable.of(
        amount("12Gi", "8"),
        Map(Proven.right(CapacityName.of("build")) -> amount("8Gi", "4"))
      )
    ),
    held = Vector(
      CapacityStanding.Hold(Some(compile), ask("build", "4Gi", "2"), now.minusSeconds(180)),
      CapacityStanding.Hold(None, ask("build", "2Gi", "1"), now.minusSeconds(10)),
      CapacityStanding.Hold(Some(below), ask("test", "1Gi", "1"), now.minusSeconds(3900))
    ),
    waiting = Vector(
      CapacityStanding.Hold(Some(elsewhere), ask("build", "8Gi", "4"), now.minusSeconds(60))
    )
  )

  val tests = Tests {
    test("seenFrom names only holders at exactly its place") {
      val seen = standing.seenFrom(here)
      (seen.held.map(_.holder), seen.waiting.map(_.holder)) ==>
        (Vector(Some(compile), None, None), Vector(None))
    }
    test("Seen.written names each holder or another run") {
      standing.seenFrom(here).written(now) ==>
        """Total 12Gi 8: 7Gi 4 held, room for 5Gi 4.
          |`build`, capped at 8Gi 4: 6Gi 3 held, room for 2Gi 1.
          |Held:
          |- `build` 4Gi 2 for 3m, by `./mill __.compile`
          |- `build` 2Gi 1 for 10s, by another run
          |- `test` 1Gi 1 for 1h5m, by another run
          |Waiting for room, in arrival order:
          |- `build` 8Gi 4 for 1m, by another run""".stripMargin
    }
    test("Totals.waiting names no holder") {
      val line = standing.totals.waiting(ask("build", "8Gi", "4"), 90.seconds)
      line ==> "Waiting 1m30s for room for 8Gi 4 in `build`: 6Gi 3 of its cap 8Gi 4 held, " +
        "7Gi 4 of the total 12Gi 8, 1 waiting."
      standing.totals.waiting(ask("serve", "1Gi", "1"), Duration.Zero) ==>
        "Waiting 0s for room for 1Gi 1 in `serve`: 7Gi 4 of the total 12Gi 8 held, 1 waiting."
    }
    test("NotAdmitted's messages name the request and its bound, never a holder") {
      val build = ask("build", "9Gi", "1")
      Vector(
        NotAdmitted.NeverFits(build, standing.allocatable),
        NotAdmitted.NeverFits(ask("serve", "13Gi", "1"), standing.allocatable),
        NotAdmitted.NoRoom(ask("build", "8Gi", "4"), 30.minutes, standing.totals),
        NotAdmitted.Unavailable("`/x` cannot be read")
      ).map(_.message) ==> Vector(
        "There is never room for 9Gi 1 in `build` on this machine: its cap is 8Gi 4.",
        "There is never room for 13Gi 1 in `serve` on this machine: its total is 12Gi 8.",
        "No room for 8Gi 4 in `build` within 30m: 6Gi 3 of its cap 8Gi 4 held, " +
          "7Gi 4 of the total 12Gi 8, 1 waiting.",
        "Room on this machine could not be checked: `/x` cannot be read"
      )
    }
  }
}
