package grit.kit.run

import java.time.Instant

import scala.concurrent.duration.*

import grit.core.host.*
import grit.core.store.{Acceptance, TestWentOn, WentOn}

import utest.*

/** [[Checks.accepted]] over [[ScriptedRuns]], read by their own clock. */
object ChecksTests extends TestSuite {

  private def right[A](got: Either[String, A]): A =
    got.fold(e => throw new java.lang.AssertionError(e), identity)

  private val check = right(Argv.of("scripts/check", "grit.kit"))
  private val named = TestWentOn.command("scripts/check grit.kit")

  private val build = right(CapacityName.of("build"))
  private val request = ResourceRequest(build, right(Amount.of("4Gi", "2")))

  /** A machine of 8Gi and 4 cores which another run holds 6Gi and 2 of. */
  private val crowded = CapacityStanding(
    right(Allocatable.of(right(Amount.of("8Gi", "4")), Map.empty)),
    Vector(
      CapacityStanding.Hold(
        None,
        ResourceRequest(build, right(Amount.of("6Gi", "2"))),
        Instant.EPOCH
      )
    ),
    Vector()
  ).totals

  /** `check` admitted `after` it starts (never, when `None`), then lasting `lasts`. */
  private def scripted(after: Option[FiniteDuration], lasts: FiniteDuration): ScriptedRuns =
    new ScriptedRuns(
      Map(
        check -> ScriptedRuns.Script(
          "checking\n",
          "passed\n",
          Some(lasts),
          0,
          queued = Some(ScriptedRuns.Queued(request, crowded, after))
        )
      )
    )

  val tests = Tests {
    test(
      "a check still waiting at within is Unrun naming its request; one admitted late still ends by within"
    ) {
      val within = 7.minutes + 30.seconds
      val waiting = scripted(None, 1.minute)
      val late = scripted(Some(4.minutes), 10.minutes)
      (
        Checks.accepted(waiting, check, named, within, waiting.clock),
        waiting.clock.millis().millis,
        Checks.accepted(late, check, named, within, late.clock),
        late.clock.millis().millis
      ) ==> (
        Acceptance.Unrun(
          "4Gi 2 did not fit in `build` within 7m30s: 6Gi 2 of the total 8Gi 4 held, 0 waiting."
        ),
        within,
        Acceptance.Failed(WentOn.failed(named, None, "checking\n")),
        within
      )
    }
  }
}
