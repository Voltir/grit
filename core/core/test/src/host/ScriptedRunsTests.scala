package grit.core.host

import java.time.Instant

import scala.concurrent.duration.*

/** The runs contract, kept by the scripted runs. */
object ScriptedRunsTests extends RunsContract {

  private def argv(program: String): Argv =
    Argv.of(program).getOrElse(throw new IllegalArgumentException(program))

  private def right[A](got: Either[String, A]): A =
    got.fold(e => throw new java.lang.AssertionError(e), identity)

  protected val quick: Argv = argv("quick")
  protected val slow: Argv = argv("slow")
  protected val later: Argv = argv("later")
  protected val flood: Argv = argv("flood")
  protected val missing: Argv = argv("missing")

  private val waiting = argv("waiting")

  private val request =
    ResourceRequest(right(CapacityName.of("build")), right(Amount.of("1Gi", "500m")))

  /** A machine of 4Gi and 4 cores holding `request` once, for the test. */
  private val holding = CapacityStanding(
    right(Allocatable.of(right(Amount.of("4Gi", "4")), Map.empty)),
    Vector(CapacityStanding.Hold(None, request, Instant.EPOCH)),
    Vector()
  ).totals

  private val scripts = Map(
    quick -> ScriptedRuns.Script("hi\n", "", Some(Duration.Zero), 3),
    slow -> ScriptedRuns.Script("started\n", "", None, 0),
    later -> ScriptedRuns.Script("", "done\n", Some(300.millis), 0),
    flood -> ScriptedRuns.Script("", "", Some(Duration.Zero), 0, flood = true),
    waiting -> ScriptedRuns.Script(
      "",
      "second\n",
      Some(Duration.Zero),
      0,
      queued = Some(ScriptedRuns.Queued(request, holding, None))
    )
  )

  protected def reading[A](body: (Runs^, RelPath => Option[String]) => A): A = {
    val runs = new ScriptedRuns(scripts)
    body(runs, runs.written)
  }

  protected def queued[A](body: Queue^ => A): A = {
    val scripted = new ScriptedRuns(scripts)
    body(new Queue {
      val runs: Runs^ = scripted
      def waiting: Argv = ScriptedRunsTests.waiting
      def request: ResourceRequest = ScriptedRunsTests.request
      def bound: FiniteDuration = Admissions.Within
      def release(): Unit = scripted.release()
    })
  }
}
