package grit.host.checkout

import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import grit.core.clock.{Clock, Fresh}
import grit.core.host.*
import grit.core.place.{Directory, Place}
import grit.host.checkout.LocalRunsFilesTests.{inCheckout, sh}

import utest.*

/** [[LocalRuns]] admitting each command to its checkout's request, over [[InMemoryAdmissions]]
  * and a temporary `.grit/requests`.
  */
object LocalRunsAdmittedTests extends TestSuite {

  private def right[A](got: Either[String, A]): A =
    got.fold(e => throw new java.lang.AssertionError(e), identity)

  private def argv(program: String, args: String*): Argv = right(Argv.of(program, args*))

  private val build = right(CapacityName.of("build"))

  /** A machine of 4Gi and 4 cores, `build` capped at 1Gi and 1. */
  private val allocatable =
    right(Allocatable.of(right(Amount.of("4Gi", "4")), Map(build -> right(Amount.of("1Gi", "1")))))

  /** 1Gi and 500m of `build`: one at a time. */
  private val request = ResourceRequest(build, right(Amount.of("1Gi", "500m")))

  private val here = Place.of(right(Directory.of("/checkout")))

  /** A secret the runs redact, as `GRIT_TEST_TOKEN`. */
  private val secret = "s3cr3t-token-value"

  /** Runs over `root`, whose `sh` takes `request`, `bash` 8Gi and 8 cores (over
    * `build`'s cap), and `printenv` none, admitted to
    * `admissions`, waiting at most `within`.
    */
  private def over(root: Path, admissions: Admissions^, within: FiniteDuration): LocalRuns^ = {
    Files.createDirectories(root.resolve(".grit"))
    Files.writeString(root.resolve(".grit/requests"), "build 1Gi 500m sh\nbuild 8Gi 8 bash\n")
    new LocalRuns(
      root,
      sys.env + ("GRIT_TEST_TOKEN" -> secret),
      Redaction.of(Map("GRIT_TEST_TOKEN" -> secret)),
      Clock.system(),
      Fresh.random(),
      admissions,
      here,
      within,
      LocalRuns.Scratch
    )
  }

  /** `request` held by the test itself. */
  private def holding(admissions: Admissions^): Admission^ =
    admissions.admit(request, CapacityHolder.of("the test", here), 1.second) match {
      case Right(hold) => hold
      case Left(why) => throw new java.lang.AssertionError(why.message)
    }

  private def held(admissions: Admissions^): Vector[String] =
    admissions.standing.toOption.toVector.flatMap(_.held.flatMap(_.holder.map(_.command)))

  private def text(status: RunStatus): String = status match {
    case RunStatus.Ended(exit, output) => s"$exit ${output.text}"
    case other => other.getClass.getSimpleName
  }

  val tests = Tests {
    test(
      "a run made once still waiting at its wait never starts: Unstarted, and it holds nothing"
    ) {
      inCheckout { root =>
        val admissions = new InMemoryAdmissions(allocatable)
        val runs = over(root, admissions, 5.seconds)
        try {
          val hold = holding(admissions)
          val ran = runs.once(sh("echo second"), 10.seconds, 200.millis)
          hold.close()
          (ran, held(admissions)) ==> (Right(RanOnce.Unstarted), Vector.empty)
        } finally runs.close()
      }
    }

    test("past what is free it is queued with an id, and starts when the hold before it ends") {
      inCheckout { root =>
        val admissions = new InMemoryAdmissions(allocatable)
        val runs = over(root, admissions, 5.seconds)
        try {
          val hold = holding(admissions)
          val waiting = runs.start(sh("echo second"), 10.seconds, Duration.Zero)
          hold.close()
          val after = waiting.flatMap(w => runs.tail(w.id, 10.seconds)).map(t => text(t.status))
          (
            waiting.map(_.status match {
              case RunStatus.Queued(r, _, totals) => (r, totals.all)
              case other => other
            }),
            after
          ) ==> (Right((request, request.amount)), Right("0 second\n"))
        } finally runs.close()
      }
    }
    test("the hold ends when it ends, is stopped, or the runs close") {
      inCheckout { root =>
        val admissions = new InMemoryAdmissions(allocatable)
        val runs = over(root, admissions, 5.seconds)
        val ended = runs.start(sh("true"), 10.seconds, 10.seconds).map(_ => held(admissions))
        val stopped = runs.start(sh("exec sleep 30"), 10.seconds, 200.millis).map { s =>
          val during = held(admissions)
          val _ = runs.stop(s.id)
          val _ = runs.tail(s.id, 10.seconds)
          (during.size, held(admissions))
        }
        val closed = runs.start(sh("exec sleep 30"), 10.seconds, 200.millis).map { _ =>
          val during = held(admissions)
          runs.close()
          (during.size, held(admissions))
        }
        (ended, stopped, closed) ==> (
          Right(Vector()),
          Right((1, Vector())),
          Right((1, Vector()))
        )
      }
    }
    test("past within, tail is Unadmitted ResourceLimit and it is forgotten") {
      inCheckout { root =>
        val admissions = new InMemoryAdmissions(allocatable)
        val runs = over(root, admissions, 300.millis)
        try {
          val hold = holding(admissions)
          val id = runs.start(sh("echo never"), 10.seconds, Duration.Zero).map(_.id)
          val past = id.flatMap(runs.tail(_, 10.seconds)).left.map {
            case HostError.Unadmitted(NotAdmitted.ResourceLimit(r, _, _)) => r
            case other => other
          }
          val again = id.flatMap(i => runs.tail(i, Duration.Zero).left.map(_ == HostError.Gone(i)))
          hold.close()
          (past.map(_ => ()), again.map(_ => ())) ==> (Left(request), Left(true))
        } finally runs.close()
      }
    }
    test("over its cap: run cut to it, GRIT_ADMITTED_CPUS the cut's") {
      inCheckout { root =>
        val admissions = new InMemoryAdmissions(allocatable)
        val runs = over(root, admissions, 5.seconds)
        try {
          val got = runs
            .start(argv("bash", "-c", "echo $GRIT_ADMITTED_CPUS"), 10.seconds, 10.seconds)
            .map(s => text(s.status))
          got ==> Right("0 1\n")
        } finally runs.close()
      }
    }
    test(
      "every command sees GRIT_ADMITTED=1; an admitted one GRIT_ADMITTED_CPUS rounded up: 500m is 1"
    ) {
      inCheckout { root =>
        val admissions = new InMemoryAdmissions(allocatable)
        val runs = over(root, admissions, 5.seconds)
        try {
          val admitted = runs
            .start(sh("echo \"$GRIT_ADMITTED $GRIT_ADMITTED_CPUS\""), 10.seconds, 10.seconds)
            .map(s => text(s.status))
          val free = runs
            .start(argv("printenv", "GRIT_ADMITTED"), 10.seconds, 10.seconds)
            .map(s => text(s.status))
          (admitted, free) ==> (Right("0 1 1\n"), Right("0 1\n"))
        } finally runs.close()
      }
    }
    test("the holder's command is redacted") {
      inCheckout { root =>
        val admissions = new InMemoryAdmissions(allocatable)
        val runs = over(root, admissions, 5.seconds)
        try {
          val got = runs
            .start(sh(s"exec sleep 30 # $secret"), 10.seconds, 200.millis)
            .map(_ => held(admissions))
          got ==> Right(Vector("sh -c 'exec sleep 30 # [redacted secret: GRIT_TEST_TOKEN]'"))
        } finally runs.close()
      }
    }
  }
}
