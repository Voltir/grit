package grit.core.host

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*
import scala.util.Try

import grit.core.place.Place
import grit.std.either.Proven

import utest.*

/** The contract every [[Admissions]] keeps, run against [[InMemoryAdmissions]] in core and
  * `LocalAdmissions` in grit.host.
  */
abstract class AdmissionsContract extends TestSuite {

  /** Admissions of their own over `machine`, holding and awaiting nothing. */
  protected def make(machine: Allocatable): Admissions^

  private def amount(memory: String, cpu: String): Amount = Proven.right(Amount.of(memory, cpu))

  private def build(memory: String): ResourceRequest =
    ResourceRequest(Proven.right(CapacityName.of("build")), amount(memory, "1"))

  /** 4Gi and 4 cores in all, with no capacity declared. */
  private val machine: Allocatable = Proven.right(Allocatable.of(amount("4Gi", "4"), Map.empty))

  private val holder = CapacityHolder.of("./mill __.compile", Place.Everywhere)

  /** A wait a request that cannot fit gives up after. */
  private val brief = 150.millis

  /** A wait a request that fits once another closes is admitted within. */
  private val ample = 900.millis

  /** `request` admitted on a thread of its own and closed at once, and that thread. */
  private def waiter(admissions: Admissions^, request: ResourceRequest, within: FiniteDuration) = {
    val got = new AtomicReference[Option[Either[NotAdmitted, Unit]]](None)
    val thread =
      new Thread(() => got.set(Some(admissions.admitted(request, holder, within)(_ => ()))))
    thread.start()
    (got, thread)
  }

  /** `got` closed at once, if admitted. */
  private def closed(got: Either[NotAdmitted, Admission^]): Either[NotAdmitted, Unit] = got match {
    case Right(admission) => Right(admission.close())
    case Left(refused) => Left(refused)
  }

  private def resourceLimit(n: NotAdmitted): Boolean = n match {
    case _: NotAdmitted.ResourceLimit => true
    case _ => false
  }

  /** Waits up to half a second until `admissions` has `n` waiting. */
  private def untilWaiting(admissions: Admissions^, n: Int): Int = {
    def count = admissions.standing.fold(_ => -1, _.waiting.size)
    var tries = 0
    while (count != n && tries < 50) { Thread.sleep(10); tries += 1 }
    count
  }

  val tests = Tests {
    test("the next waits and is admitted when the first closes") {
      val admissions = make(machine)
      val first = admissions.admit(build("3Gi"), holder, brief)
      val (got, thread) = waiter(admissions, build("2Gi"), ample)
      val waiting = untilWaiting(admissions, 1)
      closed(first)
      thread.join(2000)
      (first.isRight, waiting, got.get) ==> (true, 1, Some(Right(())))
    }
    test("arrival order: a small request behind a large one waits") {
      val admissions = make(machine)
      val first = admissions.admit(build("3Gi"), holder, brief)
      val (large, thread) = waiter(admissions, build("3Gi"), ample)
      val waiting = untilWaiting(admissions, 1)
      val small = closed(admissions.admit(build("1Gi"), holder, brief))
      closed(first)
      thread.join(2000)
      (waiting, small.left.map(resourceLimit), large.get) ==>
        (1, Left(true), Some(Right(())))
    }
    test("an interrupted waiter is Unavailable, keeps its interrupt and leaves the queue") {
      val admissions = make(machine)
      val first = admissions.admit(build("3Gi"), holder, brief)
      val got = new AtomicReference[Option[(Either[NotAdmitted, Unit], Boolean)]](None)
      val thread = new Thread(() => {
        val result = admissions.admitted(build("2Gi"), holder, ample)(_ => ())
        got.set(Some((result, Thread.currentThread().isInterrupted)))
      })
      thread.start()
      val waiting = untilWaiting(admissions, 1)
      thread.interrupt()
      thread.join(2000)
      val later = closed(admissions.admit(build("1Gi"), holder, brief))
      val _ = closed(first)
      (waiting, got.get, later) ==> (
        1,
        Some((Left(NotAdmitted.Unavailable("interrupted while waiting to be admitted")), true)),
        Right(())
      )
    }
    test("one larger than the machine is admitted cut to it, its admission carrying the cut") {
      val admissions = make(machine)
      val asked = ResourceRequest(build("5Gi").capacity, amount("5Gi", "8"))
      val got = admissions.admit(asked, holder, brief) match {
        case Right(admission) =>
          val held = (admission.request, admission.cores)
          admission.close()
          Right(held)
        case Left(refused) => Left(refused)
      }
      got ==> Right((ResourceRequest(asked.capacity, amount("4Gi", "4")), 4L))
    }
    test("past within, ResourceLimit with its totals") {
      val admissions = make(machine)
      val first = admissions.admit(build("3Gi"), holder, brief)
      val got = closed(admissions.admit(build("2Gi"), holder, brief))
      closed(first)
      got match {
        case Left(NotAdmitted.ResourceLimit(request, waited, totals)) =>
          (request, waited >= brief, totals.held, totals.all, totals.waiting) ==>
            (
              build("2Gi"),
              true,
              Map(build("3Gi").capacity -> amount("3Gi", "1")),
              amount("3Gi", "1"),
              0
            )
        case other => other ==> Left("ResourceLimit")
      }
    }
    test("admitted closes when its body throws") {
      val admissions = make(machine)
      val thrown = Try(admissions.admitted(build("3Gi"), holder, brief)(_ => sys.error("body")))
      val again = closed(admissions.admit(build("3Gi"), holder, brief))
      (thrown.isFailure, again) ==> (true, Right(()))
    }
    test("closing twice frees once") {
      val admissions = make(machine)
      val first = admissions.admit(build("3Gi"), holder, brief)
      closed(first)
      val second = admissions.admit(build("3Gi"), holder, brief)
      closed(first)
      val third = closed(admissions.admit(build("3Gi"), holder, brief))
      closed(second)
      (first.isRight, second.isRight, third.left.map(resourceLimit)) ==>
        (true, true, Left(true))
    }
  }
}
