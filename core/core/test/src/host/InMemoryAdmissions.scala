package grit.core.host

import java.time.Instant
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*

/** [[Admissions]] for tests, keeping [[AdmissionsContract]] within one JVM: holds and waiters
  * kept in memory, every holder named.
  */
final class InMemoryAdmissions(allocatable: Allocatable) extends Admissions {

  import InMemoryAdmissions.Kept

  /** Replaced whole, under its own lock alone. */
  private val lock = new AtomicReference(Kept(0, Vector.empty, Vector.empty))

  def admit(
      request: ResourceRequest,
      holder: CapacityHolder,
      within: FiniteDuration
  ): Either[NotAdmitted, Admission^] =
    if (allocatable.neverFits(request)) Left(NotAdmitted.NeverFits(request, allocatable))
    else
      lock.synchronized {
        val id = lock.get.next
        val hold = CapacityStanding.Hold(Some(holder), request, Instant.now())
        lock.set(lock.get.copy(next = id + 1, waiting = lock.get.waiting :+ (id -> hold)))
        val started = System.nanoTime()
        def left: Long = within.toMillis - (System.nanoTime() - started) / 1000000
        def admissible: Boolean =
          lock.get.waiting.headOption.exists(_._1 == id) &&
            allocatable.fits(request, lock.get.held.map(_._2.request))
        var waiting = !admissible
        var interrupted = false
        while (waiting) {
          // Read once: `wait(0)` would wait for ever.
          val l = left
          if (l > 0) {
            try {
              lock.wait(l)
              waiting = !admissible
            } catch {
              case _: InterruptedException =>
                Thread.currentThread().interrupt()
                interrupted = true
                waiting = false
            }
          } else waiting = false
        }
        val admitted = !interrupted && admissible
        val gone = lock.get.copy(waiting = lock.get.waiting.filterNot(_._1 == id))
        lock.set(if (admitted) gone.copy(held = gone.held :+ (id -> hold)) else gone)
        lock.notifyAll()
        if (admitted)
          Right(new Admission {
            def close(): Unit = lock.synchronized {
              lock.set(lock.get.copy(held = lock.get.held.filterNot(_._1 == id)))
              lock.notifyAll()
            }
          })
        else if (interrupted)
          Left(NotAdmitted.Unavailable("interrupted while waiting to be admitted"))
        else {
          val waited = (System.nanoTime() - started).nanos
          Left(NotAdmitted.NoRoom(request, waited, now.totals))
        }
      }

  def standing: Either[String, CapacityStanding] = Right(lock.synchronized(now))

  private def now: CapacityStanding =
    CapacityStanding(allocatable, lock.get.held.map(_._2), lock.get.waiting.map(_._2))
}

object InMemoryAdmissions {

  /** The next arrival's number, and each hold and waiter by its arrival, in arrival order. */
  private final case class Kept(
      next: Long,
      held: Vector[(Long, CapacityStanding.Hold)],
      waiting: Vector[(Long, CapacityStanding.Hold)]
  )
}
