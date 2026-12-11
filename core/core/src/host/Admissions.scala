package grit.core.host

import scala.concurrent.duration.*

/** A share of a machine's capacities, held until it is closed or its process ends. */
trait Admission extends caps.SharedCapability {

  /** What is held: the request asked, cut to what the machine allows ([[Allocatable.cut]]). */
  def request: ResourceRequest

  /** The held CPU in whole cores, rounded up, at least 1: what a held command may use. */
  final def cores: Long = ((request.amount.millicores + 999) / 1000).max(1)

  /** Frees what it holds; closing again does nothing. */
  def close(): Unit
}

/** A machine's capacities, shared by every process on it that opens the same place. */
trait Admissions extends caps.SharedCapability {

  /** `request`, cut to what the machine allows ([[Allocatable.cut]]), held for `holder` once it
    * fits beside what is held ([[Allocatable.fits]]), admitted strictly in arrival order across
    * the machine, waiting at most `within`.
    */
  def admit(
      request: ResourceRequest,
      holder: CapacityHolder,
      within: FiniteDuration
  ): Either[NotAdmitted, Admission^]

  /** `body`, run while `request` is held, admitted as [[admit]] admits it and closed when `body`
    * returns or throws.
    */
  final def admitted[A](request: ResourceRequest, holder: CapacityHolder, within: FiniteDuration)(
      body: Admission^ => A
  ): Either[NotAdmitted, A] =
    admit(request, holder, within) match {
      case Right(admission) =>
        try Right(body(admission))
        finally admission.close()
      case Left(refused) => Left(refused)
    }

  /** What the machine allows, holds and has waiting; why not, as `Unavailable` would say. */
  def standing: Either[String, CapacityStanding]
}

object Admissions {

  /** 30 minutes. */
  val Within: FiniteDuration = 30.minutes

  /** The explicit opt-out: every request admitted at once, nothing held, no standing. */
  def unbounded: Admissions^ = new Admissions {
    def admit(
        request: ResourceRequest,
        holder: CapacityHolder,
        within: FiniteDuration
    ): Either[NotAdmitted, Admission^] = {
      val asked = request
      Right(new Admission {
        val request: ResourceRequest = asked
        def close(): Unit = ()
      })
    }

    def standing: Either[String, CapacityStanding] = Left("this machine's capacity is not bounded")
  }
}
