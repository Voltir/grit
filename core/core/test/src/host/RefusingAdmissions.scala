package grit.core.host

import scala.concurrent.duration.FiniteDuration

/** [[Admissions]] refusing every request `refusal`, its standing `standing`. */
final class RefusingAdmissions(refusal: NotAdmitted, val standing: Either[String, CapacityStanding])
    extends Admissions {
  def admit(
      request: ResourceRequest,
      holder: CapacityHolder,
      within: FiniteDuration
  ): Either[NotAdmitted, Admission^] = Left(refusal)
}

object RefusingAdmissions {

  /** Every request `Unavailable` for `why`, and the standing unreadable for it. */
  def unavailable(why: String): RefusingAdmissions =
    new RefusingAdmissions(NotAdmitted.Unavailable(why), Left(why))
}
