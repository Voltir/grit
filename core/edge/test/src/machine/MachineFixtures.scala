package grit.edge.machine

import scala.concurrent.duration.*

import grit.core.clock.Clock
import grit.core.either.Got.got
import grit.core.host.{
  AbsPath,
  Admissions,
  Allocatable,
  Amount,
  CapacityName,
  MachineName,
  ResourceRequests
}
import grit.edge.http.{Listen, Listener}

/** What the machine listener's suites share: a 4Gi, 4-core machine whose `build` is capped at
  * 2Gi and 2 cores, a checkout's requests, and a listener over loopback.
  */
object MachineFixtures {
  val Token = "t0ken-for-the-machine-tests"
  val build: CapacityName = got(CapacityName.of("build"))
  val allocatable: Allocatable =
    got(Allocatable.of(got(Amount.of("4Gi", "4")), Map(build -> got(Amount.of("2Gi", "2")))))
  val Requests: ResourceRequests =
    got(ResourceRequests.read("build 2Gi 2 ./mill\nbig 64Gi 8 hog\n"))

  /** A [[MachineListener]] on a free loopback port over `admissions`, asked with [[Token]],
    * reading a checkout's requests by `requestsAt` and showing a holder's command as `redact`
    * shows it, beating each `beat`.
    */
  def listening(
      admissions: Admissions^,
      requestsAt: AbsPath -> Either[String, ResourceRequests],
      redact: String -> String = identity,
      beat: FiniteDuration = 50.millis
  ): Listener^ =
    got(
      MachineListener
        .opened(
          got(Listen.parse("127.0.0.1:0")),
          admissions,
          MachineName.Local,
          requestsAt,
          redact,
          Token,
          Clock.system(),
          _ => (),
          beat
        )
        .left
        .map(_.toString)
    )

  /** The command of each of `a`'s holders. */
  def holders(a: Admissions^): Vector[String] =
    got(a.standing).held.flatMap(_.holder).map(_.command)

  /** `p` of `a`'s holders, waited for up to 2 s. */
  def eventually(a: Admissions^)(p: Vector[String] => Boolean): Boolean = {
    val until = System.nanoTime() + 2.seconds.toNanos
    var met = p(holders(a))
    while (!met && System.nanoTime() < until) {
      Thread.sleep(10)
      met = p(holders(a))
    }
    met
  }
}
