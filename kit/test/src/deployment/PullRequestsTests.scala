package grit.kit.deployment

import grit.core.clock.Clock
import grit.core.host.RemoteRepository
import grit.core.place.{Namespace, Place}
import grit.core.secret.{Secret, Variable}

import utest.*

/** [[PullRequests]]: which runs each case lets push. */
object PullRequestsTests extends TestSuite {

  private val remote: RemoteRepository.Declared =
    new RemoteRepository.Declared(
      "acme/app",
      Place.under(Namespace.Service, Vector("github", "acme", "app")),
      Variable("GRIT_REMOTE_REPOSITORY_TOKEN")
    ) {
      def open(secret: Secret, clock: Clock^): Either[String, RemoteRepository^] =
        Left("never opened here")
    }

  val tests = Tests {
    test(
      "grit work's runs push under either case naming a remote; served runs only under FromEveryRun"
    ) {
      Vector(
        PullRequests.Off,
        PullRequests.FromWorkCommand(remote),
        PullRequests.FromEveryRun(remote)
      ).map(p => (p.forWorkCommand.map(_.named), p.forServed.map(_.named))) ==> Vector(
        (None, None),
        (Some("acme/app"), None),
        (Some("acme/app"), Some("acme/app"))
      )
    }
  }
}
