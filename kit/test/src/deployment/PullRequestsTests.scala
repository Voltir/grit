package grit.kit.deployment

import grit.core.host.RemoteRepository
import grit.host.git.GitFixture

import utest.*

/** [[PullRequests]]: which runs each case lets push. */
object PullRequestsTests extends TestSuite {

  private val remote: RemoteRepository.Declared =
    GitFixture.declared(new GitFixture.FakeRemoteRepository("/nowhere/origin.git"))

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
