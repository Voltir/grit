package grit.host.git

import grit.core.host.{RemoteRepository, RemoteRepositoryContract}
import grit.host.git.GitFixture.{FakeRemoteRepository, git, inRepository}

/** [[RemoteRepositoryContract]] over the fixture's [[FakeRemoteRepository]] of a real bare
  * origin, so the fake the branch's tests run against keeps what `GitHubRepository` keeps.
  */
object FakeRemoteRepositoryTests extends RemoteRepositoryContract {

  protected def fresh[A](body: Held^ => A): A = inRepository { repo =>
    val fake = new FakeRemoteRepository(repo.origin.toString)
    body(new Held {
      val repository: RemoteRepository^ = fake
      def pushed(branch: String, ahead: Boolean): Unit = {
        val tip =
          if (!ahead) "main"
          else
            git(
              repo,
              repo.source,
              "-c",
              "user.name=grit",
              "-c",
              "user.email=grit@example.invalid",
              "commit-tree",
              "main^{tree}",
              "-p",
              "main",
              "-m",
              s"on $branch"
            ).output.text.trim
        val _ = git(repo, repo.source, "push", "--quiet", "origin", s"$tip:refs/heads/$branch")
      }
      def close(branch: String, head: String): Unit = fake.close(branch, head)
      def merge(branch: String, head: String): Unit = fake.merge(branch, head)
      def opened: Int = fake.opens.size
    })
  }
}
