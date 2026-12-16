package grit.app.main

import grit.core.host.Argv
import grit.core.place.{Namespace, Place, Repository}
import grit.core.secret.Variable
import grit.kit.deployment.{Offered, PullRequests, RepositoryWork}

import utest.*

/** How the reference deployment works in the repositories its environment holds clones of. */
object WorksTests extends TestSuite {
  private def repository(name: String): Repository =
    Repository.of(name).fold(why => throw new java.lang.AssertionError(why), identity)

  private val compile = Argv.of("./mill", "compile").toOption

  val tests = Tests {
    test(
      "each repository GRIT_REPOSITORIES declares a clone of is worked in, compiled and read as the deployment says, its directory unchecked"
    ) {
      def of(declared: String) =
        Deploying.works(
          Map("GRIT_REPOSITORIES" -> declared, "GRIT_COPIES" -> "/c"),
          compile,
          Some(Offered.ReferenceSources)
        )
      (Deploying.works(Map.empty, None, None), of("app=/nowhere/app,grit=/nowhere/grit")) ==> (
        Right(Vector.empty),
        Right(
          Vector("app", "grit").map(name =>
            RepositoryWork(repository(name), compile, Some(Offered.ReferenceSources))
          )
        )
      )
    }
    test(
      "a clone carries the GitHub repository GRIT_REMOTE_REPOSITORIES names for it, its token in GRIT_REMOTE_REPOSITORY_TOKEN; one it does not name carries none"
    ) {
      val made = Deploying.works(
        Map(
          "GRIT_REPOSITORIES" -> "app=/nowhere/app,site=/nowhere/site",
          "GRIT_REMOTE_REPOSITORIES" -> "app=acme/app",
          "GRIT_COPIES" -> "/c"
        ),
        None,
        None
      )
      made.map(
        _.map(c =>
          c.repository.name -> (c.pullRequests match {
            case PullRequests.FromWorkCommand(r) => Some((r.named, r.place, r.token))
            case _ => None
          })
        )
      ) ==>
        Right(
          Vector(
            "app" -> Some(
              (
                "acme/app",
                Place.under(Namespace.Service, Vector("github", "acme", "app")),
                Variable("GRIT_REMOTE_REPOSITORY_TOKEN")
              )
            ),
            "site" -> None
          )
        )
    }
    test(
      "a remote that is not owner/repo is refused naming GRIT_REMOTE_REPOSITORIES"
    ) {
      Deploying.works(
        Map(
          "GRIT_REPOSITORIES" -> "app=/nowhere/app",
          "GRIT_REMOTE_REPOSITORIES" -> "app=acme",
          "GRIT_COPIES" -> "/c"
        ),
        None,
        None
      ) ==> Left("GRIT_REMOTE_REPOSITORIES: a repository is {owner}/{name}, not 'acme'")
    }
  }
}
