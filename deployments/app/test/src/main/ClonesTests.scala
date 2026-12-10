package grit.app.main

import java.nio.file.{Files, Path}

import grit.core.host.Argv
import grit.core.place.{Namespace, Place, Repository}
import grit.core.secret.Variable
import grit.kit.deployment.{Offered, PullRequests, RepositoryClone}

import utest.*

/** The clones the reference deployment declares, as its environment names them. */
object ClonesTests extends TestSuite {
  private def repository(name: String): Repository =
    Repository.of(name).fold(why => throw new java.lang.AssertionError(why), identity)

  private val compile = Argv.of("./mill", "compile").toOption

  val tests = Tests {
    test(
      "each repository GRIT_REPOSITORIES declares is a clone here, its copies under GRIT_COPIES, compiled and read as the deployment says; one that is no directory is refused"
    ) {
      val here = Files.createTempDirectory("clone").toRealPath()
      val gone = here.resolve("gone")
      def of(declared: String) =
        Deploying.clones(
          Map("GRIT_REPOSITORIES" -> declared, "GRIT_COPIES" -> "/c"),
          compile,
          Some(Offered.ReferenceSources)
        )
      (Deploying.clones(Map.empty, None, None), of(s"app=$here"), of(s"app=$here,grit=$gone")) ==> (
        Right(Vector.empty),
        Right(
          Vector(
            RepositoryClone(
              repository("app"),
              here,
              Path.of("/c"),
              compile,
              Some(Offered.ReferenceSources)
            )
          )
        ),
        Left(s"GRIT_REPOSITORIES names $gone as a clone, which is no directory here")
      )
    }
    test(
      "a clone carries the GitHub repository GRIT_REMOTE_REPOSITORIES names for it, its token in GRIT_REMOTE_REPOSITORY_TOKEN; one it does not name carries none"
    ) {
      val app = Files.createTempDirectory("app").toRealPath()
      val site = Files.createTempDirectory("site").toRealPath()
      val made = Deploying.clones(
        Map(
          "GRIT_REPOSITORIES" -> s"app=$app,site=$site",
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
      "a remote named for a repository GRIT_REPOSITORIES does not declare, or not owner/repo, is refused naming GRIT_REMOTE_REPOSITORIES"
    ) {
      val app = Files.createTempDirectory("app").toRealPath()
      def of(remotes: String) =
        Deploying.clones(
          Map(
            "GRIT_REPOSITORIES" -> s"app=$app",
            "GRIT_REMOTE_REPOSITORIES" -> remotes,
            "GRIT_COPIES" -> "/c"
          ),
          None,
          None
        )
      (of("web=acme/web"), of("app=acme")) ==> (
        Left("GRIT_REMOTE_REPOSITORIES names web, which GRIT_REPOSITORIES does not declare"),
        Left("GRIT_REMOTE_REPOSITORIES: a repository is {owner}/{name}, not 'acme'")
      )
    }
  }
}
