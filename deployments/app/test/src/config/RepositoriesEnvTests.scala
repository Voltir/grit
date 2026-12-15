package grit.app.config

import grit.core.place.Repository

import utest.*

object RepositoriesEnvTests extends TestSuite {

  private def repository(name: String): Repository =
    Repository.of(name).getOrElse(throw new java.lang.AssertionError(name))

  val tests = Tests {
    test(
      "remote repositories are named for declared repositories, each once; any other is refused"
    ) {
      val declared = Vector(repository("app"), repository("site"))
      def of(value: String) =
        RepositoriesEnv.remotes(Map(RepositoriesEnv.RemoteRepositoriesVar -> value), declared)
      (
        RepositoriesEnv.remotes(Map.empty, declared),
        of(" app = acme/app , site=acme/site"),
        of("web=acme/web"),
        of("app=acme/app,app=acme/other"),
        of("app")
      ) ==> (
        Right(Map.empty),
        Right(Map(repository("app") -> "acme/app", repository("site") -> "acme/site")),
        Left(
          "GRIT_REMOTE_REPOSITORIES names web, which neither GRIT_REPOSITORIES nor GRIT_OWNED declares"
        ),
        Left("GRIT_REMOTE_REPOSITORIES names app twice"),
        Left("GRIT_REMOTE_REPOSITORIES: 'app' is not name=owner/repo")
      )
    }
  }
}
