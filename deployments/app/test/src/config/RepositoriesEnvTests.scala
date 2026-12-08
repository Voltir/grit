package grit.app.config

import java.nio.file.Path

import grit.core.place.Repository

import utest.*

object RepositoriesEnvTests extends TestSuite {

  private def repository(name: String): Repository =
    Repository.of(name).getOrElse(throw new java.lang.AssertionError(name))

  val tests = Tests {
    test(
      "GRIT_REPOSITORIES declares name=path pairs; unset declares none; a pair that is not name=path, a bad name or a name twice is refused"
    ) {
      (
        RepositoriesEnv.declared(Map("GRIT_REPOSITORIES" -> " grit=/src/grit, app = /src/app ")),
        RepositoriesEnv.declared(Map.empty),
        RepositoriesEnv.declared(Map("GRIT_REPOSITORIES" -> "grit")),
        RepositoriesEnv
          .declared(Map("GRIT_REPOSITORIES" -> "my-app=/src/app"))
          .left
          .map(
            _.takeWhile(_ != ':')
          ),
        RepositoriesEnv.declared(Map("GRIT_REPOSITORIES" -> "grit=/a,grit=/b"))
      ) ==> (
        Right(
          Vector(
            repository("grit") -> Path.of("/src/grit"),
            repository("app") -> Path.of("/src/app")
          )
        ),
        Right(Vector.empty),
        Left("GRIT_REPOSITORIES: 'grit' is not name=path"),
        Left("GRIT_REPOSITORIES"),
        Left("GRIT_REPOSITORIES declares grit twice")
      )
    }

    test(
      "working copies are made under GRIT_COPIES, else XDG_DATA_HOME's grit/copies, else HOME's"
    ) {
      (
        RepositoriesEnv.copies(Map("GRIT_COPIES" -> "/c", "XDG_DATA_HOME" -> "/x", "HOME" -> "/h")),
        RepositoriesEnv.copies(Map("XDG_DATA_HOME" -> "/x", "HOME" -> "/h")),
        RepositoriesEnv.copies(Map("XDG_DATA_HOME" -> "", "HOME" -> "/h")),
        RepositoriesEnv.copies(Map.empty)
      ) ==> (
        Right(Path.of("/c")),
        Right(Path.of("/x/grit/copies")),
        Right(Path.of("/h/.local/share/grit/copies")),
        Left("working copies need a directory: set GRIT_COPIES, XDG_DATA_HOME or HOME")
      )
    }
    test(
      "remote repositories are named for declared repositories, each once; any other is refused"
    ) {
      val declared =
        Vector(repository("app") -> Path.of("/src/app"), repository("site") -> Path.of("/src/site"))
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
        Left("GRIT_REMOTE_REPOSITORIES names web, which GRIT_REPOSITORIES does not declare"),
        Left("GRIT_REMOTE_REPOSITORIES names app twice"),
        Left("GRIT_REMOTE_REPOSITORIES: 'app' is not name=owner/repo")
      )
    }
  }
}
