package grit.kit.environment

import java.nio.file.Path

import grit.core.place.Repository
import grit.host.git.{OriginUrl, SshKey}

import utest.*

object MachineClonesTests extends TestSuite {

  private def repository(name: String): Repository =
    Repository.of(name).fold(why => throw new IllegalArgumentException(why), identity)

  val tests = Tests {
    test("two clones of one repository are refused") {
      val grit = repository("grit")
      (
        MachineClones
          .of(
            Vector(
              HeldClone(grit, CloneSource.Existing(Path.of("/a")), Path.of("/c")),
              HeldClone(grit, CloneSource.Existing(Path.of("/b")), Path.of("/c"))
            )
          )
          .map(_.held),
        MachineClones.read(Map("GRIT_REPOSITORIES" -> "grit=/a,grit=/b", "GRIT_COPIES" -> "/c"))
      ) ==> (
        Left("grit is held twice"),
        Left("GRIT_REPOSITORIES: grit is held twice")
      )
    }

    test("an item with two = or nothing after its = is not name=path, and is refused") {
      Vector("grit=/a=b", "grit=", "=/a").map(item =>
        MachineClones.read(Map("GRIT_REPOSITORIES" -> item, "GRIT_COPIES" -> "/c")).map(_.held)
      ) ==> Vector(
        Left("GRIT_REPOSITORIES: 'grit=/a=b' is not name=path"),
        Left("GRIT_REPOSITORIES: 'grit=' is not name=path"),
        Left("GRIT_REPOSITORIES: '=/a' is not name=path")
      )
    }

    test("GRIT_REPOSITORIES' paths are Existing clones under GRIT_COPIES") {
      (
        MachineClones
          .read(
            Map(
              "GRIT_REPOSITORIES" -> " grit=/src/grit, app = /src/app ",
              "GRIT_COPIES" -> "/c",
              "HOME" -> "/h"
            )
          )
          .map(_.held),
        MachineClones.read(Map("HOME" -> "/h")).map(_.held),
        MachineClones.read(Map("GRIT_REPOSITORIES" -> "grit", "HOME" -> "/h")).map(_.held),
        MachineClones
          .read(Map("GRIT_REPOSITORIES" -> "my-app=/src/app", "HOME" -> "/h"))
      ) ==> (
        Right(
          Vector(
            HeldClone(
              repository("grit"),
              CloneSource.Existing(Path.of("/src/grit")),
              Path.of("/c")
            ),
            HeldClone(repository("app"), CloneSource.Existing(Path.of("/src/app")), Path.of("/c"))
          )
        ),
        Right(Vector.empty),
        Left("GRIT_REPOSITORIES: 'grit' is not name=path"),
        Left(
          "GRIT_REPOSITORIES: a repository's name is a lowercase letter, then lowercase letters, digits or _: my-app"
        )
      )
    }

    test("with no GRIT_COPIES, XDG_DATA_HOME or HOME, copies are refused") {
      (
        MachineClones.copiesDefault(Map("XDG_DATA_HOME" -> "/x", "HOME" -> "/h")),
        MachineClones.copiesDefault(Map("XDG_DATA_HOME" -> "", "HOME" -> "/h")),
        MachineClones.copiesDefault(Map.empty),
        MachineClones.read(Map("GRIT_REPOSITORIES" -> "grit=/src/grit"))
      ) ==> (
        Right(Path.of("/x/grit/copies")),
        Right(Path.of("/h/.local/share/grit/copies")),
        Left("working copies need a directory: set GRIT_COPIES, XDG_DATA_HOME or HOME"),
        Left("working copies need a directory: set GRIT_COPIES, XDG_DATA_HOME or HOME")
      )
    }

    test(
      "GRIT_OWNED's origins are Owned clones under GRIT_CLONES, else grit/clones in XDG data, " +
        "each with GRIT_SSH_KEY"
    ) {
      val origin = OriginUrl.of("git@github.com:acme/grit.git").fold(sys.error, identity)
      val key = SshKey.of(Path.of("/k/deploy")).fold(sys.error, identity)
      (
        MachineClones
          .read(
            Map(
              "GRIT_OWNED" -> "grit=git@github.com:acme/grit.git",
              "GRIT_SSH_KEY" -> "/k/deploy",
              "GRIT_CLONES" -> "/clones",
              "HOME" -> "/h"
            )
          )
          .map(_.held.map(c => (c.source, c.at))),
        MachineClones
          .read(Map("GRIT_OWNED" -> "grit=git@github.com:acme/grit.git", "HOME" -> "/h"))
          .map(_.held.map(_.source)),
        MachineClones.read(Map("GRIT_OWNED" -> "grit=https://u:p@x/y", "HOME" -> "/h")),
        MachineClones
          .read(Map("GRIT_SSH_KEY" -> "/k/my key", "HOME" -> "/h")),
        MachineClones.read(
          Map(
            "GRIT_REPOSITORIES" -> "grit=/src/grit",
            "GRIT_OWNED" -> "grit=/srv/grit.git",
            "HOME" -> "/h"
          )
        )
      ) ==> (
        Right(
          Vector(
            (
              CloneSource.Owned(origin, Path.of("/clones"), Some(key)),
              Path.of("/clones/grit")
            )
          )
        ),
        Right(
          Vector(CloneSource.Owned(origin, Path.of("/h/.local/share/grit/clones"), None))
        ),
        Left(
          "GRIT_OWNED: An origin is an https:// address with no user in it, an ssh:// address, user@host:path, or an absolute path, written in letters, digits and /._~:@- alone; not https://u:p@x/y."
        ),
        Left(
          "GRIT_SSH_KEY: An ssh key is named by an absolute path written in letters, digits and /._~- alone; not /k/my key."
        ),
        Left("GRIT_REPOSITORIES, GRIT_OWNED: grit is held twice")
      )
    }
  }
}
