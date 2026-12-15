package grit.kit.environment

import java.nio.file.Path

import grit.core.place.Repository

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
          .left
          .map(_.take(18))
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
        Left("GRIT_REPOSITORIES:")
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
  }
}
