package grit.host.machine

import java.nio.file.{Files, Path}

import grit.core.host.{Admissions, AdmissionsContract, Allocatable, Amount, CapacityName}

/** [[AdmissionsContract]] over [[LocalAdmissions]], each test's in a directory of its own. */
object LocalAdmissionsTests extends AdmissionsContract {

  protected def make(machine: Allocatable): Admissions^ = {
    val dir = Files.createTempDirectory("admissions").resolve("machine")
    LocalAdmissionsTests.written(dir, machine)
    LocalAdmissions.open(dir, "postgresql://localhost:5432/grit_test") match {
      case Right(admissions) => admissions
      case Left(why) => throw new IllegalStateException(why)
    }
  }

  /** `dir` made, this user's alone, holding `machine` as its `allocatable` file. */
  def written(dir: Path, machine: Allocatable): Unit = {
    val _ = Files.createDirectories(dir)
    val _ = Files.setPosixFilePermissions(
      dir,
      java.nio.file.attribute.PosixFilePermissions.fromString("rwx------")
    )
    val caps = machine.caps.toVector.map((name, cap) =>
      s"${CapacityName.value(name)} ${Amount.written(cap)}\n"
    )
    val _ = Files.writeString(
      dir.resolve("allocatable"),
      s"total ${Amount.written(machine.total)}\n" + caps.mkString
    )
  }
}
