package grit.host.checkout

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import grit.core.clock.{Clock, Fresh}
import grit.core.host.{Admissions, Argv, Clipped, RunStatus}
import grit.core.place.Place

import utest.*

/** [[LocalRuns]] starting a program listed at an absolute path outside the checkout. */
object LocalRunsOutsideTests extends TestSuite {
  import LocalRunsFilesTests.inCheckout

  /** A bash script at `dir/show`, printing its directory and the variables it sees. */
  private def script(dir: Path): Path = {
    val file = dir.resolve("show")
    val _ = Files.writeString(
      file,
      "#!/usr/bin/env bash\n" +
        "pwd -P\n" +
        "echo \"HOME=${HOME-unset} PATH=${PATH:+set} " +
        "TOKEN=${GRIT_API_TOKEN-unset} SSH=${SSH_AUTH_SOCK-unset}\"\n"
    )
    val _ = Files.setPosixFilePermissions(file, PosixFilePermissions.fromString("rwx------"))
    file
  }

  val tests = Tests {
    test(
      "a program outside the checkout runs in the checkout with HOME and PATH, but no secret-named variable or SSH_AUTH_SOCK"
    ) {
      inCheckout { root =>
        inCheckout { outside =>
          val parent = Map(
            "HOME" -> "/home/coder",
            "PATH" -> sys.env.getOrElse("PATH", "/usr/bin:/bin"),
            "GRIT_API_TOKEN" -> "s3cret",
            "SSH_AUTH_SOCK" -> "/tmp/agent.sock"
          )
          val runs =
            new LocalRuns(
              root,
              parent,
              Redaction.of(Map.empty),
              Clock.system(),
              Fresh.random(),
              Admissions.unbounded,
              Place.Everywhere
            )
          val program =
            Argv.of(script(outside).toString).getOrElse(throw new IllegalArgumentException("show"))
          val got = runs.start(program, 10.seconds, 5.seconds).map {
            case (_, RunStatus.Ended(exit, out)) => (exit, Clipped.lines(out.text))
            case (_, other) => (-1, Vector(s"not ended: $other"))
          }
          runs.close()
          got ==> Right(
            (
              0,
              Vector(
                root.toRealPath().toString,
                "HOME=/home/coder PATH=set TOKEN=unset SSH=unset"
              )
            )
          )
        }
      }
    }
  }
}
