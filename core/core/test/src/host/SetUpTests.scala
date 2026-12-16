package grit.core.host

import scala.concurrent.duration.*

import utest.*

/** [[SetUp.of]]'s bound on `longest`, and what [[SetUp.ran]] came to, over
  * [[ScriptedProcesses]].
  */
object SetUpTests extends TestSuite {

  private def argv(program: String, args: String*): Argv =
    Argv.of(program, args*).fold(why => throw new java.lang.AssertionError(why), identity)

  private val install = argv("npm", "ci")

  private val setUp: SetUp =
    SetUp.of(install, 5.minutes).fold(why => throw new java.lang.AssertionError(why), identity)

  val tests = Tests {
    test("a set-up that exits 0 passes, run once with its own longest") {
      val processes =
        new ScriptedProcesses(List(Right(Ran(0, Clipped.head("added 3 packages", _ => None)))))
      SetUp.ran(setUp, processes, RelPath.Root) ==> Right(())
      processes.asked ==> Vector((install, 5.minutes))
    }
    test("a set-up that exits non-zero is Failed, naming its exit and the end of its output") {
      val processes =
        new ScriptedProcesses(
          List(Right(Ran(1, Clipped.head("npm ERR! missing lockfile\n", _ => None))))
        )
      SetUp.ran(setUp, processes, RelPath.Root) ==>
        Left(HostError.Failed("`npm ci` exited 1: npm ERR! missing lockfile"))
    }
    test("a set-up that runs past its longest is the timeout, asked with that longest") {
      val late = HostError.TimedOut(5.minutes, Clipped.head("still fetching", _ => None))
      val processes = new ScriptedProcesses(List(Left(late)))
      SetUp.ran(setUp, processes, RelPath.Root) ==> Left(late)
      processes.asked.map(_._2) ==> Vector(5.minutes)
    }
    test(
      "a longest above Runs.Longest, or under a second, is refused, and Runs.Longest itself is not"
    ) {
      SetUp.of(install, Runs.Longest + 1.second) ==> Left(
        "a set-up's longest must be at least a second and at most 60 minutes, not 3601 seconds"
      )
      SetUp.of(install, 500.millis) ==> Left(
        "a set-up's longest must be at least a second and at most 60 minutes, not 500 milliseconds"
      )
      SetUp.of(install, Runs.Longest).map(_.longest) ==> Right(Runs.Longest)
    }
  }
}
