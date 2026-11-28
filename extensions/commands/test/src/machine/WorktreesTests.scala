package grit.commands.machine

import grit.core.either.Got.got
import grit.core.host.MachineName
import grit.core.place.Directory

import utest.*

/** [[Worktrees.at]]: a directory is placed by the machine it is on. */
object WorktreesTests extends TestSuite {

  val tests = Tests {
    test("one path on two machines is two places, each under its machine") {
      val dir = got(Directory.of("/home/a/repo"))
      Vector("desktop", "7-sandbox").map(w => Worktrees.at(got(MachineName.of(w)), dir).written) ==>
        Vector("machine:desktop/home/a/repo", "machine:7-sandbox/home/a/repo")
    }
  }
}
