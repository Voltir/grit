package grit.core.host

import grit.core.either.Got.got
import grit.core.place.Directory

import utest.*

/** [[MachineName.place]]: a directory is placed by the machine it is on. */
object MachineNameTests extends TestSuite {

  val tests = Tests {
    test("one path on two machines is two places, each under its machine") {
      val dir = got(Directory.of("/home/a/repo"))
      Vector("desktop", "7-sandbox").map(w =>
        MachineName.place(got(MachineName.of(w)), dir).written
      ) ==>
        Vector("machine:desktop/home/a/repo", "machine:7-sandbox/home/a/repo")
    }

    test(
      "a host's first label, lower-cased, is a machine's name (CaveMachine.lan is cavemachine); one with an underscore is refused, naming it"
    ) {
      MachineName.ofHost("CaveMachine.lan").map(MachineName.value) ==> Right("cavemachine")
      MachineName.ofHost("pop-os").map(MachineName.value) ==> Right("pop-os")
      MachineName.ofHost("build_box.local") ==> Left(
        "the host build_box.local: a machine's name holds '_', not a lowercase letter, a digit or '-': build_box"
      )
    }
  }
}
