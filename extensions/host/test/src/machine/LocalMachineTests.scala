package grit.host.machine

import utest.*

/** [[LocalMachine]]: this process as the operating system names it. */
object LocalMachineTests extends TestSuite {

  val tests = Tests {
    test("the identity names the machine it is given and this pid") {
      val desktop = grit.core.host.MachineName.of("desktop").fold(sys.error, identity)
      LocalMachine.identity(desktop) ==> grit.core.host.ProcessIdentity(
        desktop,
        ProcessHandle.current().pid()
      )
    }
  }
}
