package grit.core.host

import scala.concurrent.duration.*

import utest.*

/** [[Shutdown.ran]]: whether the copy has a daemon to stop at all, what the shutdown came to,
  * and what it ran, over [[ScriptedProcesses]].
  */
object ShutdownTests extends TestSuite {

  private def argv(program: String, args: String*): Argv =
    Argv.of(program, args*).fold(why => throw new java.lang.AssertionError(why), identity)

  private def path(written: String): RelPath =
    RelPath.of(written).fold(e => throw new java.lang.AssertionError(e.toString), identity)

  private def said(text: String): Ran = Ran(0, Clipped.head(text, _ => None))

  private val shutdown = Shutdown(argv("./mill", "shutdown"), Some(path("out/mill-daemon")))

  private val probe = argv("test", "-e", "out/mill-daemon")

  val tests = Tests {
    test("a shutdown whose path is not in the copy starts nothing and is NothingRunning") {
      val script =
        new ScriptedProcesses(List(Right(Ran(1, Clipped.head("", _ => None))), Right(said(""))))
      Shutdown.ran(shutdown, script, RelPath.Root) ==> Shutdown.Released.NothingRunning
      script.asked.map(_._1) ==> Vector(probe)
    }
    test("a shutdown that exits 0 is Stopped") {
      val script =
        new ScriptedProcesses(List(Right(said("")), Right(said("Shutting down Mill server"))))
      Shutdown.ran(shutdown, script, RelPath.Root) ==> Shutdown.Released.Stopped
      script.asked.map(_._1) ==> Vector(probe, argv("./mill", "shutdown"))
    }
    test("a shutdown that exits non-zero is Failed, naming its exit") {
      val script =
        new ScriptedProcesses(List(Right(said("")), Right(Ran(3, Clipped.head("boom", _ => None)))))
      Shutdown.ran(shutdown, script, RelPath.Root) ==>
        Shutdown.Released.Failed(HostError.Failed("`./mill shutdown` exited 3: boom"))
    }
    test("a shutdown that runs past Longest is Failed with the timeout") {
      val late = HostError.TimedOut(Shutdown.Longest, Clipped.head("still there", _ => None))
      val script = new ScriptedProcesses(List(Right(said("")), Left(late)))
      Shutdown.ran(shutdown, script, RelPath.Root) ==> Shutdown.Released.Failed(late)
    }
    test("a shutdown with no path runs its command alone") {
      val script = new ScriptedProcesses(List(Right(said(""))))
      Shutdown.ran(Shutdown(argv("./mill", "shutdown"), None), script, RelPath.Root) ==>
        Shutdown.Released.Stopped
      script.asked.map(_._1) ==> Vector(argv("./mill", "shutdown"))
    }
  }
}
