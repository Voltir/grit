package grit.core.host

import scala.concurrent.duration.*

import utest.*

/** [[Shutdown.ran]]: whether the copy has a daemon to stop at all, what the shutdown came to,
  * and what it ran, over [[Processes]] that answers the argvs it is given in order.
  */
object ShutdownTests extends TestSuite {

  /** [[Processes]] whose `run` answers `answers`, one a call in order, and notes every argv it
    * was asked: a fake of a stateful capability, so it may hold its log (STYLE rule 7). A call
    * past the script's answers cannot start.
    */
  final class Scripted(script: List[Either[HostError, Ran]]) extends Processes {

    // The argvs asked so far, in order, and the answers left: each touched by the test's one
    // thread alone.
    private val seen = scala.collection.mutable.ArrayBuffer.empty[Argv]
    private val answers = scala.collection.mutable.ArrayBuffer.from(script)

    /** Every argv it was asked, in order. */
    def asked: Vector[Argv] = seen.toVector

    def run(argv: Argv, dir: RelPath, timeout: FiniteDuration): Either[HostError, Ran] = {
      seen += argv
      if (answers.isEmpty) Left(HostError.Failed("nothing scripted")) else answers.remove(0)
    }

    def started[A](argv: Argv, dir: RelPath)(body: Started^ => A): Either[HostError, A] =
      Left(HostError.Failed("not started here"))
  }

  private def argv(program: String, args: String*): Argv =
    Argv.of(program, args*).fold(why => throw new java.lang.AssertionError(why), identity)

  private def path(written: String): RelPath =
    RelPath.of(written).fold(e => throw new java.lang.AssertionError(e.toString), identity)

  private def said(text: String): Ran = Ran(0, Clipped.head(text, _ => None))

  private val shutdown = Shutdown(argv("./mill", "shutdown"), Some(path("out/mill-daemon")))

  private val probe = argv("test", "-e", "out/mill-daemon")

  val tests = Tests {
    test("a shutdown whose path is not in the copy starts nothing and is NothingRunning") {
      val script = new Scripted(List(Right(Ran(1, Clipped.head("", _ => None))), Right(said(""))))
      Shutdown.ran(shutdown, script, RelPath.Root) ==> Shutdown.Released.NothingRunning
      script.asked ==> Vector(probe)
    }
    test("a shutdown that exits 0 is Stopped") {
      val script = new Scripted(List(Right(said("")), Right(said("Shutting down Mill server"))))
      Shutdown.ran(shutdown, script, RelPath.Root) ==> Shutdown.Released.Stopped
      script.asked ==> Vector(probe, argv("./mill", "shutdown"))
    }
    test("a shutdown that exits non-zero is Failed, naming its exit") {
      val script =
        new Scripted(List(Right(said("")), Right(Ran(3, Clipped.head("boom", _ => None)))))
      Shutdown.ran(shutdown, script, RelPath.Root) ==>
        Shutdown.Released.Failed(HostError.Failed("`./mill shutdown` exited 3: boom"))
    }
    test("a shutdown that runs past Longest is Failed with the timeout") {
      val late = HostError.TimedOut(Shutdown.Longest, Clipped.head("still there", _ => None))
      val script = new Scripted(List(Right(said("")), Left(late)))
      Shutdown.ran(shutdown, script, RelPath.Root) ==> Shutdown.Released.Failed(late)
    }
    test("a shutdown with no path runs its command alone") {
      val script = new Scripted(List(Right(said(""))))
      Shutdown.ran(Shutdown(argv("./mill", "shutdown"), None), script, RelPath.Root) ==>
        Shutdown.Released.Stopped
      script.asked ==> Vector(argv("./mill", "shutdown"))
    }
  }
}
