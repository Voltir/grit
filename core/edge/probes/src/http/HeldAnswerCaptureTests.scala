package grit.edge.http

import grit.core.durable.Probes

import utest.*

/** What capture checking rejects of a held [[Answer]], pinned by compiling probe sources against
  * the edge with its own flags: the [[Lines]] a held body is lent cannot be kept past it, and a
  * Listener cannot be typed with fewer captures than its held body reaches.
  */
object HeldAnswerCaptureTests extends TestSuite {

  private val prelude =
    """package probe
      |import grit.core.edge.EdgeRefusal
      |import grit.edge.http.{Answer, Lines, Listen, Listener}
      |""".stripMargin

  private val reaching =
    """def f(at: Listen, a: String => Unit): Either[EdgeRefusal, Listener^{a}] =
      |  Listener.open(at, (_, _) => Answer.Held(lines => { a("x"); lines.send("y"); () }), _ => ())
      |""".stripMargin

  private val kept =
    """def f(at: Listen, keep: (Lines^{}) => Unit): Either[EdgeRefusal, Listener^{keep}] =
      |  Listener.open(at, (_, _) => Answer.Held(lines => keep(lines)), _ => ())
      |""".stripMargin

  private val narrowed =
    """def f(at: Listen, a: String => Unit): Either[EdgeRefusal, Listener^{}] =
      |  Listener.open(at, (_, _) => Answer.Held(lines => { a("x"); () }), _ => ())
      |""".stripMargin

  private lazy val compiled = Probes.batch(prelude, List(reaching, kept, narrowed))

  val tests = Tests {
    test("a held answer using a capability, opened into a Listener capturing it, compiles") {
      compiled.errors(reaching) ==> Nil
    }

    test("a Lines^ kept outside the held body is rejected") {
      val errs = compiled.errors(kept)
      assert(errs.nonEmpty, errs.exists(_.contains("cannot flow into capture set")))
    }

    test(
      "a held answer capturing a capability, opened as a Listener with no capture set, is rejected"
    ) {
      val errs = compiled.errors(narrowed)
      assert(errs.nonEmpty, errs.exists(_.contains("cannot flow into capture set {}")))
    }
  }
}
