package grit.core.host

import grit.core.durable.Probes

import utest.*

/** What the compiler rejects about [[RemoteRepository.Declared]]: it is pure, so `open` uses
  * only the secret and clock it is handed, never a capability the declaration kept; and the one
  * thing it does not reject, a kept capability handed back unused.
  */
object RemoteRepositoryCaptureTests extends TestSuite {

  private val prelude =
    """package outside
      |import grit.core.clock.Clock
      |import grit.core.host.RemoteRepository
      |import grit.core.place.Place
      |import grit.core.secret.{Secret, Variable}
      |""".stripMargin

  /** A declaration whose `open` answers `answer`, made where `params` are in scope and kept
    * nowhere: what rejects a kept capability is the declaration's own purity, no expected type.
    */
  private def declared(params: String, answer: String): String =
    s"""def f$params: Unit = {
       |  val _ = new RemoteRepository.Declared("acme/app", Place.Everywhere, Variable("APP_TOKEN")) {
       |    def open(secret: Secret, clock: Clock^): Either[String, RemoteRepository^] = $answer
       |  }
       |}
       |""".stripMargin

  private val control = declared("(why: String)", "Left(why)")

  private val keptRepository = declared("(r: RemoteRepository)", "Right(r)")

  private val keptClock =
    declared("(k: Clock)", "{ val _ = k.now(); Left(\"no\") }")

  private val probes = List(control, keptRepository, keptClock)

  private lazy val compiled = Probes.batch(prelude, probes)

  private def errors(body: String): List[String] = compiled.errors(body)

  val tests = Tests {
    test("control: a declaration whose open keeps only pure values compiles") {
      errors(control) ==> Nil
    }

    // The gap this pins: a capability only boxed into `open`'s result is never charged to the
    // declaration, so one handed back is not seen (docs/capture-checking.md). Should the
    // compiler start rejecting it, this test fails, and becomes a claim.
    test("a declaration whose open hands back a remote repository it closed over still compiles") {
      errors(keptRepository) ==> Nil
    }

    test("a declaration whose open reads a clock it closed over is rejected") {
      assert(errors(keptClock).exists(_.contains("`k`")))
    }
  }
}
