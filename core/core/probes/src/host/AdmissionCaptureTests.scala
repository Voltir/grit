package grit.core.host

import grit.core.durable.Probes

import utest.*

/** What the compiler rejects about room in a machine's capacities: an [[Admission]] kept past
  * the body of [[Admissions.admitted]] that lent it, or held by a pure value, and [[Admissions]]
  * reached from a pure closure or a flow's step body. Pinned by compiling probe sources against
  * core, as `ProcessesCaptureTests` does.
  */
object AdmissionCaptureTests extends TestSuite {

  private val prelude =
    """package outside
      |import scala.concurrent.duration.*
      |import grit.core.durable.*
      |import grit.core.host.*
      |final class Env
      |val n: StepName[Any] = StepName("n")
      |""".stripMargin

  private val params = "(admissions: Admissions, request: ResourceRequest, holder: CapacityHolder)"

  private def admitted(body: String): String =
    s"admissions.admitted(request, holder, 1.second)($body)"

  private val used =
    s"def f$params: Either[NotAdmitted, Int] = ${admitted("a => { a.close(); 1 }")}\n"

  private val returned =
    s"""def f$params: Unit = {
       |  val t = ${admitted("a => a")}
       |}
       |""".stripMargin

  private val keptInVar =
    s"""def f$params: Unit = {
       |  var kept: Option[Admission] = None
       |  val _ = ${admitted("a => { kept = Some(a) }")}
       |}
       |""".stripMargin

  private val pureHoldingAdmission =
    "final class Keeps(val admission: Admission) extends caps.Pure\n"

  private val pureHoldingSeen =
    "final class Shows(val seen: CapacityStanding.Seen) extends caps.Pure\n"

  private val pureClosure =
    s"""def f$params: () -> Unit =
       |  () => { val _ = admissions.admit(request, holder, 1.second) }
       |""".stripMargin

  private val stepBody =
    """def f(admissions: Admissions): Step[Env, String, String] =
      |  Step[Env, String, String](n)(r => in => { val _ = admissions.standing; in })
      |""".stripMargin

  private val probes =
    List(used, returned, keptInVar, pureHoldingAdmission, pureHoldingSeen, pureClosure, stepBody)

  private lazy val compiled = Probes.batch(prelude, probes)

  private def errors(body: String): List[String] = compiled.errors(body)

  val tests = Tests {
    test("1. control: an admitted body may use its admission and return what it made") {
      errors(used) ==> Nil
    }
    test("2. an admission returned from its body is rejected") {
      assert(
        errors(returned).exists(e =>
          e.contains("Capability `a` outlives its scope") && e.contains("Admission^{a}")
        )
      )
    }
    test("3. an admission kept in a variable outside its body is rejected") {
      assert(
        errors(keptInVar).exists(e =>
          e.contains("capability `a` cannot flow into capture set {any}") &&
            e.contains("variable kept")
        )
      )
    }
    test("4. a pure class holding an admission is rejected; one holding a Seen compiles") {
      val held = errors(pureHoldingAdmission)
      assert(
        held.exists(
          _.contains("`Keeps.this.admission` is not included in the allowed capture set {}")
        ),
        errors(pureHoldingSeen) == Nil
      )
    }
    test("5. a pure closure calling admit is rejected") {
      assert(
        errors(pureClosure).exists(e =>
          e.contains("() ->{admissions} Unit") &&
            e.contains("capability `admissions` cannot flow into capture set {}")
        )
      )
    }
    test("6. a flow's step body capturing admissions is rejected") {
      assert(
        errors(stepBody).exists(e =>
          e.contains("->{admissions} String") &&
            e.contains("capability `admissions` cannot flow into capture set {}")
        )
      )
    }
  }
}
