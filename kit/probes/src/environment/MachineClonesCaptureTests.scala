package grit.kit.environment

import grit.core.durable.Probes

import utest.*

/** That a machine's clones are pure values: each passes where `caps.Pure` is demanded, as no
  * capability (the [[grit.core.host.Processes]] a clone is later made or checked with) does.
  */
object MachineClonesCaptureTests extends TestSuite {

  private val prelude =
    """package outside
      |import grit.core.host.Processes
      |import grit.kit.environment.*
      |def pure[A <: caps.Pure](a: A): A = a
      |""".stripMargin

  private val clones =
    """def f(held: HeldClone, machine: MachineClones): Unit = {
      |  val _ = pure(held)
      |  val _ = pure(held.source)
      |  val _ = pure(machine)
      |}
      |def g(owned: CloneSource.Owned): Unit = {
      |  val _ = pure(owned)
      |  val _ = pure(owned.origin)
      |  val _ = owned.key.map(pure)
      |}
      |""".stripMargin

  private val processes =
    "def f(processes: Processes^): Unit = { val _ = pure(processes) }\n"

  private lazy val compiled = Probes.batch(prelude, List(clones, processes))

  val tests = Tests {
    test(
      "1. control: a held clone, its source, an owned one's origin and key, and a machine's clones are pure"
    ) {
      compiled.errors(clones) ==> Nil
    }
    test("2. processes are rejected where a pure value is demanded") {
      assert(compiled.errors(processes).nonEmpty)
    }
  }
}
