package grit.core.host

import grit.std.either.Proven

import utest.*

/** [[Allocatable]]: what fits beside what is held, what an ask is cut to, and its file's text. */
object AllocatableTests extends TestSuite {

  private def amount(memory: String, cpu: String): Amount = Proven.right(Amount.of(memory, cpu))

  private def name(s: String): CapacityName = Proven.right(CapacityName.of(s))

  private def ask(capacity: String, memory: String, cpu: String): ResourceRequest =
    ResourceRequest(name(capacity), amount(memory, cpu))

  private val machine: Allocatable =
    Proven.right(Allocatable.of(amount("12Gi", "8"), Map(name("build") -> amount("8Gi", "4"))))

  val tests = Tests {
    test(
      "fits within its cap with its capacity's holds and within total with all; an undeclared capacity by total alone"
    ) {
      val oneBuild = Vector(ask("build", "4Gi", "2"))
      val buildAndTest = Vector(ask("build", "4Gi", "2"), ask("test", "6Gi", "2"))
      Vector(
        machine.fits(ask("build", "4Gi", "2"), oneBuild),
        machine.fits(ask("build", "5Gi", "1"), oneBuild),
        machine.fits(ask("build", "2Gi", "1"), buildAndTest),
        machine.fits(ask("build", "3Gi", "1"), buildAndTest),
        machine.fits(ask("serve", "8Gi", "4"), oneBuild),
        machine.fits(ask("serve", "9Gi", "1"), oneBuild)
      ) ==> Vector(true, false, true, false, true, false)
    }
    test("cut takes each part to its cap, or to total when its capacity is undeclared") {
      val twoCores = Proven.right(Allocatable.of(amount("18916Mi", "2"), Map.empty))
      Vector(
        twoCores.cut(ask("build", "15Gi", "8")),
        machine.cut(ask("build", "9Gi", "1")),
        machine.cut(ask("serve", "1Gi", "9")),
        machine.cut(ask("build", "2Gi", "1"))
      ) ==> Vector(
        ask("build", "15Gi", "2"),
        ask("build", "8Gi", "1"),
        ask("serve", "1Gi", "8"),
        ask("build", "2Gi", "1")
      )
    }
    test("a cap over total is refused") {
      Allocatable.of(amount("12Gi", "8"), Map(name("build") -> amount("16Gi", "4"))) ==>
        Left("capacity `build`'s 16Gi 4 is not within the total 12Gi 8")
    }
    test("read skips comments and blanks, and names a bad line") {
      Allocatable.read("# this machine\ntotal 12Gi 8\n\nbuild 8Gi 4  # compiles\n") ==>
        Right(machine)
      Allocatable.read("total 12Gi 8\nbuild 8Gi 4\ntest 8G 4\n") ==>
        Left(
          "line 3, `test 8G 4`: memory `8G` is not a whole number of Mi or Gi, as `512Mi` or `12Gi`"
        )
      Allocatable.read("build 8Gi 4\n") ==>
        Left("line 1, `build 8Gi 4`: the first line is not `total <memory> <cpu>`")
      Allocatable.read("total 12Gi 8\nbuild 8Gi\n") ==>
        Left("line 2, `build 8Gi`: not `<capacity> <memory> <cpu>`")
    }
  }
}
