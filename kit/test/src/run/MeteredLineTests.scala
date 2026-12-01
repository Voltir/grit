package grit.kit.run

import java.time.ZoneId

import grit.core.spend.DailyCap

import utest.*

/** [[Kit.meteredLine]]: what the log says of a deployment's daily cap. */
object MeteredLineTests extends TestSuite {

  private val zone = ZoneId.of("Z")

  private def cap(dollars: String): DailyCap =
    DailyCap.of(dollars).fold(sys.error, identity)

  val tests = Tests {
    test("a one dollar cap is written as a hundred cents, days from its zone") {
      Kit.meteredLine(cap("1"), zone, "") ==> "daily cap 100¢, days from midnight Z"
    }

    test("a quarter dollar cap is written as twenty-five cents") {
      Kit.meteredLine(cap("0.25"), zone, "") ==> "daily cap 25¢, days from midnight Z"
    }
  }
}
