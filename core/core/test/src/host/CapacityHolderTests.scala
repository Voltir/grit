package grit.core.host

import grit.core.place.Place

import utest.*

object CapacityHolderTests extends TestSuite {

  val tests = Tests {
    test("a command over Most is cut to Most") {
      CapacityHolder
        .of("x" * (CapacityHolder.Most + 50), Place.Everywhere)
        .command ==> "x" * CapacityHolder.Most
    }
  }
}
