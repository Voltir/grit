package grit.core.host

import grit.core.place.Place

import utest.*

object HolderTests extends TestSuite {

  val tests = Tests {
    test("a command over Most is cut to Most") {
      Holder.of("x" * (Holder.Most + 50), Place.Everywhere).command ==> "x" * Holder.Most
    }
  }
}
