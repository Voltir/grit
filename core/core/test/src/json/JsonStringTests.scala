package grit.core.json

import utest.*

object JsonStringTests extends TestSuite {

  val tests = Tests {
    test("a quoted text escapes its quotes, backslashes and line breaks") {
      JsonString.quoted("say \"hi\"\\\nbye") ==> "\"say \\\"hi\\\"\\\\\\nbye\""
    }
  }
}
