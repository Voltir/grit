package grit.core.place

import grit.core.id.Sha256

import utest.*

object WorkNameTests extends TestSuite {

  val tests = Tests {
    test(
      "a text with no run named is the run w and its SHA-256's first 11 hex digits, the same each time"
    ) {
      val text = "fix the typo"
      val hex = Sha256.text(text).hex
      (
        WorkName.value(WorkName.named(text)),
        WorkName.named(text) == WorkName.named(text),
        WorkName.named(text) == WorkName.named(text + " ")
      ) ==> (s"w${hex.take(11)}", true, false)
    }
  }
}
