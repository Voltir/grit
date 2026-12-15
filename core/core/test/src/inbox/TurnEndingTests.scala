package grit.core.inbox

import utest.*

object TurnEndingTests extends TestSuite {

  val tests = Tests {
    test("a reply is answered, a reply at its limit is at its limit, any other outcome neither") {
      Vector(
        "replied: r1; summarised: s1",
        "replied: r1; summarised: s1" + TurnEnding.AtLimitSaid,
        "replied: r1; no summary: down",
        "posted: d1; summarised: s1",
        "drafted: d1; not settled: gone",
        "failed: the provider refused"
      ).map(TurnEnding.of) ==> Vector(
        TurnEnding.Answered,
        TurnEnding.AtLimit,
        TurnEnding.Answered,
        TurnEnding.Otherwise,
        TurnEnding.Otherwise,
        TurnEnding.Otherwise
      )
    }

    test("each ending's word is one token and reads back as it, and any other text as no ending") {
      (
        TurnEnding.all.map(e => TurnEnding.read(TurnEnding.word(e))),
        TurnEnding.all.map(TurnEnding.word).filter(_.exists(_.isWhitespace)),
        TurnEnding.word(TurnEnding.Failed(grit.core.act.FailureKind.OutOfOutput)),
        Vector("rang", "Answered", "atlimit", "", "answered ", "failed:", "failed:Model")
          .map(TurnEnding.read)
      ) ==> (
        TurnEnding.all.map(Some(_)),
        Vector.empty,
        "failed:out-of-output",
        Vector.fill(7)(None)
      )
    }

    test(
      "a failed turn's outcome ends it as Failed of the kind it names; one naming no kind, Otherwise"
    ) {
      Vector(
        "failed: out-of-output: the model used its whole output budget thinking",
        "failed: model: HTTP 529: overloaded",
        "failed: store: gone; not recorded: down",
        "failed: Model(HTTP 529)",
        "failed: the provider refused"
      ).map(TurnEnding.of) ==> Vector(
        TurnEnding.Failed(grit.core.act.FailureKind.OutOfOutput),
        TurnEnding.Failed(grit.core.act.FailureKind.Model),
        TurnEnding.Failed(grit.core.act.FailureKind.Store),
        TurnEnding.Otherwise,
        TurnEnding.Otherwise
      )
    }
  }
}
