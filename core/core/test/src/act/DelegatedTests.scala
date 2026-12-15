package grit.core.act

import scala.concurrent.duration.*

import grit.core.agent.SubagentFixtures.{ok, scratch}
import grit.core.id.{ConversationId, TurnRef, TurnSeq}
import grit.core.message.Cost
import grit.core.place.WorkName
import grit.core.store.Origin
import grit.core.tool.Outcome
import grit.core.visibility.Integrity

import utest.*

/** What a status of a run is told, as an edge's caller reads it: model-read words, pinned whole. */
object DelegatedTests extends TestSuite {
  private val run: Origin.Work = Origin.Work(scratch, ok(WorkName.of("fix-parse")))
  private val turn = TurnRef(ConversationId("run"), TurnSeq.First)

  val tests = Tests {
    test(
      "what a run spent is written in cents, every call priced, and not at all when one was not"
    ) {
      val spent = Cost.Exact(BigDecimal("0.0064"))
      val reply = grit.core.flow.TestTainted.at("Fixed.", Integrity.Member)
      Vector(
        Delegated.said(run, Delegated.Replied(turn, reply, spent, None)),
        Delegated.said(run, Delegated.Limited(turn, Some(reply), spent, None)),
        Delegated.said(run, Delegated.Limited(turn, None, spent, None)),
        Delegated.said(run, Delegated.Limited(turn, None, Cost.AtLeast(BigDecimal("0.0064")), None))
      ).map {
        case Outcome.Done(text, _, _, _, _) => text
        case other => other.toString
      } ==> Vector(
        "The run scratch/fix-parse replied, spending 0.64¢:\n<reply>\nFixed.\n</reply>",
        "The run scratch/fix-parse stopped before finishing, at its spending or step limit, " +
          "after spending 0.64¢. What it handed back:\n<reply>\nFixed.\n</reply>",
        "The run scratch/fix-parse stopped before finishing, at its spending or step limit, " +
          "after spending 0.64¢, and handed back nothing.",
        "The run scratch/fix-parse stopped before finishing, at its spending or step limit, " +
          "and handed back nothing."
      )
    }

    test("a status names its run as <repository>/<run>") {
      assert(
        Delegated.said(run, Delegated.Unanswered(turn)) == Outcome.Failed(
          "The run scratch/fix-parse has not finished yet, so this call has no reply. It may " +
            "still be working; starting it again would start a second run."
        )
      )
    }
    test("a run waiting to start is told its wait in seconds under two minutes, else minutes") {
      def waited(d: FiniteDuration) = Delegated.said(run, Delegated.Waiting(turn, d))
      def told(age: String) = Outcome.Failed(
        s"The run scratch/fix-parse has not started yet: it has waited $age for its machine. " +
          "Starting it again would start a second run."
      )
      assert(waited(45.seconds) == told("45 seconds"))
      assert(waited(1.second) == told("1 second"))
      assert(waited(119.seconds) == told("119 seconds"))
      assert(waited(150.seconds) == told("2 minutes"))
    }
    test("a status of no run of the caller's says there is none to report, and why") {
      assert(
        Delegated.said(run, Delegated.Unspawned("no run of that name is yours")) ==
          Outcome.Failed(
            "There is no run scratch/fix-parse to report: no run of that name is yours."
          )
      )
    }
    test("a failed run's status says its work so far is on its branch, naming no branch") {
      assert(
        Delegated.said(run, Delegated.Failed(turn, Delegated.Why.Unfinished)) == Outcome.Failed(
          "The run scratch/fix-parse ended without a reply. If it committed anything, its work " +
            "so far is on its branch."
        )
      )
    }
    test(
      "a run whose turn failed is told why by its kind, in grit's words; any other failure is told bare"
    ) {
      val branch = " If it committed anything, its work so far is on its branch."
      def told(why: Delegated.Why): Outcome = Delegated.said(run, Delegated.Failed(turn, why))
      (
        FailureKind.values.toVector.map(k => told(Delegated.Why.Failed(k))),
        Vector(
          Delegated.Why.Unfinished,
          Delegated.Why.Silent,
          Delegated.Why.Unworded,
          Delegated.Why.Unreadable
        ).map(told)
      ) ==> (
        Vector(
          "grit could not draw its context window.",
          "its model call failed.",
          "grit could not read or write its records.",
          "its tools changed while it ran, as a redeploy can change them.",
          "no model this deployment uses is cleared for its conversation.",
          "the model's output ran out on thinking. Give it a smaller task; the same brief is " +
            "likely to run out again.",
          "its type is not declared in this deployment.",
          "it reached its spend cap."
        ).map(c => Outcome.Failed(s"The run scratch/fix-parse ended without a reply: $c$branch")),
        Vector.fill(4)(Outcome.Failed(s"The run scratch/fix-parse ended without a reply.$branch"))
      )
    }
    test(
      "findings for a run still working, or one that has had its turns, are worded as the run is named"
    ) {
      (
        Delegated.continued(run.work, Delegated.Unanswered(turn)),
        Delegated.continued(run.work, Delegated.OverLimit(3)),
        Delegated.stillWorking(Delegated.written(run)),
        Delegated.hadTurns(Delegated.written(run), 3)
      ) ==> (
        Outcome.Failed("The run fix-parse is still working; send findings once it has replied."),
        Outcome.Failed("The run fix-parse has had its 3 turns; it takes no more."),
        "scratch/fix-parse is still working; send findings once it has replied.",
        "scratch/fix-parse has had its 3 turns; it takes no more."
      )
    }
  }
}
