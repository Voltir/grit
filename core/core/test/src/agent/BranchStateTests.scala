package grit.core.agent

import grit.core.agent.SubagentFixtures.ok
import grit.core.place.WorkName
import grit.core.store.{Acceptance, CheckoutState, WentOn}

import utest.*

/** A branch state's stored form ([[BranchState.json]]) and its bound. */
object BranchStateTests extends TestSuite {

  private val run = ok(WorkName.of("fix-typo"))
  private val diff = CheckoutState.Diff.of(
    "origin/main",
    " README.md | 2 +-\n 1 file changed, 1 insertion(+), 1 deletion(-)",
    Vector("notes.txt"),
    0
  )
  private val command = ok(WentOn.Command.of("./mill grit.core.test"))

  val tests = Tests {
    test("each verdict, with a diff or none, is stored and read back as it was") {
      val states = Vector(
        BranchState(run, Some(diff), Some(Acceptance.Passed)),
        BranchState(
          run,
          None,
          Some(Acceptance.Failed(WentOn.failed(command, Some(1), "1 failed")))
        ),
        BranchState(run, Some(diff), Some(Acceptance.Failed(WentOn.failed(command, None, "")))),
        BranchState(run, None, Some(Acceptance.Unrun("the guard refused it"))),
        BranchState(run, Some(diff), None)
      )
      states.map(s => BranchState.read(ujson.read(ujson.write(BranchState.json(s))))) ==>
        states.map(Right(_))
    }

    test("its branch is grit/ and its run's name") {
      BranchState(run, None, None).branch ==> "grit/fix-typo"
    }

    test("the largest state its parts can hold is stored within MostBytes") {
      // Each part at its bound, in characters that JSON writes as they are.
      val stat = (("x" * 100 + "\n") * 40).take(CheckoutState.StatBytes)
      val untracked = Vector.fill(CheckoutState.UntrackedFiles)("u" * 60)
      val widest = CheckoutState.Diff.of("b" * 300, stat, untracked, 999)
      val failed = WentOn.failed(
        ok(WentOn.Command.of("c" * WentOn.CommandBytes)),
        Some(1),
        ("t" * 79 + "\n") * 100
      )
      val run = ok(WorkName.of("r" * 40))
      val sizes = Vector(
        BranchState(run, Some(widest), Some(Acceptance.Failed(failed))),
        BranchState(run, Some(widest), Some(Acceptance.unrun("refused " * 2000)))
      ).map(s => ujson.write(BranchState.json(s)).getBytes("UTF-8").length)
      assert(sizes.forall(_ <= BranchState.MostBytes))
    }
  }
}
