package grit.core.place

import utest.*

object BranchPrefixTests extends TestSuite {

  private def prefix(s: String): BranchPrefix =
    BranchPrefix.of(s).fold(e => throw new java.lang.AssertionError(e), identity)

  private def work(s: String): WorkName =
    WorkName.of(s).fold(e => throw new java.lang.AssertionError(e), identity)

  val tests = Tests {
    test(
      "a prefix is a lowercase letter, then at most 15 lowercase letters, digits or -; empty, upper case, a leading digit, 17 characters or a / are refused"
    ) {
      (
        Vector("grit", "agent", "a" * 16).map(s => BranchPrefix.of(s).map(BranchPrefix.value)),
        Vector("", "Agent", "1agent", "a" * 17, "agent/x").map(
          BranchPrefix.of(_).map(BranchPrefix.value)
        )
      ) ==> (
        Vector(Right("grit"), Right("agent"), Right("a" * 16)),
        Vector(
          Left("a branch prefix is empty"),
          Left("a branch prefix holds 'A', not a lowercase letter, a digit or '-': Agent"),
          Left("a branch prefix starts with a digit: 1agent"),
          Left(s"a branch prefix is over 16 characters: ${"a" * 17}"),
          Left("a branch prefix holds '/', not a lowercase letter, a digit or '-': agent/x")
        )
      )
    }

    test("a run's branch sits under its prefix, and a ref is read as a run only under it") {
      val agent = prefix("agent")
      (
        BranchPrefix.branch(agent, work("x")),
        BranchPrefix.branch(BranchPrefix.Grit, work("x")),
        BranchPrefix.refs(agent),
        BranchPrefix.work(agent, "refs/heads/agent/x"),
        BranchPrefix.work(agent, "refs/heads/grit/x"),
        BranchPrefix.work(agent, "refs/heads/agentx/y"),
        BranchPrefix.work(agent, "refs/heads/agent/X")
      ) ==> ("agent/x", "grit/x", "refs/heads/agent/", Some(work("x")), None, None, None)
    }
  }
}
