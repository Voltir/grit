package grit.core.edge

import grit.core.act.{Delegated, Delegation}
import grit.core.agent.SubagentFixtures.{coder, coding, ok, scholar, scratch, services, subagent}
import grit.core.agent.{Subagents, WorkBrief}
import grit.core.id.AgentType
import grit.core.identity.TestAccounts
import grit.core.inbox.SpawnInbox
import grit.core.place.{Repository, WorkName}
import grit.core.store.{Origin, WentOn}
import grit.core.visibility.Integrity

import utest.*

/** Which coding types an edge lists, and an edge built without runs. */
object EdgeSpawnsTests extends TestSuite {

  private val ana = TestAccounts.account("task:ana-edge-spawns")

  val tests = Tests {
    test(
      "a type is listed as coding exactly when asking for it is refused neither Unspawned nor NotWorking"
    ) {
      val other = ok(Repository.of("other"))
      val elsewhere = ok(AgentType.of("elsewhere"))
      val poet = ok(AgentType.of("poet"))
      val mixed = ok(
        Subagents.of(
          Vector(
            ok(subagent(coder, coding, Integrity.WritesOut)),
            ok(subagent(elsewhere, coding.copy(repository = other), Integrity.WritesOut)),
            ok(subagent(scholar, services, Integrity.Outside))
          )
        )
      )
      for (hosted <- Vector(Set(scratch), Set(scratch, other), Set.empty[Repository])) {
        val listed = EdgeSpawns.codingOf(mixed, hosted)
        for (agent <- Vector(coder, elsewhere, scholar, poet)) {
          val startable =
            SpawnInbox.runOf(
              mixed,
              hosted,
              Integrity.WritesOut,
              WorkBrief(agent, ok(WorkName.of("fix-it")), "Fix it.", None)
            ) match {
              case Left(Delegated.Unspawned(_)) => false
              case Left(Delegated.Refused(Delegation.Refused.NotWorking(_))) => false
              case _ => true
            }
          assert(listed.exists(_._1 == agent) == startable)
        }
      }
      EdgeSpawns.codingOf(mixed, Set(scratch, other)) ==> Vector(
        coder -> scratch,
        elsewhere -> other
      )
    }

    test("an edge built without runs refuses findings, saying so") {
      EdgeSpawns.Refusing.sentBack(
        ana,
        Integrity.WritesOut,
        Origin.Work(scratch, ok(WorkName.of("fix-a"))),
        WentOn.Findings.of("Add a test.").fold(e => throw new java.lang.AssertionError(e), identity)
      ) ==> Left(grit.core.inbox.InboxError.Invalid("this edge was built without runs"))
    }
  }
}
