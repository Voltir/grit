package grit.core.edge

import grit.core.act.{Delegated, Delegation}
import grit.core.agent.SubagentFixtures.{coder, coding, ok, scholar, scratch, services, subagent}
import grit.core.agent.Subagents
import grit.core.host.Argv
import grit.core.id.AgentType
import grit.core.identity.TestAccounts
import grit.core.place.{Repository, WorkName}
import grit.core.store.{Origin, WentOn}
import grit.core.visibility.Integrity

import utest.*

/** What an edge's run is, or why it is refused, before anything is recorded
  * ([[EdgeSpawns.asked]]).
  */
object EdgeSpawnsTests extends TestSuite {

  private val ana = TestAccounts.account("task:ana-edge-spawns")
  private val bo = TestAccounts.account("task:bo-edge-spawns")

  private val types = ok(
    Subagents.of(
      Vector(
        ok(subagent(coder, coding, Integrity.WritesOut)),
        ok(subagent(scholar, services, Integrity.Outside))
      )
    )
  )

  private def asked(
      agent: grit.core.id.AgentType = coder,
      believed: Integrity = Integrity.WritesOut,
      hosted: Set[grit.core.place.Repository] = Set(scratch),
      run: Option[WorkName] = None,
      by: grit.core.identity.Account = ana,
      brief: String = "Fix the typo.",
      check: Option[Argv] = None
  ) = EdgeSpawns.asked(types, hosted, by, believed, agent, brief, check, run).map(_._1)

  val tests = Tests {
    test("a type not declared, or one that is not a coding type, is Unspawned, saying which") {
      (asked(agent = ok(grit.core.id.AgentType.of("poet"))), asked(agent = scholar)) ==> (
        Left(Delegated.Unspawned("no subagent of the type poet is declared")),
        Left(
          Delegated.Unspawned(
            "the type scholar is not a coding type: an edge starts coding runs alone"
          )
        )
      )
    }

    test(
      "a brief believed below its type's need is refused Below; a repository not hosted, NotWorking"
    ) {
      (asked(believed = Integrity.Outside), asked(hosted = Set.empty)) ==> (
        Left(Delegated.Refused(Delegation.Refused.Below(Integrity.WritesOut, Integrity.Outside))),
        Left(Delegated.Refused(Delegation.Refused.NotWorking(scratch)))
      )
    }

    test(
      "a check its type's allowlist permits is taken; any other is refused Unlisted, naming it"
    ) {
      val listed = ok(Argv.of("git", "status"))
      val unlisted = ok(Argv.of("sh", "-c", "git status"))
      (asked(check = Some(listed)).isRight, asked(check = Some(unlisted))) ==> (
        true,
        Left(Delegated.Refused(Delegation.Refused.Unlisted(unlisted)))
      )
    }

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
            EdgeSpawns.asked(
              mixed,
              hosted,
              ana,
              Integrity.WritesOut,
              agent,
              "Fix it.",
              None,
              None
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

    test(
      "a run is in its type's repository, named as asked, or else for its account and brief alike each time"
    ) {
      val fix = ok(WorkName.of("fix-a"))
      (
        asked(run = Some(fix)),
        asked() == asked(),
        asked() == asked(by = bo),
        asked() == asked(brief = "Fix the other typo.")
      ) ==> (Right(Origin.Work(scratch, fix)), true, false, false)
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
