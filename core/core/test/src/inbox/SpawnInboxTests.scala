package grit.core.inbox

import grit.core.act.{Delegated, Delegation}
import grit.core.agent.SubagentFixtures.{coder, coding, ok, scholar, scratch, services, subagent}
import grit.core.agent.{Subagents, WorkBrief}
import grit.core.host.Argv
import grit.core.id.AgentType
import grit.core.place.{Repository, WorkName}
import grit.core.store.Origin
import grit.core.visibility.Integrity

import utest.*

/** What a run of work is, or why it is refused, before anything is read or recorded
  * ([[SpawnInbox.runOf]]).
  */
object SpawnInboxTests extends TestSuite {

  private val types = ok(
    Subagents.of(
      Vector(
        ok(subagent(coder, coding, Integrity.WritesOut)),
        ok(subagent(scholar, services, Integrity.Outside))
      )
    )
  )

  private val fixA = ok(WorkName.of("fix-a"))

  private def asked(
      agent: AgentType = coder,
      believed: Integrity = Integrity.WritesOut,
      hosted: Set[Repository] = Set(scratch),
      check: Option[Argv] = None
  ) = SpawnInbox
    .runOf(types, hosted, believed, WorkBrief(agent, fixA, "Fix the typo.", check))

  val tests = Tests {
    test("a type not declared, or one that is not a coding type, is Unspawned, saying which") {
      (asked(agent = ok(grit.core.id.AgentType.of("poet"))), asked(agent = scholar)) ==> (
        Left(Delegated.Unspawned("no subagent of the type poet is declared")),
        Left(
          Delegated.Unspawned(
            "the type scholar is not a coding type: a run of work is of a coding type alone"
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
      (asked(check = Some(listed)).map(_.asked.check), asked(check = Some(unlisted))) ==> (
        Right(Some(listed)),
        Left(Delegated.Refused(Delegation.Refused.Unlisted(unlisted)))
      )
    }

    test("a run is in its type's repository, under the name asked") {
      asked().map(_.run) ==> Right(Origin.Work(scratch, fixA))
    }
  }
}
