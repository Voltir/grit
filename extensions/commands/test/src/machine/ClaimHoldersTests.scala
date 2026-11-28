package grit.commands.machine

import grit.core.either.Got.got
import grit.core.host.MachineName
import grit.core.id.{AgentType, ClaimHolder, Harness, HolderForm, SessionId}
import grit.core.place.Directory

import utest.*

/** [[ClaimHolders.of]]: the holder a session or an agent it starts works as, readable and total. */
object ClaimHoldersTests extends TestSuite {

  private val Desktop = got(MachineName.of("desktop"))
  private val Grit = got(Directory.of("/work/grit"))
  private val Session = got(Harness.of("made-up").flatMap(SessionId.of(_, "s-1")))

  private def holder(
      machine: MachineName = Desktop,
      dir: Directory = Grit,
      agent: Option[ClaimHolders.Agent] = None
  ): String = ClaimHolder.value(ClaimHolders.of(machine, dir, agent))

  val tests = Tests {
    test("a session's holder is its machine, then its directory's last segment and hash") {
      Vector(
        holder(),
        holder(machine = got(MachineName.of("laptop"))),
        holder(dir = got(Directory.of("/home/nick/Projects/Grit Worktree"))),
        holder(dir = got(Directory.of("/")))
      ) ==> Vector(
        "desktop/grit-dcfe7476",
        "laptop/grit-dcfe7476",
        "desktop/grit-worktree-403a8737",
        "desktop/8a5edab2"
      )
    }

    test(
      "a holder reads back as a session's, or as the agent type it was given, none when hashed"
    ) {
      Vector(None, Some("coder-opus"), Some("Plan Mode"), Some("coder-")).map(t =>
        ClaimHolder.form(ClaimHolders.of(Desktop, Grit, t.map(ClaimHolders.Agent(_, Session))))
      ) ==> Vector(
        HolderForm.Session,
        HolderForm.Agent(Some(got(AgentType.of("coder-opus")))),
        HolderForm.Agent(None),
        HolderForm.Agent(None)
      )
    }
    test(
      "an agent's holder adds its type, by its own hash when slugging changed it, and its starting session's hash"
    ) {
      Vector("coder-opus", "Plan Mode", "日本").map(t =>
        holder(agent = Some(ClaimHolders.Agent(t, Session)))
      ) ==> Vector(
        "desktop/grit-dcfe7476/coder-opus/5704e74050f4",
        "desktop/grit-dcfe7476/plan-mode-412d7e24/5704e74050f4",
        "desktop/grit-dcfe7476/cf2abf0c/5704e74050f4"
      )
    }

    test("a type written as another's hashed form is hashed itself, so the two holders differ") {
      Vector("Plan Mode", "plan-mode-412d7e24", "", "e3b0c442").map(t =>
        holder(agent = Some(ClaimHolders.Agent(t, Session)))
      ) ==> Vector(
        "desktop/grit-dcfe7476/plan-mode-412d7e24/5704e74050f4",
        "desktop/grit-dcfe7476/plan-mode-412d7e24-ceee9634/5704e74050f4",
        "desktop/grit-dcfe7476/e3b0c442/5704e74050f4",
        "desktop/grit-dcfe7476/e3b0c442-ead31da8/5704e74050f4"
      )
    }

    test("the longest inputs give a holder that fits, each part cut to its slug's length") {
      val longest = holder(
        got(MachineName.of("w" * MachineName.Longest)),
        got(Directory.of("/" + "d" * 200)),
        Some(
          ClaimHolders.Agent(
            "t" * 300,
            got(SessionId.of(got(Harness.of("h" * Harness.Longest)), "s" * SessionId.Longest))
          )
        )
      )
      longest.split('/').toVector.map(_.length) ==>
        Vector(MachineName.Longest, ClaimHolders.Slugged + 9, ClaimHolders.Slugged + 9, 12)
    }
  }
}
