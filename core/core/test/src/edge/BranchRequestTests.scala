package grit.core.edge

import grit.core.agent.BranchState
import grit.core.agent.SubagentFixtures.{ok, scratch}
import grit.core.host.Argv
import grit.core.id.{CallSlot, ConversationId, PrincipalId, TurnRef, TurnSeq}
import grit.core.identity.TestAccounts
import grit.core.place.WorkName
import grit.core.store.{Acceptance, Conversation, Origin}
import grit.core.tool.{Outcome, Retry}
import grit.core.visibility.{Clearance, Label, Level}
import grit.dbos.sql.TestTx

import utest.*

/** grit's own call for a coding run's branch: its slot, its arguments, and its answer read back
  * as the reader's transaction may read it ([[BranchRequest]]).
  */
object BranchRequestTests extends TestSuite {

  private val internal = Label.at(Level.Internal)
  private val run = ok(WorkName.of("fix-typo"))
  private val in = Conversation(
    ConversationId("c-run"),
    Origin.Work(scratch, run),
    TestAccounts.account("task:ana-branch"),
    java.time.Instant.EPOCH,
    internal
  )
  private val turn = TurnRef(in.id, TurnSeq.First)
  private val state =
    BranchState(run, grit.core.place.BranchPrefix.Grit, None, Some(Acceptance.Passed))

  private val cleared = TestTx.fake(Clearance.of(internal))
  private val below = TestTx.fake(Clearance.of(Label.Public))

  /** Requests holding `turn`'s branch call, answered with `answer` when given. */
  private def requests(answer: Option[Outcome]): InMemoryEdges = {
    val edges = new InMemoryEdges
    val at = in.origin.place
    val reg = edges.register(Set(at))
    val q = ToolRequest(
      BranchRequest.slot(turn),
      ToolRequest.Protocol,
      in.id,
      at,
      PrincipalId.Local,
      BranchRequest.Tool,
      Permit.Free,
      Retry.Rerun,
      BranchRequest.arguments(None),
      Set.empty,
      None,
      TestTx.classified(internal)
    )
    val _ = edges.dispatch(Vector(q))(using cleared)
    answer.foreach { o =>
      val _ = (edges.claimAs(reg, q), edges.answerAs(reg, q.slot, o))
    }
    edges
  }

  private def read(edges: InMemoryEdges, tx: grit.core.store.Tx) =
    BranchRequest.read(edges, in, turn.turnSeq)(using tx)

  val tests = Tests {
    test("a turn's branch call is its own slot, which no loop's call can take, and reads back") {
      val slot = BranchRequest.slot(turn)
      (
        CallSlot.of(turn, slot.round, slot.index),
        CallSlot.read(slot.key),
        CallSlot.of(turn, slot.round - 1, 0).isDefined
      ) ==> (None, Some(slot), true)
    }

    test("a run's check goes as its words and reads back; a call without one names none") {
      val check = ok(Argv.of("./mill", "grit.core.test"))
      (
        BranchRequest.checkOf(BranchRequest.arguments(Some(check))),
        BranchRequest.checkOf(BranchRequest.arguments(None)),
        BranchRequest.checkOf(ujson.Obj("check" -> "./mill")).isLeft
      ) ==> (Right(Some(check)), Right(None), true)
    }

    test("an answered call is read back as its branch state by a reader of the run's room") {
      read(requests(Some(BranchRequest.answer(state))), cleared) ==> Right(Some(state))
    }

    test(
      "a reader below the run's room, a call not made, unanswered, or answered without a state, reads none"
    ) {
      (
        read(requests(Some(BranchRequest.answer(state))), below),
        read(new InMemoryEdges, cleared),
        read(requests(None), cleared),
        read(requests(Some(Outcome.Failed("no copy"))), cleared)
      ) ==> (Right(None), Right(None), Right(None), Right(None))
    }
  }
}
