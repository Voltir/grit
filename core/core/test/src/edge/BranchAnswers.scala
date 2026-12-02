package grit.core.edge

import grit.core.agent.BranchState
import grit.core.id.{PrincipalId, TurnRef}
import grit.core.place.Place
import grit.core.tool.Retry
import grit.dbos.sql.TestTx

/** Answers a branch call as the edge at its place would. */
object BranchAnswers {

  /** Answers `edges`' call for `child`'s branch, at `at`, with `state`: registered, dispatched,
    * claimed and answered, failing the test when no edge of `at` claims or answers it.
    */
  def answer(edges: InMemoryEdges, child: TurnRef, at: Place, state: BranchState): Unit = {
    val reg = edges.register(Set(at))
    val q = ToolRequest(
      BranchRequest.slot(child),
      ToolRequest.Protocol,
      child.conversationId,
      at,
      PrincipalId.Local,
      BranchRequest.Tool,
      Permit.Free,
      Retry.Rerun,
      BranchRequest.arguments(None),
      Set.empty,
      None,
      TestTx.atPublic
    )
    val _ = edges.dispatch(Vector(q))(using TestTx.fake)
    if (!edges.claimAs(reg, q)) {
      sys.error(s"no edge of ${reg.edge} claims ${q.slot.key}")
    }
    if (!edges.answerAs(reg, q.slot, BranchRequest.answer(state))) {
      sys.error(s"no edge of ${reg.edge} answers ${q.slot.key}")
    }
  }
}
