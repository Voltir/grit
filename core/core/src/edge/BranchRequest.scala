package grit.core.edge

import grit.core.agent.BranchState
import grit.core.host.Argv
import grit.core.id.{CallSlot, TurnRef, TurnSeq}
import grit.core.store.{CheckoutState, Conversation, PayloadJson, StoreError, Tx}
import grit.core.tool.{Outcome, ToolName}
import grit.core.visibility.{Facts, Item}

/** grit's own hosted call for a coding run's branch, made as each turn of it ends
  * (`branch_state`): offered to no model; its edge commits what the run's copy left uncommitted
  * to the run's branch first, and its request's answer holds the [[BranchState]] as its facts.
  */
object BranchRequest {

  /** `branch_state`. */
  val Tool: ToolName = ToolName("branch_state")

  /** `turn`'s call: [[CallSlot.ending]]. */
  def slot(turn: TurnRef): CallSlot = CallSlot.ending(turn)

  /** The call's arguments: `{"check":[words]}` for a run with a check, else `{}`. */
  def arguments(check: Option[Argv]): ujson.Obj = {
    val o = ujson.Obj()
    check.foreach(c => o("check") = PayloadJson.writeArgv(c))
    o
  }

  /** The check `arguments` name, or why they don't read. */
  def checkOf(arguments: ujson.Value): Either[String, Option[Argv]] =
    arguments match {
      case o: ujson.Obj =>
        o.value.get("check").fold(Right(None))(PayloadJson.readArgv(_).map(Some(_)))
      case _ => Left("the arguments are not an object")
    }

  /** `state` as its edge answers it: a line naming its branch, the state its facts. */
  def answer(state: BranchState): Outcome =
    Outcome.Done(s"${state.branch} read.", facts = Some(Facts.of(BranchState.json(state))))

  /** What a continuation after findings carries of `state`, a run's branch as its turn ended: its
    * diff, and nothing of its check, as `grit work` carries one for findings
    * ([[grit.core.store.WentOn.Findings]]); [[grit.core.store.CheckoutState.Unread]] when git
    * read no diff.
    */
  def checkout(state: BranchState): CheckoutState = CheckoutState(state.diff, None)

  /** What turn `seq` of `in` was answered with for its branch, as this transaction may read it;
    * `None` when the transaction's clearance does not read `in`'s room at its label (the test a
    * child's reply is `Unread` by, `grit.core.inbox.SpawnInbox.reply`), when no request was made
    * under its slot (a type that codes nowhere, a turn that ended before its offer), when none
    * was answered, or when the answer holds no branch state.
    */
  def read(requests: ToolRequests, in: Conversation, seq: TurnSeq)(using
      tx: Tx^
  ): Either[StoreError, Option[BranchState]] =
    if (!Tx.clearance(tx).reads(Item.InRoom(in.origin.room), in.label)) Right(None)
    else {
      val at = slot(TurnRef(in.id, seq))
      requests.made(at).flatMap {
        case false => Right(None)
        case true =>
          requests
            .answered(at)
            .map(_.flatMap {
              case Outcome.Done(_, _, _, _, Some(facts)) => BranchState.read(facts.json).toOption
              case _ => None
            })
      }
    }
}
