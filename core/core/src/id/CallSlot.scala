package grit.core.id

/** A tool call's place in its turn's loop: call `index` (from 0) of the reply to round
  * `round` (from 0) of `turn`. Neither is negative.
  */
final case class CallSlot private (turn: TurnRef, round: Int, index: Int) {

  /** `tool:{workflow}:{round}:{index}`: the call's request key and its message topic. A stored
    * and wire form: a request row is keyed by it, and a turn waits on it.
    */
  def key: String = s"tool:${WorkflowId.value(turn.workflowId)}:$round:$index"
}

object CallSlot {

  /** Call `index` of round `round`'s reply in `turn`; `None` when either is negative, or
    * `round` is [[Ending]]'s, a turn's own call's ([[ending]]).
    */
  def of(turn: TurnRef, round: Int, index: Int): Option[CallSlot] =
    Option.when(round >= 0 && round < Ending && index >= 0)(CallSlot(turn, round, index))

  /** The round of a turn's own call once its loop is done: `Int.MaxValue`, which [[of]] gives
    * no loop's call.
    */
  val Ending: Int = Int.MaxValue

  /** `turn`'s own call once its loop is done, the first of round [[Ending]]: grit's, never a
    * model's (`grit.core.edge.BranchRequest`).
    */
  def ending(turn: TurnRef): CallSlot = CallSlot(turn, Ending, 0)

  /** The slot whose [[CallSlot.key]] is `key`; `None` when `key` is no slot's. */
  def read(key: String): Option[CallSlot] =
    key.split(':') match {
      case Array("tool", conversation, seq, round, index) =>
        for {
          turn <- TurnRef.fromWorkflowId(WorkflowId(s"$conversation:$seq"))
          r <- round.toIntOption
          i <- index.toIntOption
          slot <- if (r == Ending && i == 0) Some(ending(turn)) else of(turn, r, i)
        } yield slot
      case _ => None
    }
}
