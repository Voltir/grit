package grit.dbos.workflow

import grit.core.id.{ConversationId, TurnRef, WorkflowId}

import dev.dbos.transact.EnqueueOptions
import dev.dbos.transact.workflow.QueueName

/** How a job's run is known to DBOS (ADR 0029): a turn of its slot's conversation, run as its
  * own workflow, on its machine's turns queue under its conversation's partition, so it never runs
  * beside another turn or the close of that conversation.
  *
  * The engine registers and the inbox enqueues through this one object, so the two cannot name
  * the workflow differently.
  */
object Runs {

  private[dbos] val WorkflowName = "run"

  /** How `turn`, a run, is enqueued: under its workflow id, on `queue`, its conversation's
    * ([[Turns.queueOf]]), partitioned by its conversation.
    */
  def enqueueOptions(turn: TurnRef, queue: QueueName): EnqueueOptions =
    new EnqueueOptions(WorkflowName, DurableWorkflow.ClassName, queue)
      .withWorkflowId(WorkflowId.value(turn.workflowId))
      .withQueuePartitionKey(ConversationId.value(turn.conversationId))
}
