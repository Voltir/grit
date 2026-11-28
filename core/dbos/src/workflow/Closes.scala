package grit.dbos.workflow

import grit.core.id.{CloseRef, ConversationId, WorkflowId}

import dev.dbos.transact.EnqueueOptions
import dev.dbos.transact.workflow.QueueName

/** How a close is known to DBOS: the workflow it runs as, on its machine's turns queue under its
  * conversation's partition, so DBOS never runs it beside a turn of the same conversation:
  * it waits behind one that is running, and runs after it.
  */
object Closes {

  private[dbos] val WorkflowName = "close"

  /** How `attempt` is enqueued: under its workflow id, on `queue`, its conversation's
    * ([[Turns.queueOf]]), partitioned by its conversation.
    */
  def enqueueOptions(attempt: CloseRef, queue: QueueName): EnqueueOptions =
    new EnqueueOptions(WorkflowName, DurableWorkflow.ClassName, queue)
      .withWorkflowId(WorkflowId.value(attempt.workflowId))
      .withQueuePartitionKey(ConversationId.value(attempt.period.conversationId))
}
