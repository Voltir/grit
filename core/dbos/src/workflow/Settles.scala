package grit.dbos.workflow

import grit.core.id.{ConversationId, SettleRef, WorkflowId}

import dev.dbos.transact.EnqueueOptions
import dev.dbos.transact.workflow.QueueName

/** How a settle is known to DBOS: the workflow it runs as, on its machine's turns queue under its
  * conversation's partition, as a close is ([[Closes]]), so it never runs beside a turn of
  * the same conversation.
  */
object Settles {

  private[dbos] val WorkflowName = "settle"

  /** How `question` is enqueued: under its workflow id, on `queue`, its conversation's
    * ([[Turns.queueOf]]), partitioned by its conversation.
    */
  def enqueueOptions(question: SettleRef, queue: QueueName): EnqueueOptions =
    new EnqueueOptions(WorkflowName, DurableWorkflow.ClassName, queue)
      .withWorkflowId(WorkflowId.value(question.workflowId))
      .withQueuePartitionKey(ConversationId.value(question.period.conversationId))
}
