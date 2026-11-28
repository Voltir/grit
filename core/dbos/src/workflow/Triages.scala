package grit.dbos.workflow

import grit.core.id.{ConversationId, TriageRef, WorkflowId}

import dev.dbos.transact.EnqueueOptions
import dev.dbos.transact.workflow.QueueName

/** How a triage is known to DBOS: the workflow it runs as, on its machine's turns queue under its
  * conversation's partition, as a close is ([[Closes]]), so it runs ahead of any close of its
  * conversation enqueued after it.
  */
object Triages {

  private[dbos] val WorkflowName = "triage"

  /** How `triage` is enqueued: under its workflow id, on `queue`, its conversation's
    * ([[Turns.queueOf]]), partitioned by its conversation.
    */
  def enqueueOptions(triage: TriageRef, queue: QueueName): EnqueueOptions =
    new EnqueueOptions(WorkflowName, DurableWorkflow.ClassName, queue)
      .withWorkflowId(WorkflowId.value(triage.workflowId))
      .withQueuePartitionKey(ConversationId.value(triage.period.conversationId))
}
