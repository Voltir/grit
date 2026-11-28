package grit.dbos.workflow

import grit.core.host.{MachineName, Machines}
import grit.core.id.{ConversationId, TurnRef, WorkflowId}
import grit.core.store.Origin

import dev.dbos.transact.workflow.QueueName
import dev.dbos.transact.workflow.{QueueConflictResolution, QueueOptions}
import dev.dbos.transact.{DBOSClient, EnqueueOptions}

/** How a turn is known to DBOS: the workflow it runs as, and the queues, one per machine (ADR
  * 0070), each running one turn per conversation at a time, oldest first. DBOS counts running
  * workflows and dequeues per partition key, and the key is the conversation id.
  *
  * The engine registers and an edge enqueues through this one object, so the two cannot
  * name the workflow differently. A mismatch would enqueue fine and fail only on dequeue.
  */
object Turns {

  /** The name DBOS records every turn workflow under. */
  private[dbos] val WorkflowName = "turn"

  /** The engine's machine's queue, whichever machine that is: a name stored since before
    * machines had queues of their own.
    */
  private[dbos] val Queue: QueueName = QueueName.of("turns")

  /** The queue `origin`'s conversation's turns, closes, settles, triages and runs go on under
    * `machines`: `turns` for the engine's machine, `turns-{machine}` for another's; partitioned
    * by conversation either way, so a close never runs beside a turn of its conversation.
    */
  private[dbos] def queueOf(machines: Machines, origin: Origin): QueueName =
    queueOn(machines, machines.of(origin.room))

  /** `machine`'s queue under `machines`, as [[queueOf]] names it. */
  private[dbos] def queueOn(machines: Machines, machine: MachineName): QueueName =
    if (machine == machines.engine) Queue else QueueName.of(s"turns-${MachineName.value(machine)}")

  /** Whether `queue` is named as a turns queue, the engine's or a machine's. */
  private[dbos] def isTurns(queue: String): Boolean =
    queue == Queue.value || queue.startsWith(s"${Queue.value}-")

  /** Every queue [[queueOf]] gives under `machines`. */
  private[dbos] def queuesOf(machines: Machines): Set[QueueName] =
    machines.all.map(queueOn(machines, _))

  /** Writes each queue [[queueOf]] gives under `machines` to DBOS's database as application
    * [[DurableWorkflow.ApplicationName]]'s, replacing the configuration stored there: within
    * each partition one workflow at a time, oldest first; across partitions no limit on the
    * engine's, and on another machine's its run limit. Throws when the database fails, or when
    * another application owns a queue.
    */
  def registerQueues(client: DBOSClient, machines: Machines): Unit =
    machines.all.foreach { m =>
      val partitioned = new QueueOptions().withPartitionConcurrency(1)
      client.registerQueue(
        queueOn(machines, m).value,
        machines.runs.get(m).fold(partitioned)(n => partitioned.withConcurrency(n)),
        QueueConflictResolution.ALWAYS_UPDATE,
        DurableWorkflow.ApplicationName
      )
    }

  /** How an edge enqueues `turn` on `queue`: under its workflow id, partitioned by its
    * conversation.
    */
  def enqueueOptions(turn: TurnRef, queue: QueueName): EnqueueOptions =
    new EnqueueOptions(WorkflowName, DurableWorkflow.ClassName, queue)
      .withWorkflowId(WorkflowId.value(turn.workflowId))
      .withQueuePartitionKey(ConversationId.value(turn.conversationId))
}
