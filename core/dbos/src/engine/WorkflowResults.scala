package grit.dbos.engine

import scala.annotation.tailrec
import scala.concurrent.duration.*

import grit.core.id.WorkflowId

import dev.dbos.transact.DBOSClient

/** A workflow's result read through a [[DBOSClient]] once it has ended. DBOS's own
  * `getResult` reads the status once a second (`SystemDatabase.DB_POLLING_INTERVAL`, fixed in
  * DBOS 1.2), so a workflow that ends just after a read is seen up to a second late; these
  * read it every [[PollEvery]].
  */
private[engine] object WorkflowResults {

  /** How often a wait reads whether its workflow has ended: one indexed status read each time,
    * and at most this long past the workflow's end before the wait sees it.
    */
  val PollEvery: FiniteDuration = 50.millis

  /** Whether `id` has ended; a status not yet readable is waited on like one still running. */
  def ended(client: DBOSClient, id: WorkflowId): Boolean =
    client.getWorkflowStatus(WorkflowId.value(id)).map(!_.status().isActive).orElse(false)

  /** `id`'s output once it has ended, however long that takes; throws what it threw, and
    * [[InterruptedException]] when the waiting thread is interrupted.
    */
  def awaited(client: DBOSClient, id: WorkflowId): String = {
    @tailrec def poll(): Unit =
      if (!ended(client, id)) {
        Thread.sleep(PollEvery.toMillis)
        poll()
      }
    poll()
    client.retrieveWorkflow[String, Exception](WorkflowId.value(id)).getResult()
  }
}
