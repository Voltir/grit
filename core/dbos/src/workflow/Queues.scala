package grit.dbos.workflow

import scala.concurrent.duration.*

import dev.dbos.transact.workflow.QueueOptions

/** What every grit queue is registered with, before its own limits. */
private[dbos] object Queues {

  /** How often an executor looks for work on each queue it listens to: one dequeue query per
    * queue each time, and at most this long between a workflow's enqueue and its start on an
    * idle queue. DBOS's default is a second (Nick, 2026-12-04: 100 ms in production and
    * tests alike).
    */
  val PollEvery: FiniteDuration = 100.millis

  /** A queue's options, polled every [[PollEvery]] and otherwise DBOS's defaults. */
  def options: QueueOptions =
    new QueueOptions().withPollingInterval(java.time.Duration.ofMillis(PollEvery.toMillis))
}
