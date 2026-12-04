package grit.dbos.engine

import java.util.concurrent.atomic.AtomicBoolean
import javax.sql.DataSource

import scala.concurrent.duration.*
import scala.util.Using
import scala.util.control.NonFatal

import dev.dbos.transact.DBOS
import dev.dbos.transact.database.signal.SignalKey

/** [[DBOS.shutdown]], without waiting out its notification listener. DBOS 1.2 stops that
  * listener by flagging it and joining its thread, which sits in a one-second
  * `getNotifications` an interrupt does not end, so every shutdown took up to a second. While
  * the shutdown runs, a notice on one of the channels it listens to, sent every
  * [[WakeEvery]], wakes it to see the flag. The notice names no workflow, so the listener
  * raises a signal nothing waits for. Should DBOS stop listening there, the notices go unread
  * and shutdown takes its second again: slower, never wrong.
  */
private[dbos] object DbosShutdown {

  /** How often a notice is sent while the shutdown runs. */
  val WakeEvery: FiniteDuration = 20.millis

  /** Shuts `dbos` down, sending the notices over connections from `notices`, a data source on
    * the same database that is still open; a notice that cannot be sent is skipped.
    */
  def apply(dbos: DBOS, notices: DataSource): Unit = {
    val done = new AtomicBoolean(false)
    val waker = new Thread(() =>
      while (!done.get()) {
        try
          Using.resource(notices.getConnection()) { c =>
            Using.resource(c.createStatement())(
              _.execute(s"NOTIFY ${SignalKey.STREAMS_CHANNEL}, 'grit-shutdown'")
            )
          }
        catch { case NonFatal(_) => () }
        try Thread.sleep(WakeEvery.toMillis)
        catch { case _: InterruptedException => done.set(true) }
      }
    )
    waker.setName("grit-dbos-shutdown")
    waker.setDaemon(true)
    waker.start()
    // Not joined: a waker held up in getConnection (a pool exhausted or closing) must not hold
    // up the stop, and once flagged it sends at most one more notice, which fails harmlessly
    // when the source has closed.
    try dbos.shutdown()
    finally {
      done.set(true)
      waker.interrupt()
    }
  }
}
