package grit.dbos.engine

import java.sql.Connection

import scala.concurrent.duration.FiniteDuration
import scala.util.Using
import scala.util.control.NonFatal

import grit.dbos.sql.DbConfig

/** A session advisory lock under `key`, on a connection of its own until closed, beating
  * every `beat`: a beat that fails means the lock is lost.
  */
private[engine] final class AdvisoryLock private (
    /** The lock's own connection, for what its holder writes beside it. */
    val connection: Connection,
    key: Long,
    val beat: FiniteDuration
) extends caps.SharedCapability,
      AutoCloseable {

  /** Whether this connection still holds the lock: false once the connection has failed or
    * its session has ended.
    */
  def beatOnce(): Boolean =
    try
      Using.resource(
        connection.prepareStatement(
          """SELECT EXISTS (SELECT 1 FROM pg_locks WHERE locktype = 'advisory' AND granted
            |   AND pid = pg_backend_pid() AND classid = ? AND objid = ? AND objsubid = 1)""".stripMargin
        )
      ) { ps =>
        ps.setLong(1, key >>> 32)
        ps.setLong(2, key & 0xffffffffL)
        Using.resource(ps.executeQuery())(rs => rs.next() && rs.getBoolean(1))
      }
    catch { case NonFatal(_) => false }

  /** Releases the lock, then closes its connection. */
  def close(): Unit =
    try {
      // Closing the connection alone frees the lock only when the server has ended the session,
      // which it does after the client has gone: a holder opened straight after could find
      // it still held. Unlocking first frees it before close returns. On a connection already
      // dead the unlock fails, and the session's end has freed the lock anyway.
      try
        Using.resource(connection.prepareStatement("SELECT pg_advisory_unlock(?)")) { ps =>
          ps.setLong(1, key)
          Using.resource(ps.executeQuery())(_ => ())
        }
      catch { case NonFatal(_) => () }
      connection.close()
    } catch { case NonFatal(_) => () }
}

private[engine] object AdvisoryLock {

  /** The lock under `key` on the database `config` names, on a connection named `name` in
    * `pg_stat_activity`. `Held`, naming no holder, when another session has it; `Unreachable`
    * when the database cannot be reached.
    */
  def take(
      config: DbConfig,
      key: Long,
      name: String,
      beat: FiniteDuration
  ): Either[NotTaken, AdvisoryLock^] =
    try {
      val conn = config.connect(name)
      try {
        val got = Using.resource(conn.prepareStatement("SELECT pg_try_advisory_lock(?)")) { ps =>
          ps.setLong(1, key)
          Using.resource(ps.executeQuery())(rs => rs.next() && rs.getBoolean(1))
        }
        if (got) Right(new AdvisoryLock(conn, key, beat))
        else {
          conn.close()
          Left(NotTaken.Held(None))
        }
      } catch {
        case NonFatal(e) =>
          conn.close()
          throw e
      }
    } catch {
      case NonFatal(e) => Left(NotTaken.Unreachable(Option(e.getMessage).getOrElse(e.toString)))
    }
}
