package grit.dbos.engine

import java.sql.Connection
import java.time.format.DateTimeFormatter
import java.time.{Duration, Instant, ZoneId}
import javax.sql.DataSource

import scala.concurrent.duration.*
import scala.util.Using
import scala.util.control.NonFatal

import grit.core.edge.Holder
import grit.core.host.{MachineName, ProcessIdentity}
import grit.dbos.sql.DbConfig

/** This database's one engine: a session advisory lock held on a connection of its own until
  * [[close]], and a row in `grit.engines` saying whose it is (ADR 0015). The lock is the
  * truth; the row describes it.
  */
final class EngineLock private (lock: AdvisoryLock^) extends caps.SharedCapability, AutoCloseable {

  private val conn: Connection = lock.connection

  /** How often its holder writes its heartbeat. */
  val beat: FiniteDuration = lock.beat

  /** Writes this holder's row: its `identity`, epoch and start, over any row a dead holder
    * left, and appends the start, running `build`, to `grit.engine_starts`, in one statement.
    * Needs the schema; only [[Engine.start]] calls it.
    */
  private[engine] def claim(
      epoch: String,
      identity: ProcessIdentity,
      build: Build
  ): Either[String, Unit] =
    try {
      Using.resource(
        conn.prepareStatement(
          """WITH started AS (
            |  INSERT INTO grit.engine_starts (started_at, machine, pid, epoch, commit, dirty)
            |  VALUES (now(), ?, ?, ?, ?, ?))
            |INSERT INTO grit.engines (slot, machine, pid, backend_pid, epoch, started_at, heartbeat_at)
            |VALUES (true, ?, ?, pg_backend_pid(), ?, now(), now())
            |ON CONFLICT (slot) DO UPDATE SET machine = EXCLUDED.machine, pid = EXCLUDED.pid,
            |  backend_pid = EXCLUDED.backend_pid, epoch = EXCLUDED.epoch,
            |  started_at = EXCLUDED.started_at, heartbeat_at = EXCLUDED.heartbeat_at""".stripMargin
        )
      ) { ps =>
        ps.setString(1, MachineName.value(identity.machine))
        ps.setLong(2, identity.pid)
        ps.setString(3, epoch)
        build match {
          case Build.Known(commit, dirty) =>
            ps.setString(4, commit)
            ps.setBoolean(5, dirty)
          case Build.Unknown =>
            ps.setNull(4, java.sql.Types.VARCHAR)
            ps.setNull(5, java.sql.Types.BOOLEAN)
        }
        ps.setString(6, MachineName.value(identity.machine))
        ps.setLong(7, identity.pid)
        ps.setString(8, epoch)
        ps.executeUpdate()
      }
      Right(())
    } catch { case NonFatal(e) => Left(Option(e.getMessage).getOrElse(e.toString)) }

  /** Writes this holder's heartbeat. False when the lock is lost: the connection failed, or
    * the row is no longer this connection's (another holder took it, or it was deleted).
    */
  private[engine] def beatOnce(): Boolean =
    try
      Using.resource(
        conn.prepareStatement(
          "UPDATE grit.engines SET heartbeat_at = now() WHERE backend_pid = pg_backend_pid()"
        )
      )(_.executeUpdate() == 1)
    catch { case NonFatal(_) => false }

  /** Releases the lock, then closes its connection; its row stays, naming no holder once the
    * lock is free.
    */
  def close(): Unit = lock.close()
}

object EngineLock {

  /** The lock's key, the bytes of `gritengn`. Advisory locks are scoped to their database, so
    * one constant serves every database, and two databases on one server never contend.
    */
  val Key: Long = 0x67726974656e676eL

  /** How often the holder writes its heartbeat, and so the longest a lost lock goes
    * unnoticed: 2 seconds.
    */
  val Beat: FiniteDuration = 2.seconds

  /** The lock on the database `config` names. `Held`, naming the process, when another process
    * has it and has written its row; `HeldUnnamed` when it has not; `Unreachable` when the
    * database cannot be reached. Takes nothing else: the schema is applied by [[Engine.start]].
    */
  private[grit] def take(config: DbConfig): Either[NotTaken, EngineLock^] = take(config, Beat)

  /** [[take]], beating every `beat`: tests use a shorter one. */
  private[engine] def take(config: DbConfig, beat: FiniteDuration): Either[NotTaken, EngineLock^] =
    AdvisoryLock.take(config, Key, "grit-lock", beat) match {
      case Right(lock) => Right(new EngineLock(lock))
      case Left(NotTaken.HeldUnnamed) =>
        val holder =
          try Using.resource(config.connect("grit-lock"))(heldBy)
          catch { case NonFatal(_) => None }
        Left(holder.fold[NotTaken](NotTaken.HeldUnnamed)(NotTaken.Held(_)))
      case Left(unreachable) => Left(unreachable)
    }

  /** The engine holding the lock on `dataSource`'s database; `None` when none holds it, it has
    * not written its row, or the database cannot be read.
    */
  def holder(dataSource: DataSource): Option[Holder] =
    try Using.resource(dataSource.getConnection())(heldBy)
    catch { case NonFatal(_) => None }

  /** The row of the process holding the lock: only a row whose connection holds it, so a row
    * a dead engine left is never named. `None` when there is none, or it cannot be read.
    */
  private def heldBy(conn: Connection): Option[Holder] =
    try
      Using.resource(
        conn.prepareStatement(
          """SELECT e.machine, e.pid, e.epoch, e.started_at, e.heartbeat_at FROM grit.engines e
            |  JOIN pg_locks l ON l.locktype = 'advisory' AND l.granted AND l.pid = e.backend_pid
            |   AND l.classid = ? AND l.objid = ? AND l.objsubid = 1
            | WHERE l.database = (SELECT oid FROM pg_database WHERE datname = current_database())""".stripMargin
        )
      ) { ps =>
        ps.setLong(1, Key >>> 32)
        ps.setLong(2, Key & 0xffffffffL)
        Using.resource(ps.executeQuery()) { rs =>
          Option.when(rs.next())(
            Holder(
              rs.getString(1),
              rs.getLong(2),
              rs.getString(3),
              rs.getTimestamp(4).toInstant,
              rs.getTimestamp(5).toInstant
            )
          )
        }
      }
    catch { case NonFatal(_) => None }

}

/** Why a lock was not taken. */
enum NotTaken {

  /** Another process holds it, and its row names it: `holder`. */
  case Held(holder: Holder)

  /** Another process holds it, and no row names it: an engine's that has not written its row
    * yet, or a machine's, which writes none.
    */
  case HeldUnnamed

  /** The database could not be reached: `why`, in the driver's words. */
  case Unreachable(why: String)

  /** The process that holds it, when its row names one. */
  def named: Option[Holder] = this match {
    case Held(h) => Some(h)
    case HeldUnnamed | Unreachable(_) => None
  }

  /** One line for a person, saying who holds the lock and what to do, at `now`. */
  def message(now: Instant): String = this match {
    case Held(h) =>
      s"grit is already running on this database: ${NotTaken.holder(h, now)}. " +
        "Quit it, or set GRIT_DATABASE_URL to another database."
    case HeldUnnamed =>
      "grit is already running on this database (it has not said where yet)."
    case Unreachable(why) => s"the database cannot be reached: $why"
  }

  /** One line for a log kept while a serving process waits to take the lock again, at `now`:
    * who holds it, or why the database cannot be reached, with no advice to a person.
    */
  def logged(now: Instant): String = this match {
    case Held(h) => s"held by ${NotTaken.holder(h, now)}"
    case HeldUnnamed => "held by a process that has not said where yet"
    case Unreachable(_) => message(now)
  }
}

object NotTaken {

  /** The holder `h` as [[NotTaken.message]] and [[NotTaken.logged]] name it, at `now`. */
  private def holder(h: Holder, now: Instant): String = {
    val started =
      DateTimeFormatter.ofPattern("HH:mm:ss").format(h.started.atZone(ZoneId.systemDefault()))
    val ago = Duration.between(h.heartbeat, now).getSeconds.max(0)
    s"pid ${h.pid} on ${h.machine}, started $started, last heartbeat ${ago}s ago"
  }
}
