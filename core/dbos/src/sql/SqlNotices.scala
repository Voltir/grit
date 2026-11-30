package grit.dbos.sql

import java.sql.Connection

import scala.concurrent.duration.FiniteDuration
import scala.util.Using

import grit.core.id.{DocKey, PluginName, WorkflowId}
import grit.core.inbox.TurnEnding
import grit.core.store.{StoreError, Tx}

import org.postgresql.PGConnection

/** Postgres notices (`NOTIFY`): what a writer sends inside its transaction reaches every
  * connection listening on its channel when that transaction commits, and never when it rolls
  * back. A listening connection keeps session state, so it is one of its own, never the pool's.
  */
private[dbos] object SqlNotices {

  /** The channel a write that versions a document notices on as it commits, the payload
    * `plugin/key` ([[versioned]]): once per key a transaction versions.
    */
  val Documents = "grit_documents"

  def versioned(plugin: PluginName, key: DocKey): String =
    s"${PluginName.value(plugin)}/${DocKey.value(key)}"

  /** The channel a recording that logs a commit notices on as it commits, the payload empty: once
    * per transaction.
    */
  val Sessions = "grit_sessions"

  /** The channel a run of work's turn ending is told on as its ring's transaction commits, the
    * payload `<workflow id> <ending>` ([[ended]]).
    */
  val Turns = "grit_turns"

  def ended(turn: WorkflowId, ending: TurnEnding): String =
    s"${WorkflowId.value(turn)} ${TurnEnding.word(ending)}"

  /** How `turn` ended, as a notice on [[Turns]] told it; `None` for any other notice. */
  def endingOf(turn: WorkflowId, heard: Heard): Option[TurnEnding] =
    if (heard.channel != Turns) None
    else
      heard.payload.split(' ') match {
        case Array(id, word) if id == WorkflowId.value(turn) => TurnEnding.read(word)
        case _ => None
      }

  /** A notice a listener heard: its `channel` and `payload`. */
  final case class Heard(channel: String, payload: String)

  /** Sends `payload` on `channel` as this transaction commits; the same payload sent again on the
    * same channel in one transaction is delivered once. A payload is under 8,000 bytes, or the
    * transaction fails.
    */
  def send(channel: String, payload: String)(using Tx^): Either[StoreError, Unit] =
    SqlStatements
      .one("SELECT pg_notify(?, ?)") { ps =>
        ps.setString(1, channel)
        ps.setString(2, payload)
      }(_ => ())
      .map(_ => ())

  /** `conn`, in autocommit, listening on each of `channels` from now; throws when it cannot. */
  def listen(conn: Connection, channels: Vector[String]): Unit =
    Using.resource(conn.createStatement()) { st =>
      channels.foreach(c => st.execute(s"""LISTEN "$c""""))
    }

  /** The notices `conn` heard since the last drain, in the order their transactions committed,
    * waiting up to `within` (at least a millisecond) for the first; throws when `conn` is closed
    * or broken.
    */
  def drain(conn: Connection, within: FiniteDuration): Vector[Heard] =
    Option(
      conn
        .unwrap(classOf[PGConnection])
        .getNotifications(within.toMillis.max(1L).min(Int.MaxValue).toInt)
    ).fold(Vector.empty[Heard])(_.toVector.map(n => Heard(n.getName, n.getParameter)))
}
