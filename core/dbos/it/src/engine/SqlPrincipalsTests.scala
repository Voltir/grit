package grit.dbos.engine

import java.util.UUID
import java.util.concurrent.atomic.AtomicInteger

import grit.core.id.{EntryId, EntrySeq, Href, TurnSeq}
import grit.core.identity.{Account, Membership}
import grit.core.message.Message
import grit.core.store.{Entry, Origin, Payload, Principals, PrincipalsContract, Tx}
import grit.core.visibility.Integrity
import grit.dbos.sql.{DbConfig, LiveDb, SqlEntryStore, SqlIdentities, SqlPrincipals, TestPostgres}

/** The principals contract, kept by the SQL store against a real Postgres. */
object SqlPrincipalsTests extends PrincipalsContract {

  // Each test names from nobody, so each gets a database of its own: a shared one would
  // hold an earlier test's names. Only ever holds an immutable config; the suite's tests run
  // one at a time.
  @caps.unsafe.untrackedCaptures
  private var database: Option[DbConfig] = None

  private val made = new AtomicInteger

  private def config: DbConfig =
    database.getOrElse(throw new java.lang.AssertionError("no database"))

  // Opening an engine applies schema.sql; nothing here launches DBOS.
  protected def fresh(): Principals = {
    val c = TestPostgres.freshDatabase(s"sql_principals_${made.incrementAndGet()}")
    LiveEngine.open(c, "test").close()
    database = Some(c)
    new SqlPrincipals()
  }

  protected def said(principals: Principals, by: Account, link: Option[Href]): EntryId = {
    val c = LiveDb.conversation(config, Origin.Task("principals", UUID.randomUUID().toString)).id
    val id = EntryId(s"in:${UUID.randomUUID()}")
    LiveDb.transaction(config) { (tx: Tx^) ?=>
      new SqlEntryStore()
        .insert(
          Entry(
            id,
            c,
            TurnSeq.First,
            None,
            EntrySeq(0),
            Payload.Message(Message.User("hi")),
            java.time.Instant.EPOCH,
            Integrity.Member
          )
        )
        .fold(e => sys.error(s"arranging an entry: $e"), identity)
      LiveDb.authored(id, by, link).fold(e => sys.error(s"arranging an author: $e"), identity)
    }
    id
  }

  protected def transaction[A](body: (Tx^) ?=> A): A = LiveDb.transaction(config)(body)

  // The row SqlVoucher.vouch writes for an answer holding no email.
  protected def attested(principals: Principals, account: Account, membership: Membership): Unit = {
    val _ = Vouchings.rows(
      """INSERT INTO grit.attestations (account, email, membership, seen_at)
        |VALUES (?, NULL, ?, now())
        |ON CONFLICT (account) DO UPDATE SET membership = excluded.membership
        |RETURNING account""".stripMargin,
      Account.written(account),
      SqlIdentities.writtenMembership(membership)
    )(using config)
  }
}
