package grit.dbos.engine

import scala.io.Source
import scala.util.Using

import grit.core.identity.{Account, Evidence, Held, Membership, Principal, TestAccounts}
import grit.dbos.sql.{DbConfig, LiveDb, SqlIdentities, TestPostgres}

import utest.*

/** `attestations-membership.sql`, the one-off that replaces an attestation's `member` flag with
  * its membership, run on a database of the schema before it: `member BOOLEAN`, and the views
  * that read it.
  */
object AttestationsMembershipMigrationTests extends TestSuite {

  private val migration: String =
    Using.resource(
      Option(getClass.getResourceAsStream("/attestations-membership.sql"))
        .getOrElse(sys.error("no attestations-membership.sql"))
    )(Source.fromInputStream(_).mkString)

  /** Runs `statements` on their own connection. */
  private def sql(config: DbConfig, statements: String): Unit =
    Using.resource(
      java.sql.DriverManager.getConnection(config.jdbcUrl, config.user, config.password)
    )(conn => Using.resource(conn.createStatement())(_.execute(statements)))

  private val (full, none, unattested) = (
    TestAccounts.account("slack:T1/U-was-true"),
    TestAccounts.account("slack:T1/U-was-false"),
    TestAccounts.account("slack:T1/U-never")
  )

  /** A fresh database as the schema before the file made it, holding an attestation of `full`
    * that was true, one of `none` that was false, and `unattested` seen with none.
    */
  private def previous(name: String): DbConfig = {
    val c = TestPostgres.emptyDatabase(name)
    LiveEngine.open(c, "test").close()
    LiveDb
      .transaction(c)(SqlIdentities.enroll(Set(full, none, unattested)))
      .fold(e => sys.error(s"$e"), identity)
    sql(
      c,
      s"""DROP VIEW grit.authors;
         |DROP VIEW grit.links;
         |ALTER TABLE grit.attestations DROP COLUMN membership;
         |ALTER TABLE grit.attestations ADD COLUMN member BOOLEAN NOT NULL;
         |CREATE VIEW grit.links AS
         |    SELECT a.account, i.home, e.principal_id, true AS vouched, a.member
         |      FROM grit.attestations a
         |      JOIN grit.emails e ON e.email = a.email
         |      JOIN grit.identities i ON i.account = a.account
         |    UNION ALL
         |    SELECT i.account, i.home, i.home AS principal_id, false AS vouched,
         |           COALESCE(a.member, false) AS member
         |      FROM grit.identities i
         |      LEFT JOIN grit.attestations a ON a.account = i.account
         |     WHERE a.email IS NULL;
         |CREATE VIEW grit.authors AS
         |    SELECT i.entry_id, i.account, l.principal_id, p.kind
         |      FROM grit.inbound i
         |      JOIN grit.links l ON l.account = i.account
         |      JOIN grit.principals p ON p.id = l.principal_id;
         |INSERT INTO grit.attestations (account, email, member, seen_at) VALUES
         |    ('${Account.written(full)}', NULL, true, now()),
         |    ('${Account.written(none)}', NULL, false, now())""".stripMargin
    )
    c
  }

  /** Each account's membership as `grit.links` gives it after an engine's start, and the person
    * `full` is, as the store reads them; or why not.
    */
  private def read(config: DbConfig): Either[String, (Vector[Vector[String]], Option[Principal])] =
    scala.util
      .Try {
        LiveEngine.open(config, "test").close()
        val links = Vouchings.rows(
          "SELECT account, membership FROM grit.links WHERE account LIKE 'slack:T1/%' ORDER BY account"
        )(using config)
        LiveDb.transaction(config)(SqlIdentities.person(full)).map((links, _))
      }
      .fold(e => Left(e.getMessage), _.left.map(_.toString))

  val tests = Tests {
    test(
      "after the file an attestation that was true reads full, one that was false none, and an account with none reads none; run again, it changes nothing"
    ) {
      val config = previous("attestations_membership")
      sql(config, migration)
      val written = "SELECT account, xmin::text, ctid::text FROM grit.attestations ORDER BY account"
      val once = Vouchings.rows(written)(using config)
      sql(config, migration)
      val twice = Vouchings.rows(written)(using config)
      val held: Either[String, (Vector[Vector[String]], Vector[Held])] = read(config).map {
        (links: Vector[Vector[String]], person: Option[Principal]) =>
          (
            links,
            person.toVector.flatMap {
              case Principal.Person(_, held) => held.toVector
              case Principal.Grit => Vector()
            }
          )
      }
      (held, twice == once) ==> (
        Right(
          (
            Vector(
              Vector(Account.written(unattested), "none"),
              Vector(Account.written(none), "none"),
              Vector(Account.written(full), "full")
            ),
            Vector(Held(full, Evidence.Home, Membership.Full))
          )
        ),
        true
      )
    }
  }
}
