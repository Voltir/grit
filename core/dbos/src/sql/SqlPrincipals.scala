package grit.dbos.sql

import java.time.ZoneId

import scala.util.{Try, Using}

import grit.core.id.{EntryId, Href, PrincipalIds}
import grit.core.identity.Account
import grit.core.store.{Principals, Speakers, StoreError, Tx}
import grit.std.either.Traversal

/** [[Principals]] over `grit.identities` (each account, the name it goes by and its zone),
  * `grit.authors` (who wrote each inbound entry), `grit.inbound` (the link each was recorded
  * with) and `grit.links` (what each account's realm attests it).
  */
final class SqlPrincipals extends Principals {
  import SqlStatements.attempt

  def name(account: Account, name: String)(using tx: Tx^): Either[StoreError, Unit] =
    Principals.refusal(account, name) match {
      case Some(why) => Left(why)
      case None =>
        val conn: java.sql.Connection^{tx} = Tx.connection(tx)
        SqlIdentities.enroll(Set(account)).flatMap { _ =>
          attempt {
            Using.resource(
              conn.prepareStatement(
                """UPDATE grit.identities SET name = ?
                  | WHERE account = ? AND name IS DISTINCT FROM ?""".stripMargin
              )
            ) { ps =>
              ps.setString(1, name.trim)
              ps.setString(2, SqlIdentities.written(account))
              ps.setString(3, name.trim)
              ps.executeUpdate()
              ()
            }
          }
        }
    }

  def zoned(account: Account, zone: ZoneId)(using tx: Tx^): Either[StoreError, Unit] =
    Principals.refusal(account) match {
      case Some(why) => Left(why)
      case None =>
        val conn: java.sql.Connection^{tx} = Tx.connection(tx)
        SqlIdentities.enroll(Set(account)).flatMap { _ =>
          attempt {
            Using.resource(
              conn.prepareStatement(
                """UPDATE grit.identities SET zone = ?
                  | WHERE account = ? AND zone IS DISTINCT FROM ?""".stripMargin
              )
            ) { ps =>
              ps.setString(1, zone.getId)
              ps.setString(2, SqlIdentities.written(account))
              ps.setString(3, zone.getId)
              ps.executeUpdate()
              ()
            }
          }
        }
    }

  def zoneOf(entry: EntryId)(using tx: Tx^): Either[StoreError, Option[ZoneId]] = {
    val conn: java.sql.Connection^{tx} = Tx.connection(tx)
    attempt {
      Using.resource(
        conn.prepareStatement(
          """SELECT n.zone
            |  FROM grit.authors a
            |  JOIN grit.inbound i ON i.entry_id = a.entry_id
            |  JOIN grit.identities n ON n.account = a.account
            | WHERE a.entry_id = ?""".stripMargin
        )
      ) { ps =>
        ps.setString(1, EntryId.value(entry))
        Using.resource(ps.executeQuery()) { rs =>
          // Written from a ZoneId (zoned); one this JVM's zone rules no longer know is none.
          if (rs.next()) Option(rs.getString(1)).flatMap(z => Try(ZoneId.of(z)).toOption)
          else None
        }
      }
    }
  }

  def authors(entries: Vector[EntryId])(using
      tx: Tx^
  ): Either[StoreError, Map[EntryId, Principals.Author]] =
    if (entries.isEmpty) Right(Map.empty)
    else {
      val conn: java.sql.Connection^{tx} = Tx.connection(tx)
      attempt {
        Using.resource(
          conn.prepareStatement(
            """SELECT a.entry_id, a.principal_id, n.name, n.zone
              |  FROM grit.authors a
              |  JOIN grit.identities n ON n.account = a.account
              | WHERE a.kind = 'person'
              |   AND a.entry_id IN (SELECT jsonb_array_elements_text(?::jsonb))""".stripMargin
          )
        ) { ps =>
          // The ids go as JSON, so no Java array crosses JDBC (separation checking).
          ps.setString(1, ujson.Arr.from(entries.map(e => ujson.Str(EntryId.value(e)))).render())
          Using.resource(ps.executeQuery()) { rs =>
            val authors = Map.newBuilder[EntryId, Principals.Author]
            while (rs.next())
              authors += EntryId(rs.getString(1)) -> Principals.Author(
                PrincipalIds.stored(rs.getString(2)),
                Option(rs.getString(3)),
                // Written from a ZoneId (zoned); one this JVM's zone rules no longer know is none.
                Option(rs.getString(4)).flatMap(z => Try(ZoneId.of(z)).toOption)
              )
            authors.result()
          }
        }
      }
    }

  def speakers(entries: Vector[EntryId])(using tx: Tx^): Either[StoreError, Speakers] =
    if (entries.isEmpty) Right(Speakers.none)
    else {
      val conn: java.sql.Connection^{tx} = Tx.connection(tx)
      attempt {
        Using.resource(
          conn.prepareStatement(
            """SELECT a.entry_id, CASE WHEN a.kind = 'person' THEN n.name END, i.link,
              |       l.membership
              |  FROM grit.authors a
              |  JOIN grit.inbound i ON i.entry_id = a.entry_id
              |  JOIN grit.identities n ON n.account = a.account
              |  JOIN grit.links l ON l.account = a.account
              | WHERE a.entry_id IN (SELECT jsonb_array_elements_text(?::jsonb))""".stripMargin
          )
        ) { ps =>
          // The ids go as JSON, so no Java array crosses JDBC (separation checking).
          ps.setString(1, ujson.Arr.from(entries.map(e => ujson.Str(EntryId.value(e)))).render())
          Using.resource(ps.executeQuery()) { rs =>
            val names = Vector.newBuilder[Either[StoreError, (EntryId, String)]]
            val links = Map.newBuilder[EntryId, Href]
            while (rs.next()) {
              val entry = EntryId(rs.getString(1))
              val membership = rs.getString(4)
              Option(rs.getString(2)).foreach(n =>
                names += SqlIdentities
                  .readMembership(membership)
                  .map(m => entry -> Speakers.naming(n, m))
              )
              // Written from an Href (Recorder.authored), so it reads back as one.
              Option(rs.getString(3)).flatMap(Href.of).foreach(l => links += entry -> l)
            }
            Traversal.sequence(names.result()).map(n => Speakers(n.toMap, links.result()))
          }
        }
      }.flatten
    }
}
