package grit.dbos.sql

import scala.util.Using

import grit.core.id.PrincipalIds
import grit.core.identity.{Account, Evidence, Held, Membership, Principal}
import grit.core.store.{StoreError, Tx}

/** Accounts as `grit.identities` keeps them (ADR 0032): each one an action came through, and its
  * home; who each is now is `grit.links`'s to say.
  */
private[dbos] object SqlIdentities {
  import SqlStatements.attempt

  /** `account` as every column that names one holds it. */
  def written(account: Account): String = Account.written(account)

  /** The account the stored `text` spells; `Invalid`, saying why, when it spells none. */
  def read(text: String): Either[StoreError, Account] =
    Account.read(text).left.map(why => StoreError.Invalid(s"a stored account: $why"))

  /** Keeps each of `accounts`: one not seen before as the one account of a new person, its home,
    * whose id Postgres mints; nothing for one kept already. Of two transactions seeing an account
    * first at once, the second waits for the first to commit and finds its person. A transaction
    * that keeps several accounts keeps them in one call: every call waits on its accounts in one
    * order, so two never deadlock, where two calls each could.
    */
  def enroll(accounts: Set[Account])(using tx: Tx^): Either[StoreError, Unit] = {
    val conn: java.sql.Connection^{tx} = Tx.connection(tx)
    val spelled = accounts.toVector.map(written).sorted
    attempt {
      // The first sightings' locks, in the order of their keys: two transactions taking some of
      // the same keys take them in the same order, so neither holds one the other waits on
      // while it waits on one the other holds.
      val keys = Using.resource(
        conn.prepareStatement(
          """SELECT DISTINCT hashtext(a) AS k FROM jsonb_array_elements_text(?::jsonb) a
            | WHERE NOT EXISTS (SELECT 1 FROM grit.identities WHERE account = a)
            | ORDER BY k""".stripMargin
        )
      ) { ps =>
        // As JSON, so no Java array crosses JDBC (separation checking).
        ps.setString(1, ujson.Arr.from(spelled.map(ujson.Str(_))).render())
        Using.resource(ps.executeQuery()) { rs =>
          val keys = Vector.newBuilder[Int]
          while (rs.next()) keys += rs.getInt(1)
          keys.result()
        }
      }
      keys.foreach { key =>
        Using.resource(conn.prepareStatement("SELECT pg_advisory_xact_lock(?, ?)")) { ps =>
          ps.setInt(1, EnrolClass)
          ps.setInt(2, key)
          Using.resource(ps.executeQuery())(_.next())
        }
      }
      // Read committed: each statement sees a first sighting that committed while it waited.
      if (keys.nonEmpty) spelled.foreach { account =>
        Using.resource(
          conn.prepareStatement(
            """WITH home AS (
              |  INSERT INTO grit.principals (id, kind)
              |  SELECT uuidv7()::text, 'person'
              |   WHERE NOT EXISTS (SELECT 1 FROM grit.identities WHERE account = ?)
              |  RETURNING id)
              |INSERT INTO grit.identities (account, home)
              |SELECT ?, id FROM home""".stripMargin
          )
        ) { ps =>
          ps.setString(1, account)
          ps.setString(2, account)
          ps.executeUpdate()
        }
      }
      ()
    }
  }

  /** Whom `account` is linked to now, holding every account linked to them now ([[principal]]);
    * `None` for an account never seen.
    */
  def person(account: Account)(using tx: Tx^): Either[StoreError, Option[Principal]] = {
    val conn: java.sql.Connection^{tx} = Tx.connection(tx)
    attempt {
      Using.resource(
        conn.prepareStatement(
          s"""SELECT l.principal_id, p.kind, ${heldOf("l.principal_id")} AS held
            |  FROM grit.links l
            |  JOIN grit.principals p ON p.id = l.principal_id
            | WHERE l.account = ?""".stripMargin
        )
      ) { ps =>
        ps.setString(1, written(account))
        Using.resource(ps.executeQuery()) { rs =>
          Option.when(rs.next())(
            (
              rs.getString("principal_id"),
              rs.getString("kind"),
              Option(rs.getString("held")).getOrElse("[]")
            )
          )
        }
      }
    }.flatMap {
      case None => Right(None)
      case Some((id, kind, held)) => principal(id, kind, held).map(Some(_))
    }
  }

  /** The accounts linked now to the principal whose id the SQL expression `id` gives, as
    * [[principal]] reads them as `held`: a JSON array's text, NULL for none.
    */
  def heldOf(id: String): String =
    s"""(SELECT jsonb_agg(jsonb_build_array(n.account, n.vouched, n.membership))
       |   FROM grit.links n WHERE n.principal_id = $id)::text""".stripMargin

  /** The person of `rs`'s row, read from its `principal_id`, `kind` and `held` ([[heldOf]])
    * columns; or why not: a stored value none of its kind's, or grit, `what` (`a claim is
    * made`) only by a person.
    */
  def person(rs: java.sql.ResultSet, what: String): Either[String, Principal.Person] =
    principal(
      rs.getString("principal_id"),
      rs.getString("kind"),
      Option(rs.getString("held")).getOrElse("[]")
    ) match {
      case Left(e) => Left(e.toString)
      case Right(p: Principal.Person) => Right(p)
      case Right(Principal.Grit) => Left(s"$what by a person, not grit")
    }

  /** The principal `id`, of `kind` (`grit.principals.kind`), holding `held`, a JSON array of
    * `[account, vouched, membership]` triples as `grit.links` gives them; `Invalid` when a stored
    * value is none of its kind's.
    */
  def principal(id: String, kind: String, held: String): Either[StoreError, Principal] =
    kind match {
      case "grit" => Right(Principal.Grit)
      case "person" =>
        ujson
          .read(held)
          .arrOpt
          .fold(Vector.empty[ujson.Value])(_.toVector)
          .foldLeft[Either[StoreError, Set[Held]]](Right(Set.empty))((read, row) =>
            read.flatMap(so => this.held(row).map(so + _))
          )
          .map(accounts => Principal.Person(PrincipalIds.stored(id), accounts))
      case other => Left(StoreError.Invalid(s"a principal is a person or grit: $other"))
    }

  /** One `[account, vouched, membership]` triple. */
  private def held(row: ujson.Value): Either[StoreError, Held] =
    row.arrOpt.map(_.toVector) match {
      case Some(Vector(ujson.Str(account), ujson.Bool(vouched), ujson.Str(membership))) =>
        for {
          a <- read(account)
          m <- readMembership(membership)
        } yield Held(a, if (vouched) Evidence.Vouched else Evidence.Home, m)
      case _ => Left(StoreError.Invalid(s"a stored account's link: ${row.render()}"))
    }

  /** `membership` as `grit.attestations.membership` holds it. */
  def writtenMembership(membership: Membership): String = membership match {
    case Membership.Full => "full"
    case Membership.Automated => "automated"
    case Membership.None => "none"
  }

  /** The membership the stored `text` spells; `Invalid` when it spells none. */
  def readMembership(text: String): Either[StoreError, Membership] =
    Membership.values
      .find(m => writtenMembership(m) == text)
      .toRight(StoreError.Invalid(s"a stored membership: $text"))

  /** The advisory-lock class a first sighting is locked under, with the hash of its account's
    * spelling: the bytes of `gids`. Two ints, so it never meets the engine's one bigint key, and
    * another class than an edge's.
    */
  private val EnrolClass: Int = 0x67696473
}
