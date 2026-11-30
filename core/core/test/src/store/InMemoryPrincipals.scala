package grit.core.store

import java.time.ZoneId

import grit.core.id.{EntryId, Href, PrincipalId, TestPrincipalIds}
import grit.core.identity.{Account, Membership}

/** An in-memory [[Principals]] for tests, keeping [[PrincipalsContract]]. It ignores the `Tx`.
  * Who wrote an inbound entry is told to it ([[authored]]), as SqlInbox writes it beside the
  * entry. What a trusted realm attests an account is `membership`'s answer, as SqlPrincipals
  * reads the table SqlVoucher writes, unless a test says otherwise ([[attested]]).
  */
final class InMemoryPrincipals(membership: Account -> Membership = _ => Membership.None)
    extends Principals {

  // Replaced whole by the store's own methods, which the test calls on its one thread.
  @caps.unsafe.untrackedCaptures
  private var names = Map.empty[Account, String]

  @caps.unsafe.untrackedCaptures
  private var zones = Map.empty[Account, ZoneId]

  @caps.unsafe.untrackedCaptures
  private var authors = Map.empty[EntryId, Account]

  @caps.unsafe.untrackedCaptures
  private var links = Map.empty[EntryId, Href]

  @caps.unsafe.untrackedCaptures
  private var memberships = Map.empty[Account, Membership]

  /** Records that `account`'s trusted realm attests it `membership` now, as SqlVoucher writes
    * it to the table SqlPrincipals reads.
    */
  def attested(account: Account, membership: Membership): Unit =
    memberships = memberships.updated(account, membership)

  /** Records that `by` wrote the inbound entry `entry`, recorded with no link. */
  def authored(entry: EntryId, by: Account): Unit = authored(entry, by, None)

  /** Records that `by` wrote the inbound entry `entry`, recorded with `link`. */
  def authored(entry: EntryId, by: Account, link: Option[Href]): Unit = {
    authors = authors.updated(entry, by)
    link.foreach(l => links = links.updated(entry, l))
  }

  /** Who [[authored]] `entry`, if anyone. */
  def author(entry: EntryId): Option[Account] = authors.get(entry)

  def name(account: Account, name: String)(using Tx^): Either[StoreError, Unit] =
    Principals.refusal(account, name) match {
      case Some(why) => Left(why)
      case None =>
        names = names.updated(account, name.trim)
        Right(())
    }

  def zoned(account: Account, zone: ZoneId)(using Tx^): Either[StoreError, Unit] =
    Principals.refusal(account) match {
      case Some(why) => Left(why)
      case None =>
        zones = zones.updated(account, zone)
        Right(())
    }

  def zoneOf(entry: EntryId)(using Tx^): Either[StoreError, Option[ZoneId]] =
    Right(authors.get(entry).flatMap(zones.get))

  def authors(entries: Vector[EntryId])(using
      Tx^
  ): Either[StoreError, Map[EntryId, Principals.Author]] =
    Right(
      entries
        .flatMap(e =>
          authors
            .get(e)
            .filter(_ != Account.Grit)
            .map(a =>
              e -> Principals.Author(InMemoryPrincipals.person(a), names.get(a), zones.get(a))
            )
        )
        .toMap
    )

  def speakers(entries: Vector[EntryId])(using Tx^): Either[StoreError, Speakers] =
    Right(
      Speakers(
        entries.flatMap { e =>
          authors.get(e).flatMap { a =>
            names
              .get(a)
              .map(n => e -> Speakers.naming(n, memberships.getOrElse(a, membership(a))))
          }
        }.toMap,
        entries.flatMap(e => links.get(e).map(e -> _)).toMap
      )
    )
}

object InMemoryPrincipals {

  /** The person `account` is linked to in memory: each account a person of its own, as an
    * account no realm attests is its home alone in SQL, its id spelled as the account is
    * written (so [[Account.Local]]'s is [[PrincipalId.Local]]).
    */
  def person(account: Account): PrincipalId = TestPrincipalIds.stored(Account.written(account))
}
