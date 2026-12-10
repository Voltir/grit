package grit.core.host

import java.time.{Duration as JDuration, Instant}

import scala.concurrent.duration.*

import grit.core.place.Place

/** Who holds or waits for room: a command a person would type, redacted by its maker, and the
  * place it runs at.
  */
final case class CapacityHolder private (command: String, at: Place) extends caps.Pure

object CapacityHolder {

  /** 200. */
  val Most: Int = 200

  /** `command` cut to [[Most]] characters; its maker redacts it first. */
  def of(command: String, at: Place): CapacityHolder = new CapacityHolder(command.take(Most), at)
}

/** What a machine allows, what is held and what waits for room, in arrival order. Never shown
  * itself: text is made only from a [[CapacityStanding.Seen]] or its
  * [[CapacityStanding.Totals]].
  */
final case class CapacityStanding(
    allocatable: Allocatable,
    held: Vector[CapacityStanding.Hold],
    waiting: Vector[CapacityStanding.Hold]
) extends caps.Pure {

  /** Each holder kept only where it is at exactly `at`, every other `None`. */
  def seenFrom(at: Place): CapacityStanding.Seen = {
    def named(hold: CapacityStanding.Hold) =
      hold.copy(holder = hold.holder.filter(_.at == at))
    new CapacityStanding.Seen(allocatable, held.map(named), waiting.map(named))
  }

  /** Every holder kept. */
  def seen: CapacityStanding.Seen = new CapacityStanding.Seen(allocatable, held, waiting)

  def totals: CapacityStanding.Totals =
    new CapacityStanding.Totals(
      allocatable,
      held.groupMapReduce(_.request.capacity)(_.request.amount)(_ + _),
      held.foldLeft(Amount.Zero)(_ + _.request.amount),
      waiting.size
    )
}

object CapacityStanding {

  /** `request` held or waited for by `holder` since `since`; `None` when it may not be named. */
  final case class Hold(holder: Option[CapacityHolder], request: ResourceRequest, since: Instant)
      extends caps.Pure

  final case class Seen private[CapacityStanding] (
      allocatable: Allocatable,
      held: Vector[Hold],
      waiting: Vector[Hold]
  ) extends caps.Pure {

    /** A line for the total and each cap, what is held and what is left, then a line for each
      * hold and each waiter, its age at `now`; a `None` holder as "another run".
      */
    def written(now: Instant): String = {
      val totals = CapacityStanding(allocatable, held, waiting).totals
      val total = allocatable.total
      def room(bound: Amount, within: Amount): Amount =
        Amount.clamped(
          (bound.mebibytes - within.mebibytes).min(total.mebibytes - totals.all.mebibytes),
          (bound.millicores - within.millicores).min(total.millicores - totals.all.millicores)
        )
      val capLines =
        allocatable.caps.toVector.sortBy((c, _) => CapacityName.value(c)).map { (c, cap) =>
          val within = totals.held.getOrElse(c, Amount.Zero)
          s"`${CapacityName.value(c)}`, capped at ${Amount.written(cap)}: " +
            s"${Amount.written(within)} held, room for ${Amount.written(room(cap, within))}."
        }
      def line(hold: Hold): String = {
        val age = JDuration.between(hold.since, now).toSeconds.max(0).seconds
        val who = hold.holder.fold("another run")(h => s"`${h.command}`")
        s"- `${CapacityName.value(hold.request.capacity)}` ${Amount.written(hold.request.amount)} " +
          s"for ${CapacityStanding.age(age)}, by $who"
      }
      def section(title: String, holds: Vector[Hold]): Vector[String] =
        if (holds.isEmpty) Vector.empty else title +: holds.map(line)
      (Vector(
        s"Total ${Amount.written(total)}: ${Amount.written(totals.all)} held, " +
          s"room for ${Amount.written(room(total, totals.all))}."
      ) ++ capLines ++ section("Held:", held) ++
        section("Waiting for room, in arrival order:", waiting)).mkString("\n")
    }
  }

  /** What is held of each capacity and of them all, and how many wait. */
  final case class Totals private[CapacityStanding] (
      allocatable: Allocatable,
      held: Map[CapacityName, Amount],
      all: Amount,
      waiting: Int
  ) extends caps.Pure {

    /** That `request` has waited `waited` for room, and what is held of its capacity and in all.
      */
    def waiting(request: ResourceRequest, waited: FiniteDuration): String =
      s"Waiting ${age(waited)} for room for ${Amount.written(request.amount)} in " +
        s"`${CapacityName.value(request.capacity)}`: ${beside(request)}."

    /** What is held of `request`'s capacity and in all, and how many wait. */
    private[host] def beside(request: ResourceRequest): String = {
      val whole = s"of the total ${Amount.written(allocatable.total)}"
      val all = Amount.written(this.all)
      allocatable.caps.get(request.capacity) match {
        case Some(cap) =>
          val within = Amount.written(held.getOrElse(request.capacity, Amount.Zero))
          s"$within of its cap ${Amount.written(cap)} held, $all $whole, ${this.waiting} waiting"
        case None => s"$all $whole held, ${this.waiting} waiting"
      }
    }
  }

  /** `d` in hours, minutes and seconds, each only when not 0: "1h5m", "7m30s", "0s". */
  private[host] def age(d: FiniteDuration): String = {
    val s = d.toSeconds
    val parts = Vector(s / 3600 -> "h", s % 3600 / 60 -> "m", s % 60 -> "s").filter(_._1 > 0)
    if (parts.isEmpty) "0s" else parts.map((n, unit) => s"$n$unit").mkString
  }
}

enum NotAdmitted extends caps.Pure {
  case NeverFits(request: ResourceRequest, allocatable: Allocatable)
  case NoRoom(request: ResourceRequest, waited: FiniteDuration, totals: CapacityStanding.Totals)
  case Unavailable(why: String)

  /** One or two sentences a person or model reads, naming no holder. */
  def message: String = this match {
    case NeverFits(request, allocatable) =>
      val bound = allocatable.caps.get(request.capacity) match {
        case Some(cap) => s"its cap is ${Amount.written(cap)}"
        case None => s"its total is ${Amount.written(allocatable.total)}"
      }
      s"There is never room for ${Amount.written(request.amount)} in " +
        s"`${CapacityName.value(request.capacity)}` on this machine: $bound."
    case NoRoom(request, waited, totals) =>
      s"No room for ${Amount.written(request.amount)} in " +
        s"`${CapacityName.value(request.capacity)}` within ${CapacityStanding.age(waited)}: " +
        s"${totals.beside(request)}."
    case Unavailable(why) => s"Room on this machine could not be checked: $why"
  }
}
