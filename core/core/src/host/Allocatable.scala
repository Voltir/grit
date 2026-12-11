package grit.core.host

import grit.core.id.Slug

/** A capacity of a machine, as `build`: a slug ([[Slug.check]]) of at most
  * [[CapacityName.Longest]] characters.
  */
opaque type CapacityName = String

object CapacityName {

  /** 40. */
  val Longest: Int = 40

  /** `s` as a capacity's name, or why not. */
  def of(s: String): Either[String, CapacityName] =
    Slug.check("a capacity's name", s, Some(Longest), leadingDigit = false)

  def value(c: CapacityName): String = c
}

final case class ResourceRequest(capacity: CapacityName, amount: Amount) extends caps.Pure

/** What a machine allows at once: `total` across every capacity, and each declared capacity's
  * cap within it. The caps bound one total; they do not partition it.
  */
final case class Allocatable private (total: Amount, caps: Map[CapacityName, Amount])
    extends scala.caps.Pure {

  /** Whether `request` fits beside `held`: within its capacity's cap with that capacity's holds,
    * and within `total` with all of them. A capacity not declared is bounded by `total` alone.
    */
  def fits(request: ResourceRequest, held: Vector[ResourceRequest]): Boolean = {
    val withAll = held.foldLeft(request.amount)(_ + _.amount)
    val withOwn = held.filter(_.capacity == request.capacity).foldLeft(request.amount)(_ + _.amount)
    withAll.within(total) && caps.get(request.capacity).forall(withOwn.within)
  }

  /** `request` with each part, memory and CPU, at most its capacity's cap, or `total` when its
    * capacity is not declared: what is admitted in its place, so that every request fits once
    * nothing else is held.
    */
  def cut(request: ResourceRequest): ResourceRequest = {
    val bound = caps.getOrElse(request.capacity, total)
    val asked = request.amount
    request.copy(amount =
      Amount.clamped(
        asked.mebibytes.min(bound.mebibytes),
        asked.millicores.min(bound.millicores)
      )
    )
  }
}

object Allocatable {

  /** Why not: a cap not within `total`, naming its capacity. */
  def of(total: Amount, caps: Map[CapacityName, Amount]): Either[String, Allocatable] =
    caps.toVector.sortBy((name, _) => CapacityName.value(name)).find(!_._2.within(total)) match {
      case Some((name, cap)) =>
        Left(
          s"capacity `${CapacityName.value(name)}`'s ${Amount.written(cap)} is not within the " +
            s"total ${Amount.written(total)}"
        )
      case None => Right(new Allocatable(total, caps))
    }

  /** A `total <memory> <cpu>` line, then a `<capacity> <memory> <cpu>` line for each capacity,
    * as [[Amount.of]] reads them; text from `#` to a line's end, and blank lines, skipped. Why
    * not, naming the first bad line by its number and text: a second `total`, a capacity named
    * twice, or one whose cap is not within the total, included.
    */
  def read(text: String): Either[String, Allocatable] = {
    val lines = text.linesIterator.zipWithIndex
      .map((line, i) => (i + 1, line.takeWhile(_ != '#').trim))
      .filter(_._2.nonEmpty)
      .toVector
    def bad(number: Int, line: String, why: String): String = s"line $number, `$line`: $why"
    lines match {
      case (number, first) +: rest =>
        val total = first.split("\\s+").toList match {
          case "total" :: memory :: cpu :: Nil => Amount.of(memory, cpu)
          case _ => Left("the first line is not `total <memory> <cpu>`")
        }
        for {
          t <- total.left.map(bad(number, first, _))
          caps <- rest.foldLeft[Either[String, Map[CapacityName, Amount]]](Right(Map.empty)) {
            case (Right(caps), (n, line)) =>
              val cap = line.split("\\s+").toList match {
                case name :: memory :: cpu :: Nil =>
                  for {
                    _ <- Either.cond(name != "total", (), "a second total line")
                    c <- CapacityName.of(name)
                    _ <- Either.cond(!caps.contains(c), (), s"`$name` is named twice")
                    a <- Amount.of(memory, cpu)
                    _ <- Either.cond(
                      a.within(t),
                      (),
                      s"its cap is not within the total ${Amount.written(t)}"
                    )
                  } yield caps + (c -> a)
                case _ => Left("not `<capacity> <memory> <cpu>`")
              }
              cap.left.map(bad(n, line, _))
            case (refused, _) => refused
          }
          allocatable <- of(t, caps)
        } yield allocatable
      case _ => Left("no `total <memory> <cpu>` line")
    }
  }
}
