package grit.core.host

/** Mebibytes and millicores, each at least 0. */
final case class Amount private (mebibytes: Long, millicores: Long) extends caps.Pure {

  /** Each part summed, at most `Long.MaxValue`. */
  def +(other: Amount): Amount =
    new Amount(Amount.sum(mebibytes, other.mebibytes), Amount.sum(millicores, other.millicores))

  def within(other: Amount): Boolean =
    mebibytes <= other.mebibytes && millicores <= other.millicores
}

object Amount {

  val Zero: Amount = new Amount(0, 0)

  /** `memory` as `<n>Mi` or `<n>Gi`, `cpu` as `<n>` or `<n>m`, `n` a whole number; why not,
    * naming the part.
    */
  def of(memory: String, cpu: String): Either[String, Amount] =
    for {
      m <- scaled(memory, Vector("Gi" -> 1024L, "Mi" -> 1L))
        .toRight(s"memory `$memory` is not a whole number of Mi or Gi, as `512Mi` or `12Gi`")
      c <- scaled(cpu, Vector("m" -> 1L, "" -> 1000L))
        .toRight(s"cpu `$cpu` is not a whole number of cores or millicores, as `8` or `500m`")
    } yield new Amount(m, c)

  /** Each part, a negative one as 0. */
  def clamped(mebibytes: Long, millicores: Long): Amount =
    new Amount(mebibytes.max(0), millicores.max(0))

  /** As [[of]] reads it back: whole `Gi` and cores where it can be, else `Mi` and `m`. */
  def written(a: Amount): String = {
    val memory = if (a.mebibytes % 1024 == 0) s"${a.mebibytes / 1024}Gi" else s"${a.mebibytes}Mi"
    val cpu = if (a.millicores % 1000 == 0) s"${a.millicores / 1000}" else s"${a.millicores}m"
    s"$memory $cpu"
  }

  /** `text`'s digits times the factor of the first suffix it ends with, if that is a whole
    * number that does not overflow.
    */
  private def scaled(text: String, units: Vector[(String, Long)]): Option[Long] =
    units.find((suffix, _) => text.endsWith(suffix)).flatMap { (suffix, factor) =>
      val digits = text.stripSuffix(suffix)
      Option
        .when(digits.nonEmpty && digits.forall(c => c >= '0' && c <= '9'))(digits)
        .flatMap(_.toLongOption)
        .filter(_ <= Long.MaxValue / factor)
        .map(_ * factor)
    }

  private def sum(a: Long, b: Long): Long = if (a > Long.MaxValue - b) Long.MaxValue else a + b
}
