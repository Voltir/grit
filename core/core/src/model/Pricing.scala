package grit.core.model

import java.time.{DayOfWeek, Instant, LocalTime, ZoneOffset}

import grit.core.message.{Tokens, Usage}

/** One tier's prices, USD per million tokens: uncached input, input written to the prompt
  * cache (at its 5-minute rate), input read from it, and output.
  */
// A private constructor makes `apply` and `copy` private too (Scala 3), so every Rates is one
// `of` admitted.
final case class Rates private (
    input: BigDecimal,
    write: BigDecimal,
    read: BigDecimal,
    output: BigDecimal
) derives CanEqual {

  /** What one output token costs at these rates, in USD. */
  def outputPerToken: BigDecimal = output / Pricing.Million
}

object Rates {

  /** These rates; `Left` naming the first below 0. */
  def of(
      input: BigDecimal,
      write: BigDecimal,
      read: BigDecimal,
      output: BigDecimal
  ): Either[String, Rates] =
    Vector("input" -> input, "write" -> write, "read" -> read, "output" -> output)
      .collectFirst { case (name, rate) if rate < 0 => s"the $name rate $rate is below 0" }
      .toLeft(Rates(input, write, read, output))
}

/** What a pair bills one call, by its prompt's length (a request's input, `Usage.input`, cache
  * reads and writes counted): `first` up to the first step, and each step's rates for a prompt
  * longer than its `past`; with `offPeak`, by the hour the call started ([[startedAt]]). Its
  * own rates, and so [[cost]], are the most any hour bills.
  */
// As for Rates, the private constructor keeps `apply` and `copy` private: every Pricing is one
// `of` admitted, its steps lengthening and rising.
final case class Pricing private (
    first: Rates,
    steps: Vector[Pricing.Tier],
    offPeak: Option[Pricing.OffPeak]
) derives CanEqual {

  /** The rates a call whose prompt is `prompt` tokens is billed at. */
  def at(prompt: Tokens): Rates =
    steps.filter(s => Tokens.value(prompt) > Tokens.value(s.past)).lastOption.fold(first)(_.rates)

  /** What `usage` cost, in USD, at the rates of its prompt's tier. Its uncached input is what is
    * left of `input` after its cache reads and writes, never below 0.
    */
  def cost(usage: Usage): BigDecimal = {
    val r = at(usage.input)
    val read = Tokens.value(usage.cacheRead)
    val write = Tokens.value(usage.cacheWrite)
    val uncached = math.max(0L, Tokens.value(usage.input) - read - write)
    (r.input * uncached + r.write * write + r.read * read +
      r.output * Tokens.value(usage.output)) / Pricing.Million
  }

  /** What `usage`'s thinking cost, in USD, at the output rate of its prompt's tier; `None` when
    * its thinking is not reported.
    */
  def thinking(usage: Usage): Option[BigDecimal] =
    usage.thinking.map(t => at(usage.input).outputPerToken * Tokens.value(t))

  /** The longest prompt billed at `first`, where the price first rises; `None` for one tier. */
  def flatTo: Option[Tokens] = steps.headOption.map(_.past)

  /** Whether every set of prompts whose lengths sum to at most `totalPrompt` is billed at
    * `first`.
    */
  def oneTier(totalPrompt: Tokens): Boolean =
    flatTo.forall(f => Tokens.value(totalPrompt) <= Tokens.value(f))

  /** What a call started at `started` is billed by: `offPeak`'s rates at any length when it
    * started in none of its peak hours, else this. Public holidays are not known: a call on one
    * is billed as on any other day, so a holiday's discount is never counted.
    */
  def startedAt(started: Instant): Pricing =
    offPeak
      .filterNot(h => h.peak.exists(Pricing.inPeak(_, started)))
      .fold(this)(h => Pricing.flat(h.rates))
}

object Pricing {

  private[model] val Million = BigDecimal(1000000)

  /** `usage` with its cost what `pricing` bills it ([[Pricing.cost]]); unknown under none. */
  def priced(usage: Usage, pricing: Option[Pricing]): Usage =
    usage.copy(costUsd = pricing.map(_.cost(usage)))

  /** Rates for a prompt longer than `past`. */
  final case class Tier(past: Tokens, rates: Rates) derives CanEqual

  /** Rates for a call started outside every one of `peak`'s hours. */
  final case class OffPeak(peak: Vector[Peak], rates: Rates) derives CanEqual

  /** Hours a provider bills its peak rates: from `from` until `until` (not included), UTC, on
    * each of `days`.
    */
  final case class Peak(days: Set[DayOfWeek], from: LocalTime, until: LocalTime) derives CanEqual

  /** `first`, then `steps`, and with `offPeak` the rates outside its peak hours; `Left` when a
    * step's `past` is not above the one before it's (above 0 for the first), or its rates do
    * not rise: none below the tier before it's, and one above; or, with `offPeak`, when there
    * is a step, no peak, off-peak rates not below `first` (none above, one below), or a peak
    * with no days or not ending after it begins.
    */
  def of(
      first: Rates,
      steps: Vector[Tier],
      offPeak: Option[OffPeak] = None
  ): Either[String, Pricing] =
    steps.zipWithIndex
      .foldLeft[Either[String, (Tokens, Rates)]](Right((Tokens.Zero, first))) {
        case (Right((past, before)), (step, i)) =>
          if (Tokens.value(step.past) <= Tokens.value(past))
            Left(s"step $i starts at ${Tokens.value(step.past)}, not past ${Tokens.value(past)}")
          else if (!rises(before, step.rates))
            Left(s"step $i's rates do not rise above the tier before it")
          else Right((step.past, step.rates))
        case (refused, _) => refused
      }
      .flatMap(_ => offPeak.fold[Either[String, Unit]](Right(()))(hourly(first, steps, _)))
      .map(_ => Pricing(first, steps, offPeak))

  /** `rates` at any length. */
  def flat(rates: Rates): Pricing = Pricing(rates, Vector.empty, None)

  /** Whether `started` falls in `k`: a UTC weekday of its `days`, and its time from `from` until
    * `until`.
    */
  private def inPeak(k: Peak, started: Instant): Boolean = {
    val t = started.atOffset(ZoneOffset.UTC)
    k.days.contains(t.getDayOfWeek) && !t.toLocalTime.isBefore(k.from) &&
    t.toLocalTime.isBefore(k.until)
  }

  /** Why `offPeak` is no price by the hour beside `first` and `steps`, or `()` when it is one.
    */
  private def hourly(first: Rates, steps: Vector[Tier], offPeak: OffPeak): Either[String, Unit] =
    if (steps.nonEmpty) Left("a price by the hour has one tier")
    else if (offPeak.peak.isEmpty) Left("an off-peak price names no peak hours")
    else if (!rises(offPeak.rates, first)) Left("the off-peak rates are not below the peak's")
    else
      offPeak.peak.zipWithIndex
        .collectFirst {
          case (k, i) if k.days.isEmpty => s"peak $i names no days"
          case (k, i) if !k.until.isAfter(k.from) =>
            s"peak $i ends at ${k.until}, not after ${k.from}"
        }
        .toLeft(())

  private def rises(before: Rates, after: Rates): Boolean = {
    val pairs = Vector(
      before.input -> after.input,
      before.write -> after.write,
      before.read -> after.read,
      before.output -> after.output
    )
    pairs.forall((b, a) => a >= b) && pairs.exists((b, a) => a > b)
  }
}
