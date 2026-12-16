package grit.mcp.analytics

import java.time.{LocalDate, ZoneId}

import grit.core.json.JsonString
import grit.mcp.google.GoogleFailure
import grit.std.collect.Collect

/** Days from `start` to `end` inclusive. */
final case class DateSpan private (start: DateSpan.Day, end: DateSpan.Day) derives CanEqual

object DateSpan {

  /** The day a range starts or ends: a date, or a number of days before today in the property's
    * zone.
    */
  enum Day derives CanEqual {
    case On(date: LocalDate)
    case Ago(days: Int)
  }

  /** The span, or why not: a negative `Ago`, or a start after its end when both are dates or both
    * are `Ago`. A start after its end otherwise is [[AnalyticsError.Refused]] by Google.
    */
  def of(start: Day, end: Day): Either[String, DateSpan] = {
    val after = (start, end) match {
      case (Day.On(s), Day.On(e)) => s.isAfter(e)
      case (Day.Ago(s), Day.Ago(e)) => s < e
      case _ => false
    }
    Vector(start, end).collectFirst { case Day.Ago(n) if n < 0 => n } match {
      case Some(n) => Left(s"A day is at least 0 days ago; this is $n.")
      case None if after => Left(s"The start, ${said(start)}, is after the end, ${said(end)}.")
      case None => Right(DateSpan(start, end))
    }
  }

  /** `day` as GA4 writes it in a request: a date, `today`, `yesterday` or `NdaysAgo`. */
  private[analytics] def token(day: Day): String = day match {
    case Day.On(date) => date.toString
    case Day.Ago(0) => "today"
    case Day.Ago(1) => "yesterday"
    case Day.Ago(n) => s"${n}daysAgo"
  }

  /** `day` in a person's words. */
  private def said(day: Day): String = day match {
    case Day.Ago(n) if n > 1 => s"$n days ago"
    case other => token(other)
  }
}

/** The one filter a report may carry: rows whose `on` matches `value` by `test`, ignoring case. */
final case class Filter private (on: Dimension, test: Filter.Test, value: String) derives CanEqual

object Filter {

  enum Test derives CanEqual {
    case Exact, Contains, BeginsWith
  }

  /** The filter, or why not: an empty `value`. */
  def of(on: Dimension, test: Test, value: String): Either[String, Filter] =
    if (value.isEmpty) Left("A filter needs some text to match.")
    else Right(Filter(on, test, value))
}

/** The order of a report's rows, by one of the fields it asks. */
enum Order derives CanEqual {
  case ByMetric(metric: Metric, descending: Boolean)
  case ByDimension(dimension: Dimension, descending: Boolean)
}

/** A property as opened: the names its metadata offers, and its reporting zone. */
final case class Opened private (
    declared: Property,
    dimensions: Set[Dimension],
    metrics: Set[Metric],
    zone: ZoneId
) derives CanEqual

object Opened {

  /** `declared` opened, offering `dimensions` and `metrics` at `zone`: [[Lacking]] the declared
    * names they do not hold.
    */
  def of(
      declared: Property,
      dimensions: Set[Dimension],
      metrics: Set[Metric],
      zone: ZoneId
  ): Either[Lacking, Opened] = {
    val lackedDimensions = declared.dimensions.map(_.field).filterNot(dimensions)
    val lackedMetrics = declared.metrics.map(_.field).filterNot(metrics)
    Either.cond(
      lackedDimensions.isEmpty && lackedMetrics.isEmpty,
      Opened(declared, dimensions, metrics, zone),
      Lacking(lackedDimensions, lackedMetrics)
    )
  }
}

/** A report asked of one opened property. */
final case class Asked private (
    property: Opened,
    dimensions: Vector[Dimension],
    metrics: Vector[Metric],
    dates: DateSpan,
    filter: Option[Filter],
    order: Option[Order],
    rows: Int
) derives CanEqual

object Asked {

  /** Why a report cannot be asked. */
  enum Fault derives CanEqual {

    /** The names asked, the filter's among the dimensions, that the property does not offer. */
    case Unoffered(dimensions: Vector[Dimension], metrics: Vector[Metric])

    /** Any other fault, in plain words. */
    case Bad(why: String)
  }

  /** Google's most dimensions in a report: 9. */
  val MostDimensions: Int = 9

  /** Google's most metrics in a report: 10. */
  val MostMetrics: Int = 10

  /** The most rows a report reads: 1,000, so that its answer stays well within what grit reads
    * of one ([[grit.mcp.google.GoogleRest.MaxRead]]); Google's own most is far more.
    */
  val MostRows: Int = 1000

  /** The report, or its fault: 0 to [[MostDimensions]] dimensions, 1 to [[MostMetrics]] metrics,
    * none twice; each, and the filter's, offered by `property` ([[Fault.Unoffered]] otherwise);
    * the order's among those asked; `rows` from 1 to [[MostRows]].
    */
  def of(
      property: Opened,
      dimensions: Seq[Dimension],
      metrics: Seq[Metric],
      dates: DateSpan,
      filter: Option[Filter],
      order: Option[Order],
      rows: Int
  ): Either[Fault, Asked] = {
    val dims = dimensions.toVector
    val mets = metrics.toVector
    def unless(fault: Option[String]): Either[Fault, Unit] = fault.map(Fault.Bad(_)).toLeft(())
    val unofferedDimensions = (dims ++ filter.map(_.on)).distinct.filterNot(property.dimensions)
    val unofferedMetrics = mets.filterNot(property.metrics)
    for {
      _ <- unless(
        Option.when(mets.isEmpty || mets.size > MostMetrics)(
          s"A report asks 1 to $MostMetrics metrics; this asks ${mets.size}."
        )
      )
      _ <- unless(
        Option.when(dims.size > MostDimensions)(
          s"A report asks at most $MostDimensions dimensions; this asks ${dims.size}."
        )
      )
      _ <- unless(
        Collect
          .firstRepeat(dims)
          .map(d => s"The dimension ${Dimension.value(d)} is asked twice.")
          .orElse(
            Collect.firstRepeat(mets).map(m => s"The metric ${Metric.value(m)} is asked twice.")
          )
      )
      _ <- Either.cond(
        unofferedDimensions.isEmpty && unofferedMetrics.isEmpty,
        (),
        Fault.Unoffered(unofferedDimensions, unofferedMetrics)
      )
      _ <- unless(order.collect {
        case Order.ByMetric(m, _) if !mets.contains(m) =>
          s"The order's field, ${Metric.value(m)}, is not among those asked."
        case Order.ByDimension(d, _) if !dims.contains(d) =>
          s"The order's field, ${Dimension.value(d)}, is not among those asked."
      })
      _ <- unless(
        Option.when(rows < 1 || rows > MostRows)(
          s"A report reads 1 to $MostRows rows; this asks $rows."
        )
      )
    } yield Asked(property, dims, mets, dates, filter, order, rows)
  }
}

/** A report's completeness caveat: rows withheld below Google's threshold, a sampled count, or
  * rows rolled into "(other)".
  */
enum Flag derives CanEqual {
  case Thresholded, Sampled, OtherRow
}

/** One row, in the report's column order: every value as Google wrote it. */
final case class Row(keys: Vector[String], values: Vector[String]) derives CanEqual

/** A report: `totals` holds each metric's total over every row matched, none when no row matched;
  * `rowCount` is how many rows matched, `rows` those read among them.
  */
final case class Report(
    dimensions: Vector[Dimension],
    metrics: Vector[Metric],
    rows: Vector[Row],
    totals: Vector[String],
    flags: Set[Flag],
    rowCount: Int
) derives CanEqual

/** The declared names a property's metadata does not offer. */
final case class Lacking(dimensions: Vector[Dimension], metrics: Vector[Metric]) derives CanEqual

/** Why a property could not be read. */
enum AnalyticsError derives CanEqual {
  case Google(failure: GoogleFailure)

  /** Google refused the report as asked (400), the names incompatible for one: `said`, Google's
    * message, empty when it gave none.
    */
  case Refused(said: String)

  /** What the model is told: of a refusal, Google's message too, as [[Quoted]] writes it. */
  def message: String = this match {
    case Google(failure) => failure.message(AnalyticsRest.Name, Some(AnalyticsRest.Cloud))
    case Refused(said) =>
      s"${AnalyticsRest.Name} refused that report as asked (some dimensions and metrics cannot be " +
        "reported together, for one). Try other names or days." +
        (if (said.isEmpty) "" else s" Google said: ${Quoted(said)}")
  }

  /** What the operator's log is told, beside the model's words: never Google's message. */
  def logged: Option[String] = this match {
    case Google(failure) => failure.logged(AnalyticsRest.Name, Some(AnalyticsRest.Cloud))
    case Refused(_) => Some(s"${AnalyticsRest.Name} answered 400")
  }
}

/** Text from outside grit as a JSON string, so no quote or line break in it reads as grit's:
  * its first [[Quoted.Most]] characters, then `…` when it held more.
  */
private[analytics] object Quoted {

  /** The most characters quoted: 300. */
  val Most: Int = 300

  def apply(text: String): String =
    JsonString.quoted(if (text.length > Most) text.take(Most) + "…" else text)
}
