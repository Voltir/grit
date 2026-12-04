package grit.mcp.analytics

import java.time.LocalDate

import grit.core.clock.Clock
import grit.core.edge.{Route, ToolRequest}
import grit.core.place.Service
import grit.core.tool.{
  Args,
  ArgsError,
  Believed,
  Field,
  Gate,
  Hosted,
  Retry,
  ToolName,
  ToolSet,
  ToolSpec
}
import grit.core.tool.{Outcome, Tool, Toolbox, Trimmed}
import grit.core.visibility.{Integrity, Provenance, Readers, ResultPart}
import grit.edge.desk.{Run, Tools}
import grit.mcp.analytics.DateSpan.Day
import grit.mcp.google.TableLines
import grit.std.near.Near

/** The requests an analytics edge is sent: [[AnalyticsTools.report]] of one of `properties`, each
  * as `opened` holds it, read over `rest` with today's date in its zone from `clock`, answered as
  * [[AnalyticsTools.answer]] says, or [[Outcome.Failed]] with [[AnalyticsTools.refused]]'s words
  * or an [[AnalyticsError]]'s; `said` hears each failure's cause ([[AnalyticsError.logged]]).
  */
// `clock` is a parameter, rather than a capture-set parameter over `rest`, so the class's
// captures are in its signature (docs/capture-checking.md, "A capset parameter a class's body
// alone uses").
final class AnalyticsTools private (
    clock: Clock,
    rest: AnalyticsRest^{clock},
    service: Service,
    properties: Properties,
    opened: Map[PropertyName, Opened]
) extends Tools {

  def run(route: Route, request: ToolRequest, said: String => Unit): Outcome = {
    val report: Tool.Offered^{clock, said} = AnalyticsTools.report(properties).over { asking =>
      opened.get(asking.property) match {
        // The tool offers only the declared names, and every one is opened.
        case None => Outcome.Failed(s"No property is named ${PropertyName.value(asking.property)}.")
        case Some(property) =>
          asking.against(property) match {
            case Left(fault) => Outcome.Failed(AnalyticsTools.refused(property, fault))
            case Right(asked) =>
              rest.report(asked) match {
                case Left(e) =>
                  e.logged.foreach(why => said(s"analytics_report: $why"))
                  Outcome.Failed(e.message)
                case Right(read) =>
                  AnalyticsTools.answer(
                    service,
                    asked,
                    read,
                    LocalDate.ofInstant(clock.now(), property.zone)
                  )
              }
          }
      }
    }
    Toolbox.of[caps.CapSet^{clock, said}](report) match {
      case Right(box) => Run.request(request, box)
      // The one tool cannot repeat a name.
      case Left(repeated) =>
        Outcome.Failed(s"two analytics tools are named ${ToolName.value(repeated.name)}.")
    }
  }
}

object AnalyticsTools {

  /** The tools serving `properties` at `service`'s place over `rest`, each property opened
    * ([[AnalyticsRest.open]]) in the order declared; or the first that would not open, and why.
    */
  def opening(
      clock: Clock,
      rest: AnalyticsRest^{clock},
      service: Service,
      properties: Properties
  ): Either[(Property, AnalyticsError | Lacking), AnalyticsTools^{clock}] = {
    val opened = properties.all.foldLeft[
      Either[(Property, AnalyticsError | Lacking), Map[PropertyName, Opened]]
    ](Right(Map.empty)) { (done, property) =>
      done.flatMap(o =>
        rest.open(property).left.map((property, _)).map(p => o + (property.name -> p))
      )
    }
    // Matches, not map: a lambda's result may not hold the capability the class captures.
    opened match {
      case Left(failed) => Left(failed)
      case Right(all) => Right(new AnalyticsTools(clock, rest, service, properties, all))
    }
  }

  /** A call's arguments as read: the property it names, and its report but for the order. */
  final case class Asking(
      property: PropertyName,
      dimensions: Vector[Dimension],
      metrics: Vector[Metric],
      dates: DateSpan,
      filter: Option[Filter],
      rows: Int
  ) {

    /** The report asked of `opened`, the property this names as opened, its rows in time order
      * by the first [[Dated]] dimension asked, else by the first metric, most first; or its
      * fault, as [[Asked.of]] finds it.
      */
    def against(opened: Opened): Either[Asked.Fault, Asked] = {
      val order = dimensions
        .find(Dated)
        .map(Order.ByDimension(_, false))
        .orElse(metrics.headOption.map(Order.ByMetric(_, true)))
      Asked.of(opened, dimensions, metrics, dates, filter, order, rows)
    }
  }

  /** The most dimensions a call asks: 3. */
  val DimensionsMost: Int = 3

  /** The most metrics a call asks: 5. */
  val MetricsMost: Int = 5

  /** The most rows a call asks: 100. */
  val RowsMost: Int = 100

  /** How many rows an answer holds when the call names no count: 25. */
  val RowsDefault: Int = 25

  /** The dimensions whose values are dates or times, written in digits: the rows of a report
    * asking one run in time order, and its values are not quoted.
    */
  val Dated: Set[Dimension] = Vector(
    "date",
    "dateHour",
    "dateHourMinute",
    "yearMonth",
    "year",
    "month",
    "week",
    "day",
    "hour",
    "minute"
  ).flatMap(Dimension.of(_).toOption).toSet

  /** `analytics_report` of one of `properties`, its description listing each property and the
    * dimensions and metrics declared for it, a menu shared by several printed once.
    */
  def report(properties: Properties): Hosted[Asking] = new Hosted(
    ToolSpec(
      ToolName("analytics_report"),
      described(properties),
      Args
        .of(
          (
            property = Field.oneOf(
              "The property to report on.",
              PropertyName.value(properties.first.name),
              properties.rest.map(p => PropertyName.value(p.name))*
            ),
            dimensions = Field
              .texts(
                s"What each row is: 0 to $DimensionsMost dimension names, such as pagePath. " +
                  "None gives the totals alone.",
                0,
                DimensionsMost
              )
              .optional,
            metrics = Field.texts(
              s"What each row counts: 1 to $MetricsMost metric names, such as activeUsers. The " +
                "rows are ranked by the first, most first, unless a dimension is a date or a " +
                "time, when they run in time order.",
              1,
              MetricsMost
            ),
            start = Field
              .text(
                "The first day, in the property's time zone: YYYY-MM-DD, today, yesterday or " +
                  "NdaysAgo, such as 28daysAgo. Default: six days before the last day."
              )
              .optional,
            end = Field
              .text(
                "The last day, written as the first is. Default: yesterday, or today when the " +
                  "first day is today."
              )
              .optional,
            filter = Field
              .one(
                "To count only some rows: a dimension, how to match it, and the text to match, " +
                  "ignoring case.",
                Args
                  .of(
                    (
                      on = Field.text("The dimension to match, by name, such as pagePath."),
                      test = Field.oneOf(
                        "exact: the whole value; contains: any part of it; begins: its start.",
                        "exact",
                        "contains",
                        "begins"
                      ),
                      value = Field.text("The text to match.")
                    )
                  )
                  .refine(f =>
                    for {
                      on <- Dimension.of(f.on).left.map(ArgsError.Refused("on", _))
                      filter <- Filter
                        .of(on, testOf(f.test), f.value)
                        .left
                        .map(ArgsError.Refused("value", _))
                    } yield filter
                  )
              )
              .optional,
            rows = Field
              .count(s"How many rows, 1 to $RowsMost. Default: $RowsDefault.", 1, RowsMost)
              .optional
          )
        )
        .refine(a =>
          for {
            property <- properties.all
              .collectFirst { case p if PropertyName.value(p.name) == a.property => p.name }
              .toRight(ArgsError.Refused("property", s"No property is named ${a.property}."))
            dimensions <- named("dimensions", a.dimensions.getOrElse(Nil), Dimension.of)
            metrics <- named("metrics", a.metrics, Metric.of)
            start <- day("start", a.start)
            end <- day("end", a.end)
            dates <- spanOf(start, end)
          } yield Asking(
            property,
            dimensions,
            metrics,
            dates,
            a.filter,
            a.rows.getOrElse(RowsDefault)
          )
        ),
      Retry.Rerun
    ),
    Gate.Free,
    a =>
      s"${PropertyName.value(a.property)}: ${a.metrics.map(Metric.value).mkString(", ")}" +
        (if (a.dimensions.isEmpty) ""
         else s" by ${a.dimensions.map(Dimension.value).mkString(", ")}") +
        s", ${DateSpan.token(a.dates.start)} to ${DateSpan.token(a.dates.end)}",
    Believed.At(Integrity.Untrusted)
  )

  /** The most names a refusal suggests for one it does not offer: 3. */
  val NearestMost: Int = 3

  /** `report`, read for `asked`, as the model reads it, `today` being the day in the property's
    * zone: a head of grit's words naming the property, what it holds, its days and zone, the
    * filter as applied, each metric's total, the completeness caveats Google flagged, that the
    * counts of yesterday and today are early (when the range reaches them), how the rows run
    * and how many more Google has, ending with a markdown table's header when there are rows;
    * then each row its own part at `service`'s place, believed at the cap declared there, one
    * line of that table: each dimension's value as [[Quoted]] writes it (but a [[Dated]]
    * dimension's when it is all digits), then each metric's.
    */
  def answer(service: Service, asked: Asked, report: Report, today: LocalDate): Outcome.Done = {
    def dated(day: Day): LocalDate = day match {
      case Day.On(date) => date
      case Day.Ago(n) => today.minusDays(n.toLong)
    }
    val start = dated(asked.dates.start)
    val end = dated(asked.dates.end)
    val property = asked.property.declared
    val name = PropertyName.value(property.name)
    val totals = Option
      .when(report.totals.nonEmpty)(
        "In all: " + joined(
          report.totals.zip(report.metrics).map((total, m) => s"$total ${Metric.value(m)}")
        ) + "."
      )
      .toVector
    val filtered = asked.filter.map { f =>
      val how = f.test match {
        case Filter.Test.Exact => "is"
        case Filter.Test.Contains => "contains"
        case Filter.Test.BeginsWith => "begins with"
      }
      s"Only rows whose ${Dimension.value(f.on)} $how ${Quoted(f.value)}, ignoring case, are " +
        "counted, in the totals and the rows alike."
    }
    val flagged = Vector(
      Flag.Thresholded ->
        ("Google withheld rows with too few people in them, to protect their privacy, so " +
          "these counts may be low."),
      Flag.Sampled -> "Google estimated these counts from a sample of the data.",
      Flag.OtherRow -> "Google rolled the rows past its limit into one row named \"(other)\"."
    ).collect { case (flag, words) if report.flags.contains(flag) => words }
    val yesterday = today.minusDays(1)
    val early = Option
      .when(!end.isBefore(yesterday) && !start.isAfter(today)) {
        val from = if (start.isAfter(yesterday)) start else yesterday
        s"The counts from $from on are early: Google Analytics may still add to them over the " +
          "next day or two."
      }
      .toVector
    val ranked = asked.order match {
      case Some(Order.ByDimension(d, _)) => s"by ${Dimension.value(d)}, earliest first"
      case Some(Order.ByMetric(m, _)) => s"by ${Metric.value(m)}, most first"
      case None => "in Google's order"
    }
    val top = asked.order match {
      case Some(Order.ByMetric(_, _)) => "top "
      case _ => ""
    }
    val rest =
      if (report.rowCount > report.rows.size)
        s" Google Analytics has ${report.rowCount} rows in all; the totals count them all."
      else ""
    val shown =
      if (report.rows.isEmpty) "No rows match this report."
      else if (report.rows.size == 1) s"The one row, below.$rest"
      else s"The $top${report.rows.size} rows $ranked, each a row of the table below.$rest"
    val table = new TableLines(
      report.dimensions.map(Dimension.value) ++ report.metrics.map(Metric.value)
    )
    val header = if (report.rows.isEmpty) Vector.empty else table.header
    val head = (Vector(
      s"Google Analytics property $name (${property.holds}), $start to $end, in its time zone, " +
        s"${asked.property.zone}."
    ) ++ filtered ++ totals ++ flagged ++ early ++ Vector(shown) ++ header).mkString("\n")
    val bare = report.dimensions.map(Dated)
    val parts = report.rows.map { r =>
      val keys = r.keys.zipWithIndex.map { (key, i) =>
        if (bare.lift(i).contains(true) && key.nonEmpty && key.forall(_.isDigit)) key
        else Quoted(key)
      }
      ResultPart(
        // A row is Google's count of hits that anyone who knows the property's measurement id
        // can send: it vouches nothing below the top, so the cap at the service's place alone
        // decides what it is believed at (Visibility.believed meets the two).
        Provenance(service.place, Integrity.Authority),
        Readers.AtPlace,
        table.row(keys ++ r.values)
      )
    }
    val trimmed = Trimmed.of(head, parts)
    Outcome.Done(trimmed.head, parts = trimmed.parts)
  }

  /** What the model is told of `fault`, of a report asked of `opened`: an unoffered name as one
    * of the other kind, else with the [[NearestMost]] nearest names `opened` offers, those
    * ending in `:` and the name first (`customEvent:crawler` for `crawler`).
    */
  def refused(opened: Opened, fault: Asked.Fault): String = fault match {
    case Asked.Fault.Bad(why) => why
    case Asked.Fault.Unoffered(dimensions, metrics) =>
      val name = PropertyName.value(opened.declared.name)
      def words(asked: String, kind: String, other: String, isOther: Boolean, among: Set[String]) =
        if (isOther) s"$asked is a $other, not a $kind."
        else {
          val sorted = among.toVector.sorted
          val near =
            (sorted
              .filter(_.endsWith(s":$asked")) ++ Near.nearest(asked, sorted, NearestMost)).distinct
              .take(NearestMost)
          s"$name offers no $kind named $asked" +
            (if (near.isEmpty) "." else s"; the nearest it offers: ${near.mkString(", ")}.")
        }
      val offeredDimensions = opened.dimensions.map(Dimension.value)
      val offeredMetrics = opened.metrics.map(Metric.value)
      (dimensions
        .map(Dimension.value)
        .map(d => words(d, "dimension", "metric", offeredMetrics(d), offeredDimensions)) ++ metrics
        .map(Metric.value)
        .map(m => words(m, "metric", "dimension", offeredDimensions(m), offeredMetrics)))
        .mkString(" ")
  }

  /** The one tool, as an edge advertises it for `properties`. */
  def offered(properties: Properties): ToolSet =
    ToolSet.of(Vector(report(properties).entry)).getOrElse(ToolSet.Empty)

  private def described(properties: Properties): String = {
    val all = properties.all
    val menus = all.map(p => (p.dimensions, p.metrics)).distinct
    val listed = menus.map { (dimensions, metrics) =>
      val on = all.filter(p => p.dimensions == dimensions && p.metrics == metrics)
      def glossed(kind: String, meant: Vector[(String, String)]): Vector[String] =
        Option
          .when(meant.nonEmpty)(
            s"- $kind: " + meant.map((field, gloss) => s"$field ($gloss)").mkString(", ")
          )
          .toVector
      (Vector(s"On ${joined(on.map(p => PropertyName.value(p.name)))}:") ++
        glossed("dimensions", dimensions.map(m => (Dimension.value(m.field), m.gloss))) ++
        glossed("metrics", metrics.map(m => (Metric.value(m.field), m.gloss)))).mkString("\n")
    }
    (Vector(
      "Read how people use a website or app, from Google Analytics: one report of one " +
        s"property, its rows grouped by 0 to $DimensionsMost dimensions and counted by 1 to " +
        s"$MetricsMost metrics, over a range of days in the property's time zone (by default " +
        "the seven days through yesterday). Each answer gives the totals, says when Google " +
        "withheld, estimated or grouped rows, and warns when the newest two days, whose counts " +
        "may still grow, are in the range. Name dimensions and metrics as Google Analytics' API " +
        "does: below are the ones that mean something on each property, and any other the " +
        "property offers works too.",
      "Properties: " + all
        .map(p => s"${PropertyName.value(p.name)} (${p.holds})")
        .mkString("; ") + "."
    ) ++ listed).mkString("\n")
  }

  /** `names` joined as a person lists them: `a`, `a and b`, `a, b and c`. */
  private def joined(names: Vector[String]): String = names match {
    case init :+ last if init.nonEmpty => s"${init.mkString(", ")} and $last"
    case _ => names.mkString
  }

  private def testOf(word: String): Filter.Test = word match {
    case "exact" => Filter.Test.Exact
    case "begins" => Filter.Test.BeginsWith
    case _ => Filter.Test.Contains
  }

  /** Each of `texts` read by `of`, refused at `field` in `of`'s words. */
  private def named[F](
      field: String,
      texts: List[String],
      of: String => Either[String, F]
  ): Either[ArgsError, Vector[F]] =
    texts.foldLeft[Either[ArgsError, Vector[F]]](Right(Vector.empty)) { (read, text) =>
      read.flatMap(done => of(text).left.map(ArgsError.Refused(field, _)).map(done :+ _))
    }

  /** A day as a call writes it: `today`, `yesterday`, `NdaysAgo` or YYYY-MM-DD. */
  private def day(field: String, raw: Option[String]): Either[ArgsError, Option[Day]] =
    raw.map(_.trim) match {
      case None => Right(None)
      case Some("today") => Right(Some(Day.Ago(0)))
      case Some("yesterday") => Right(Some(Day.Ago(1)))
      case Some(s) =>
        val ago = Option
          .when(s.endsWith("daysAgo"))(s.stripSuffix("daysAgo"))
          .filter(n => n.nonEmpty && n.forall(_.isDigit))
          .flatMap(_.toIntOption)
          .map(Day.Ago(_))
        ago
          .orElse(scala.util.Try(LocalDate.parse(s)).toOption.map(Day.On(_)))
          .map(Some(_))
          .toRight(
            ArgsError.Refused(
              field,
              s"$s is not a day: write YYYY-MM-DD, today, yesterday or NdaysAgo, such as " +
                "28daysAgo."
            )
          )
    }

  /** The span from `start` to `end`, each absent one defaulted: the last day yesterday, or today
    * when the first is; the first six days before the last.
    */
  private def spanOf(start: Option[Day], end: Option[Day]): Either[ArgsError, DateSpan] = {
    val last = end.getOrElse(if (start.contains(Day.Ago(0))) Day.Ago(0) else Day.Ago(1))
    val first = start.getOrElse(last match {
      case Day.Ago(n) => Day.Ago(n + 6)
      case Day.On(d) => Day.On(d.minusDays(6))
    })
    DateSpan.of(first, last).left.map(ArgsError.Refused("start", _))
  }
}
