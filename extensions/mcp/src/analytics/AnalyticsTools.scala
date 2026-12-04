package grit.mcp.analytics

import java.time.LocalDate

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
import grit.core.visibility.Integrity
import grit.mcp.analytics.DateSpan.Day

object AnalyticsTools {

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
