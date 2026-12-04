package grit.mcp.analytics

import java.net.URI
import java.time.ZoneId

import grit.core.clock.Clock
import grit.mcp.client.Authorizer
import grit.mcp.google.{GoogleFailure, GoogleRequest, GoogleRest}
import grit.std.either.Traversal

/** The GA4 Data API, read-only. */
final class AnalyticsRest(api: URI, authorizer: Authorizer, clock: Clock) {

  private val google = new GoogleRest[AnalyticsError](authorizer, clock, AnalyticsRest.refined)

  /** `property` opened by its metadata and one report of a row, which names its zone: [[Lacking]]
    * the declared names its metadata does not offer, and `Google(Malformed)` when the report
    * names no zone.
    */
  def open(property: Property): Either[AnalyticsError | Lacking, Opened] =
    for {
      metadata <- failed(
        google.json(
          GoogleRequest(
            AnalyticsRest.Name,
            api,
            s"properties/${PropertyId.value(property.id)}/metadata"
          )
        )
      )
      offered <- AnalyticsRest.offeredOf(metadata)
      (dimensions, metrics) = offered
      zoned <- run(property.id, AnalyticsRest.Zoned)
      zone <- AnalyticsRest.zoneOf(zoned)
      opened <- Opened.of(property, dimensions, metrics, zone)
    } yield opened

  def report(asked: Asked): Either[AnalyticsError, Report] =
    run(asked.property.declared.id, AnalyticsRest.request(asked)).flatMap(AnalyticsRest.reportOf)

  private def run(id: PropertyId, body: ujson.Obj): Either[AnalyticsError, ujson.Value] =
    failed(
      google.json(
        GoogleRequest(
          AnalyticsRest.Name,
          api,
          s"properties/${PropertyId.value(id)}:runReport",
          json = Some(body)
        )
      )
    )

  private def failed[A](
      answer: Either[GoogleFailure | AnalyticsError, A]
  ): Either[AnalyticsError, A] =
    answer.left.map {
      case shared: GoogleFailure => AnalyticsError.Google(shared)
      case own: AnalyticsError => own
    }
}

object AnalyticsRest {

  /** The GA4 Data API, v1beta. */
  val Api: String = "https://analyticsdata.googleapis.com/v1beta/"

  /** The scope grit's token asks for: reading the properties the account may view. */
  val ReadOnly: Set[String] = Set("https://www.googleapis.com/auth/analytics.readonly")

  /** The API's name in a person's words. */
  private[analytics] val Name: String = "Google Analytics"

  /** The API's entry in a Google Cloud project's API library. */
  // Not the older "Google Analytics API", a different entry.
  private[analytics] val Cloud: String = "Google Analytics Data API"

  /** Analytics' own reading of a refusal, before the table its APIs share. */
  private val refined: (Int, Vector[String], String) -> Option[AnalyticsError] =
    (status, _, said) => Option.when(status == 400)(AnalyticsError.Refused(said))

  /** The report that learns a property's zone, which its metadata does not say: one row of
    * yesterday's events.
    */
  private val Zoned: ujson.Obj = ujson.Obj(
    "metrics" -> ujson.Arr(ujson.Obj("name" -> "eventCount")),
    "dateRanges" -> ujson.Arr(ujson.Obj("startDate" -> "yesterday", "endDate" -> "yesterday")),
    "limit" -> "1"
  )

  private def offeredOf(v: ujson.Value): Either[AnalyticsError, (Set[Dimension], Set[Metric])] =
    for {
      dimensionNames <- strings(v, "dimensions", "apiName")
      dimensions <- named(dimensionNames, Dimension.of)
      metricNames <- strings(v, "metrics", "apiName")
      metrics <- named(metricNames, Metric.of)
    } yield (dimensions.toSet, metrics.toSet)

  private def zoneOf(v: ujson.Value): Either[AnalyticsError, ZoneId] =
    field(v, "metadata").flatMap(field(_, "timeZone")) match {
      case None => Left(malformed("the report named no time zone"))
      case Some(z) =>
        z.strOpt
          .flatMap(s => scala.util.Try(ZoneId.of(s)).toOption)
          .toRight(
            malformed(s"the report's time zone, ${z.strOpt.getOrElse(z.toString)}, is not one")
          )
    }

  /** An answer of a shape this reader does not read: `why`. */
  private def malformed(why: String): AnalyticsError =
    AnalyticsError.Google(GoogleFailure.Malformed(why))

  /** The body of `asked`'s report, its totals asked too. */
  private def request(asked: Asked): ujson.Obj = {
    val body = ujson.Obj(
      "dimensions" -> ujson.Arr.from(
        asked.dimensions.map(d => ujson.Obj("name" -> Dimension.value(d)))
      ),
      "metrics" -> ujson.Arr.from(asked.metrics.map(m => ujson.Obj("name" -> Metric.value(m)))),
      "dateRanges" -> ujson.Arr(
        ujson.Obj(
          "startDate" -> DateSpan.token(asked.dates.start),
          "endDate" -> DateSpan.token(asked.dates.end)
        )
      ),
      "limit" -> asked.rows.toString,
      "metricAggregations" -> ujson.Arr("TOTAL")
    )
    asked.filter.foreach(f => body("dimensionFilter") = filterOf(f))
    asked.order.foreach(o => body("orderBys") = ujson.Arr(orderOf(o)))
    body
  }

  private def filterOf(filter: Filter): ujson.Obj =
    ujson.Obj(
      "filter" -> ujson.Obj(
        "fieldName" -> Dimension.value(filter.on),
        "stringFilter" -> ujson.Obj(
          "matchType" -> (filter.test match {
            case Filter.Test.Exact => "EXACT"
            case Filter.Test.Contains => "CONTAINS"
            case Filter.Test.BeginsWith => "BEGINS_WITH"
          }),
          "value" -> filter.value,
          "caseSensitive" -> false
        )
      )
    )

  private def orderOf(order: Order): ujson.Obj = order match {
    case Order.ByMetric(m, descending) =>
      ujson.Obj("metric" -> ujson.Obj("metricName" -> Metric.value(m)), "desc" -> descending)
    case Order.ByDimension(d, descending) =>
      ujson.Obj(
        "dimension" -> ujson.Obj("dimensionName" -> Dimension.value(d)),
        "desc" -> descending
      )
  }

  /** `v`'s field `key`, absent when Google left it out, as it leaves out every empty value. */
  private def field(v: ujson.Value, key: String): Option[ujson.Value] =
    v.objOpt.flatMap(_.get(key))

  /** `v`'s list `key`: none when absent. */
  private def list(v: ujson.Value, key: String): Either[AnalyticsError, Vector[ujson.Value]] =
    field(v, key) match {
      case None => Right(Vector.empty)
      case Some(l) => l.arrOpt.map(_.toVector).toRight(malformed(s"$key: not a list"))
    }

  /** The strings under `key` in each of `v`'s list `of`: none when absent. */
  private def strings(
      v: ujson.Value,
      of: String,
      key: String
  ): Either[AnalyticsError, Vector[String]] =
    list(v, of).flatMap(items =>
      Traversal.traverse(items)(item =>
        field(item, key) match {
          case None => Right("")
          case Some(s) => s.strOpt.toRight(malformed(s"$of: a $key that is not text"))
        }
      )
    )

  private def reportOf(v: ujson.Value): Either[AnalyticsError, Report] =
    for {
      dimensionNames <- strings(v, "dimensionHeaders", "name")
      dimensions <- named(dimensionNames, Dimension.of)
      metricNames <- strings(v, "metricHeaders", "name")
      metrics <- named(metricNames, Metric.of)
      raw <- list(v, "rows")
      rows <- Traversal.traverse(raw)(r =>
        for {
          keys <- strings(r, "dimensionValues", "value")
          values <- strings(r, "metricValues", "value")
          row <- Either.cond(
            keys.size == dimensions.size && values.size == metrics.size,
            Row(keys, values),
            malformed(
              s"a row's values do not fit the report's ${dimensions.size} dimensions " +
                s"and ${metrics.size} metrics"
            )
          )
        } yield row
      )
      totals <- list(v, "totals").flatMap(_.headOption match {
        case None => Right(Vector.empty)
        case Some(t) => strings(t, "metricValues", "value")
      })
      _ <- Either.cond(
        totals.isEmpty || totals.size == metrics.size,
        (),
        malformed(s"the totals do not fit the report's ${metrics.size} metrics")
      )
      rowCount <- field(v, "rowCount") match {
        case None => Right(0)
        case Some(n) =>
          n.numOpt.filter(_.isValidInt).map(_.toInt).toRight(malformed("rowCount: not a count"))
      }
      flags <- flagsOf(field(v, "metadata").getOrElse(ujson.Obj()))
    } yield Report(dimensions, metrics, rows, totals, flags, rowCount)

  /** A name of Google's that `of` would not take is malformed. */
  private def named[F](
      names: Vector[String],
      of: String => Either[String, F]
  ): Either[AnalyticsError, Vector[F]] =
    Traversal.traverse(names)(n => of(n).left.map(malformed))

  private def flagsOf(metadata: ujson.Value): Either[AnalyticsError, Set[Flag]] = {
    def flag(key: String, as: Flag): Either[AnalyticsError, Option[Flag]] =
      field(metadata, key) match {
        case None => Right(None)
        case Some(b) =>
          b.boolOpt.map(Option.when(_)(as)).toRight(malformed(s"$key: not true or false"))
      }
    for {
      thresholded <- flag("subjectToThresholding", Flag.Thresholded)
      samples <- list(metadata, "samplingMetadatas")
      other <- flag("dataLossFromOtherRow", Flag.OtherRow)
    } yield (thresholded.toSet ++ Option.when(samples.nonEmpty)(Flag.Sampled) ++ other.toSet)
  }
}
