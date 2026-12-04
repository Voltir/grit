package grit.mcp.analytics

import java.net.URI
import java.time.ZoneId

import grit.core.clock.Clock
import grit.mcp.client.Authorizer
import grit.mcp.google.{GoogleFailure, GoogleRequest, GoogleRest}

/** The GA4 Data API at `api`, read-only, as `authorizer` authorises at `clock`'s time. */
final class AnalyticsRest(api: URI, authorizer: Authorizer, clock: Clock) {

  private val google = new GoogleRest[AnalyticsError](authorizer, clock, AnalyticsRest.refined)

  /** `property` opened: its metadata read, then its zone, by one report of a row.
    * [[AnalyticsError.Lacking]] when it declares a name its metadata lacks.
    */
  def open(property: Property): Either[AnalyticsError, Opened] =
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
      lackedDimensions = property.dimensions.map(_.field).filterNot(dimensions)
      lackedMetrics = property.metrics.map(_.field).filterNot(metrics)
      _ <- Either.cond(
        lackedDimensions.isEmpty && lackedMetrics.isEmpty,
        (),
        AnalyticsError.Lacking(lackedDimensions, lackedMetrics)
      )
      zoned <- run(property.id, AnalyticsRest.Zoned)
      zone <- AnalyticsRest.zoneOf(zoned)
    } yield Opened(property, dimensions, metrics, zone)

  /** The report `asked`, with totals. */
  def report(asked: Asked): Either[AnalyticsError, Report] =
    run(asked.property.property.id, AnalyticsRest.request(asked)).flatMap(AnalyticsRest.reportOf)

  /** `body` run as a report of the property `id`. */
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

  /** `answer`'s failure as Analytics'. */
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

  /** The dimensions and metrics a property's metadata offers, by their API names. */
  private def offeredOf(v: ujson.Value): Either[AnalyticsError, (Set[Dimension], Set[Metric])] =
    for {
      dimensionNames <- strings(v, "dimensions", "apiName")
      dimensions <- named(dimensionNames, Dimension.of)
      metricNames <- strings(v, "metrics", "apiName")
      metrics <- named(metricNames, Metric.of)
    } yield (dimensions.toSet, metrics.toSet)

  /** The reporting zone a report's metadata names. */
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
    list(v, of).flatMap(
      _.foldLeft[Either[AnalyticsError, Vector[String]]](Right(Vector.empty)) { (acc, item) =>
        acc.flatMap(kept =>
          field(item, key) match {
            case None => Right(kept :+ "")
            case Some(s) => s.strOpt.map(kept :+ _).toRight(malformed(s"$of: a $key not a string"))
          }
        )
      }
    )

  private def reportOf(v: ujson.Value): Either[AnalyticsError, Report] =
    for {
      dimensionNames <- strings(v, "dimensionHeaders", "name")
      dimensions <- named(dimensionNames, Dimension.of)
      metricNames <- strings(v, "metricHeaders", "name")
      metrics <- named(metricNames, Metric.of)
      raw <- list(v, "rows")
      rows <- raw.foldLeft[Either[AnalyticsError, Vector[Row]]](Right(Vector.empty)) { (acc, r) =>
        acc.flatMap(kept =>
          for {
            keys <- strings(r, "dimensionValues", "value")
            values <- strings(r, "metricValues", "value")
            row <-
              if (keys.size == dimensions.size && values.size == metrics.size)
                Right(Row(keys, values))
              else
                Left(
                  malformed(
                    s"a row's values do not fit the report's ${dimensions.size} dimensions " +
                      s"and ${metrics.size} metrics"
                  )
                )
          } yield kept :+ row
        )
      }
      totals <- list(v, "totals").flatMap(_.headOption match {
        case None => Right(Vector.empty)
        case Some(t) => strings(t, "metricValues", "value")
      })
      rowCount <- field(v, "rowCount") match {
        case None => Right(0)
        case Some(n) =>
          n.numOpt.filter(_.isValidInt).map(_.toInt).toRight(malformed("rowCount: not a count"))
      }
      flags <- flagsOf(field(v, "metadata").getOrElse(ujson.Obj()))
    } yield Report(dimensions, metrics, rows, totals, flags, rowCount)

  /** `names` as Google wrote them, each read by `of`; one it would not take is malformed. */
  private def named[F](
      names: Vector[String],
      of: String => Either[String, F]
  ): Either[AnalyticsError, Vector[F]] =
    names.foldLeft[Either[AnalyticsError, Vector[F]]](Right(Vector.empty)) { (acc, n) =>
      acc.flatMap(kept => of(n).map(kept :+ _).left.map(malformed))
    }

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
