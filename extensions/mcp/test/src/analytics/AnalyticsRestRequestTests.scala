package grit.mcp.analytics

import java.time.{LocalDate, ZoneId}

import grit.core.clock.Clock
import grit.mcp.analytics.AnalyticsFixtures.{dimension, metric, opened, site, span, week}
import grit.mcp.analytics.DateSpan.Day
import grit.mcp.google.GoogleFailure

import utest.*

/** What only the fake shows: the reports [[AnalyticsRest]] asks for, how it reads what Google
  * leaves out, and each failure Google answers.
  */
object AnalyticsRestRequestTests extends TestSuite {

  private def withFake[A](body: FakeAnalytics => A): A = {
    val fake = FakeAnalytics.start()
    try body(fake)
    finally fake.stop()
  }

  private def asked(
      dates: DateSpan = week,
      filter: Option[Filter] = None,
      order: Option[Order] = None,
      rows: Int = 3
  ): Asked =
    Asked
      .of(
        opened,
        Vector(dimension("pagePath")),
        Vector(metric("screenPageViews"), metric("activeUsers")),
        dates,
        filter,
        order,
        rows
      )
      .fold(why => throw new java.lang.AssertionError(why.toString), identity)

  private def read(fake: FakeAnalytics, asking: Asked = asked()): Either[AnalyticsError, Report] =
    fake.rest(Clock.system()).report(asking)

  /** A 200 answer of `body`, read as a report. */
  private def answered(body: String): Either[AnalyticsError, Report] =
    withFake { fake =>
      fake.answeringReports(200, body)
      read(fake)
    }

  val tests = Tests {
    test("a report is posted to its property's runReport, asking totals and its rows as a string") {
      val (paths, bodies) = withFake { fake =>
        read(fake, asked(rows = 25))
        (fake.paths, fake.reports)
      }
      (paths, bodies) ==> (
        Vector("properties/1234:runReport"),
        Vector(
          ujson.Obj(
            "dimensions" -> ujson.Arr(ujson.Obj("name" -> "pagePath")),
            "metrics" -> ujson.Arr(
              ujson.Obj("name" -> "screenPageViews"),
              ujson.Obj("name" -> "activeUsers")
            ),
            "dateRanges" -> ujson.Arr(
              ujson.Obj("startDate" -> "7daysAgo", "endDate" -> "yesterday")
            ),
            "limit" -> "25",
            "metricAggregations" -> ujson.Arr("TOTAL")
          )
        )
      )
    }

    test("dates go as Google writes them, a filter as a string filter, an order by its field") {
      val bodies = withFake { fake =>
        Vector(
          asked(
            dates = span(Day.On(LocalDate.parse("2026-11-01")), Day.Ago(0)),
            filter = Filter.of(dimension("country"), Filter.Test.BeginsWith, "Ja").toOption,
            order = Some(Order.ByMetric(metric("activeUsers"), descending = true))
          ),
          asked(
            filter = Filter.of(dimension("pagePath"), Filter.Test.Contains, "/blog").toOption,
            order = Some(Order.ByDimension(dimension("pagePath"), descending = false))
          ),
          asked(filter = Filter.of(dimension("pagePath"), Filter.Test.Exact, "/").toOption)
        ).foreach(read(fake, _))
        fake.reports
      }
      bodies.map(b =>
        (b("dateRanges"), b.obj.get("dimensionFilter"), b.obj.get("orderBys"))
      ) ==> Vector(
        (
          ujson.Arr(ujson.Obj("startDate" -> "2026-11-01", "endDate" -> "today")),
          Some(
            ujson.Obj(
              "filter" -> ujson.Obj(
                "fieldName" -> "country",
                "stringFilter" -> ujson.Obj(
                  "matchType" -> "BEGINS_WITH",
                  "value" -> "Ja",
                  "caseSensitive" -> false
                )
              )
            )
          ),
          Some(
            ujson.Arr(
              ujson.Obj("metric" -> ujson.Obj("metricName" -> "activeUsers"), "desc" -> true)
            )
          )
        ),
        (
          ujson.Arr(ujson.Obj("startDate" -> "7daysAgo", "endDate" -> "yesterday")),
          Some(
            ujson.Obj(
              "filter" -> ujson.Obj(
                "fieldName" -> "pagePath",
                "stringFilter" -> ujson.Obj(
                  "matchType" -> "CONTAINS",
                  "value" -> "/blog",
                  "caseSensitive" -> false
                )
              )
            )
          ),
          Some(
            ujson.Arr(
              ujson.Obj("dimension" -> ujson.Obj("dimensionName" -> "pagePath"), "desc" -> false)
            )
          )
        ),
        (
          ujson.Arr(ujson.Obj("startDate" -> "7daysAgo", "endDate" -> "yesterday")),
          Some(
            ujson.Obj(
              "filter" -> ujson.Obj(
                "fieldName" -> "pagePath",
                "stringFilter" -> ujson.Obj(
                  "matchType" -> "EXACT",
                  "value" -> "/",
                  "caseSensitive" -> false
                )
              )
            )
          ),
          None
        )
      )
    }

    test("a report's rows, totals and row count are Google's, every value its string") {
      withFake(read(_)) ==> Right(
        Report(
          dimensions = Vector(dimension("pagePath")),
          metrics = Vector(metric("screenPageViews"), metric("activeUsers")),
          rows = Vector(
            Row(Vector("/"), Vector("1204", "811")),
            Row(Vector("/pricing"), Vector("390", "277")),
            Row(Vector("/blog/\"quoted\" title"), Vector("96", "88"))
          ),
          totals = Vector("1811", "1102"),
          flags = Set.empty,
          rowCount = 42
        )
      )
    }

    test("each completeness flag is read from its own field of the metadata") {
      Vector(
        """{"metadata":{"subjectToThresholding":true}}""",
        """{"metadata":{"samplingMetadatas":[{"samplesReadCount":"1000","samplingSpaceSize":"9000"}]}}""",
        """{"metadata":{"dataLossFromOtherRow":true}}""",
        """{"metadata":{"subjectToThresholding":false,"samplingMetadatas":[],"dataLossFromOtherRow":false}}"""
      ).map(answered(_).map(_.flags)) ==> Vector(
        Right(Set(Flag.Thresholded)),
        Right(Set(Flag.Sampled)),
        Right(Set(Flag.OtherRow)),
        Right(Set.empty)
      )
    }

    test("what Google leaves out reads as none: no rows, no totals, no flags, a count of 0") {
      answered("""{"metadata":{}}""") ==> Right(
        Report(Vector.empty, Vector.empty, Vector.empty, Vector.empty, Set.empty, 0)
      )
    }

    test("a row whose values do not fit the report's columns is malformed") {
      answered(
        """{"dimensionHeaders":[{"name":"pagePath"}],"metricHeaders":[{"name":"sessions"}],""" +
          """"rows":[{"dimensionValues":[{"value":"/"}],"metricValues":[]}]}"""
      ) ==> Left(
        AnalyticsError.Google(
          GoogleFailure.Malformed(
            "a row's values do not fit the report's 1 dimensions and 1 metrics"
          )
        )
      )
    }

    test("totals that do not fit the report's metrics are malformed") {
      answered(
        """{"metricHeaders":[{"name":"sessions"},{"name":"activeUsers"}],""" +
          """"totals":[{"metricValues":[{"value":"12"}]}]}"""
      ) ==> Left(
        AnalyticsError.Google(
          GoogleFailure.Malformed("the totals do not fit the report's 2 metrics")
        )
      )
    }

    test(
      "a row count not a whole number, a flag not true or false, or a value not text is malformed"
    ) {
      Vector(
        """{"rowCount":12.5}""",
        """{"metadata":{"subjectToThresholding":"yes"}}""",
        """{"metricHeaders":[{"name":"sessions"}],"rows":[{"metricValues":[{"value":12}]}]}"""
      ).map(answered) ==> Vector(
        Left(AnalyticsError.Google(GoogleFailure.Malformed("rowCount: not a count"))),
        Left(
          AnalyticsError.Google(GoogleFailure.Malformed("subjectToThresholding: not true or false"))
        ),
        Left(
          AnalyticsError.Google(GoogleFailure.Malformed("metricValues: a value that is not text"))
        )
      )
    }

    test("names Google finds incompatible are Refused by the status, with Google's message") {
      Vector(
        FakeAnalytics.Refused,
        """{"error":{"code":400,"status":"INVALID_ARGUMENT"}}"""
      ).map(body =>
        withFake { fake =>
          fake.answeringReports(400, body)
          read(fake)
        }
      ) ==> Vector(
        Left(AnalyticsError.Refused("Please remove sessions to make the request compatible.")),
        Left(AnalyticsError.Refused(""))
      )
    }

    test("a spent quota is Busy") {
      withFake { fake =>
        fake.answeringReports(
          429,
          """{"error":{"code":429,"message":"Exhausted property tokens per project per hour.","status":"RESOURCE_EXHAUSTED"}}"""
        )
        read(fake)
      } ==> Left(AnalyticsError.Google(GoogleFailure.Busy(429)))
    }

    test("the Data API not enabled in the project is Off") {
      withFake { fake =>
        fake.answeringReports(
          403,
          """{"error":{"code":403,"status":"PERMISSION_DENIED","details":[{"@type":"type.googleapis.com/google.rpc.ErrorInfo","reason":"SERVICE_DISABLED"}]}}"""
        )
        read(fake)
      } ==> Left(AnalyticsError.Google(GoogleFailure.Off))
    }

    test("a property the account may not view is Hidden") {
      withFake { fake =>
        fake.answeringReports(
          403,
          """{"error":{"code":403,"message":"User does not have sufficient permissions for this property.","status":"PERMISSION_DENIED"}}"""
        )
        read(fake)
      } ==> Left(AnalyticsError.Google(GoogleFailure.Hidden))
    }

    test("a property opens offering its metadata's names, at the zone its one-row report names") {
      withFake(_.rest(Clock.system()).open(site)).map(o =>
        (o.declared, o.dimensions, o.metrics, o.zone)
      ) ==> Right(
        (
          site,
          Set(
            "date",
            "pagePath",
            "pageTitle",
            "sessionSourceMedium",
            "country",
            "deviceCategory",
            "itemName",
            "customEvent:crawler"
          ).map(dimension),
          Set("screenPageViews", "activeUsers", "sessions", "engagementRate", "eventCount")
            .map(metric),
          ZoneId.of("America/New_York")
        )
      )
    }

    test("opening reads the metadata, then one row of yesterday's events") {
      val (paths, bodies) = withFake { fake =>
        fake.rest(Clock.system()).open(site)
        (fake.paths, fake.reports)
      }
      (paths, bodies) ==> (
        Vector("properties/1234/metadata", "properties/1234:runReport"),
        Vector(
          ujson.Obj(
            "metrics" -> ujson.Arr(ujson.Obj("name" -> "eventCount")),
            "dateRanges" -> ujson.Arr(
              ujson.Obj("startDate" -> "yesterday", "endDate" -> "yesterday")
            ),
            "limit" -> "1"
          )
        )
      )
    }

    test("a declared name the metadata lacks is Lacking, named with every other it lacks") {
      val declared = site.copy(
        dimensions = site.dimensions :+ Meant(dimension("customEvent:missing"), "never registered"),
        metrics = site.metrics :+ Meant(metric("fooCount"), "never registered")
      )
      withFake { fake =>
        fake.rest(Clock.system()).open(declared)
      } ==> Left(
        AnalyticsError
          .Lacking(Vector(dimension("customEvent:missing")), Vector(metric("fooCount")))
      )
    }

    test("a report naming no zone, or one no zone is, is malformed") {
      Vector(
        """{"metadata":{}}""",
        """{"metadata":{"timeZone":"Mars/Olympus_Mons"}}"""
      ).map(body =>
        withFake { fake =>
          fake.answeringReports(200, body)
          fake.rest(Clock.system()).open(site)
        }
      ) ==> Vector(
        Left(AnalyticsError.Google(GoogleFailure.Malformed("the report named no time zone"))),
        Left(
          AnalyticsError.Google(
            GoogleFailure.Malformed("the report's time zone, Mars/Olympus_Mons, is not one")
          )
        )
      )
    }
  }
}
