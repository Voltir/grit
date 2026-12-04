package grit.mcp.analytics

import java.time.LocalDate

import grit.mcp.analytics.AnalyticsFixtures.{
  blog,
  crawlers,
  dimension,
  metric,
  name,
  opened,
  properties,
  site,
  span
}
import grit.mcp.analytics.DateSpan.Day

import utest.*

/** [[AnalyticsTools]]' arguments, menu and report as the model reads them. */
object AnalyticsToolsTests extends TestSuite {

  /** `arguments` read as a call of the tool over `site` and `blog`. */
  private def call(arguments: ujson.Obj): Either[String, AnalyticsTools.Asking] =
    AnalyticsTools
      .report(properties(site, blog))
      .spec
      .args
      .read(arguments)
      .left
      .map(_.message)

  /** The description's lines after its first, the one every menu shares. */
  private def menu(declared: Property*): Vector[String] =
    AnalyticsTools.report(properties(declared*)).spec.does.split("\n").toVector.drop(1)

  private val webDimensions =
    "- dimensions: date (the day, as YYYYMMDD), pagePath (the page's path), pageTitle (the " +
      "page's title), sessionSourceMedium (where the visit came from, as source / medium), " +
      "country (the visitor's country), deviceCategory (desktop, mobile or tablet)"

  private val webMetrics =
    "- metrics: screenPageViews (pages viewed), activeUsers (people who visited), sessions " +
      "(visits), engagementRate (the share of visits that engaged), eventCount (events of any " +
      "kind)"

  val tests = Tests {
    test("the description lists each property and the names declared for it") {
      AnalyticsTools.report(properties(site)).spec.does ==>
        "Read how people use a website or app, from Google Analytics: one report of one " +
        "property, its rows grouped by 0 to 3 dimensions and counted by 1 to 5 metrics, over a " +
        "range of days in the property's time zone (by default the seven days through " +
        "yesterday). Each answer gives the totals, says when Google withheld, estimated or " +
        "grouped rows, and warns when the newest two days, whose counts may still grow, are in " +
        "the range. Name dimensions and metrics as Google Analytics' API does: below are the " +
        "ones that mean something on each property, and any other the property offers works " +
        "too.\nProperties: site (the site's readers).\nOn site:\n" + webDimensions + "\n" +
        webMetrics
    }

    test("a menu two properties share is listed once, and one of a property's own apart") {
      (menu(site, blog), menu(crawlers, site, blog)) ==> (
        Vector(
          "Properties: site (the site's readers); blog (the blog's readers).",
          "On site and blog:",
          webDimensions,
          webMetrics
        ),
        Vector(
          "Properties: crawlers (visits by crawlers); site (the site's readers); blog (the " +
            "blog's readers).",
          "On crawlers:",
          "- dimensions: customEvent:crawler (the crawler's name)",
          "- metrics: eventCount (visits)",
          "On site and blog:",
          webDimensions,
          webMetrics
        )
      )
    }

    test("the schema offers the declared properties by name, and needs a property and metrics") {
      val schema = AnalyticsTools.report(properties(site, blog)).spec.schema(false).parameters
      (
        schema("properties")("property")("enum"),
        schema("required"),
        schema("properties").obj.keys.toVector
      ) ==> (
        ujson.Arr("site", "blog"),
        ujson.Arr("property", "metrics"),
        Vector("property", "dimensions", "metrics", "start", "end", "filter", "rows")
      )
    }

    test(
      "a call leaving the days out asks the seven days through yesterday, and one naming one day " +
        "has the other defaulted"
    ) {
      val base = ujson.Obj("property" -> "blog", "metrics" -> ujson.Arr("sessions"))
      def days(more: (String, ujson.Value)*): Either[String, DateSpan] =
        call(ujson.Obj.from(base.value ++ more)).map(_.dates)
      (
        call(base),
        days("start" -> "today"),
        days("start" -> "3daysAgo"),
        days("end" -> "2026-11-30"),
        days("end" -> "yesterday"),
        days("start" -> "2026-11-01", "end" -> "2026-11-02")
      ) ==> (
        Right(
          AnalyticsTools.Asking(
            name("blog"),
            Vector.empty,
            Vector(metric("sessions")),
            span(Day.Ago(7), Day.Ago(1)),
            None,
            25
          )
        ),
        Right(span(Day.Ago(0), Day.Ago(0))),
        Right(span(Day.Ago(3), Day.Ago(1))),
        Right(span(Day.On(LocalDate.of(2026, 11, 24)), Day.On(LocalDate.of(2026, 11, 30)))),
        Right(span(Day.Ago(7), Day.Ago(1))),
        Right(span(Day.On(LocalDate.of(2026, 11, 1)), Day.On(LocalDate.of(2026, 11, 2))))
      )
    }

    test("a filter is read as its dimension, its test and its text") {
      call(
        ujson.Obj(
          "property" -> "site",
          "metrics" -> ujson.Arr("eventCount"),
          "dimensions" -> ujson.Arr("pagePath", "date"),
          "filter" -> ujson.Obj("on" -> "pagePath", "test" -> "begins", "value" -> "/blog"),
          "rows" -> 7
        )
      ).map(a => (a.dimensions, a.filter, a.rows)) ==> Right(
        (
          Vector(dimension("pagePath"), dimension("date")),
          Filter.of(dimension("pagePath"), Filter.Test.BeginsWith, "/blog").toOption,
          7
        )
      )
    }

    test("each malformed argument is refused in words naming it") {
      def asking(more: (String, ujson.Value)*): Either[String, AnalyticsTools.Asking] =
        call(ujson.Obj.from(Vector("property" -> ujson.Str("site")) ++ more))
      val metrics = "metrics" -> ujson.Arr("sessions")
      (
        asking(metrics, "start" -> "last week"),
        asking(metrics, "start" -> "2daysAgo", "end" -> "5daysAgo"),
        asking(metrics, "dimensions" -> ujson.Arr("a", "b", "c", "d")),
        asking("metrics" -> ujson.Arr()),
        asking("metrics" -> ujson.Arr("page views")),
        asking(
          metrics,
          "filter" -> ujson.Obj("on" -> "pagePath", "test" -> "exact", "value" -> "")
        ),
        asking(metrics, "rows" -> 101),
        call(ujson.Obj("property" -> "shop", "metrics" -> ujson.Arr("sessions")))
      ) ==> (
        Left(
          "last week is not a day: write YYYY-MM-DD, today, yesterday or NdaysAgo, such as 28daysAgo."
        ),
        Left("The start, 2 days ago, is after the end, 5 days ago."),
        Left("`dimensions` takes a list of 0 to 3 texts, not [\"a\",\"b\",\"c\",\"d\"]."),
        Left("`metrics` takes a list of 1 to 5 texts, not []."),
        Left("A metric's name holds no space; \"page views\" does."),
        Left("A filter needs some text to match."),
        Left("`rows` takes a whole number from 1 to 100, not 101."),
        Left("`property` takes one of `site`, `blog`, not \"shop\".")
      )
    }

    test(
      "a report's rows run in time order by a dated dimension asked, else by the first metric, most first"
    ) {
      def ordered(dimensions: String*): Option[Option[Order]] =
        AnalyticsTools
          .Asking(
            name("site"),
            dimensions.map(dimension).toVector,
            Vector(metric("sessions"), metric("activeUsers")),
            AnalyticsFixtures.week,
            None,
            25
          )
          .against(opened)
          .toOption
          .map(_.order)
      (ordered("pagePath", "date"), ordered("country")) ==> (
        Some(Some(Order.ByDimension(dimension("date"), false))),
        Some(Some(Order.ByMetric(metric("sessions"), true)))
      )
    }

    test("names the property does not offer, the filter's among them, are Unoffered") {
      AnalyticsTools
        .Asking(
          name("site"),
          Vector(dimension("pagepath")),
          Vector(metric("sessions"), metric("crawls")),
          AnalyticsFixtures.week,
          Filter.of(dimension("landingPage"), Filter.Test.Exact, "/").toOption,
          25
        )
        .against(opened) ==> Left(
        Asked.Fault.Unoffered(
          Vector(dimension("pagepath"), dimension("landingPage")),
          Vector(metric("crawls"))
        )
      )
    }
  }
}
