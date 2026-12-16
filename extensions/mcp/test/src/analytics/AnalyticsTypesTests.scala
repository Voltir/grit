package grit.mcp.analytics

import java.time.LocalDate

import grit.mcp.analytics.AnalyticsFixtures.{dimension, id, metric, name, opened, site, week}
import grit.mcp.analytics.DateSpan.Day

import utest.*

/** What the analytics reader's types take and refuse. */
object AnalyticsTypesTests extends TestSuite {

  private def asked(
      dimensions: Seq[String] = Vector("pagePath"),
      metrics: Seq[String] = Vector("sessions"),
      filter: Option[Filter] = None,
      order: Option[Order] = None,
      rows: Int = 25
  ): Either[Asked.Fault, Asked] =
    Asked.of(opened, dimensions.map(dimension), metrics.map(metric), week, filter, order, rows)

  val tests = Tests {
    test("a property id is its digits alone") {
      Vector("1234", "", "12a4", " 1234").map(PropertyId.of(_).map(PropertyId.value)) ==> Vector(
        Right("1234"),
        Left("A property's id is its digits, as Google Analytics shows it; \"\" is not."),
        Left("A property's id is its digits, as Google Analytics shows it; \"12a4\" is not."),
        Left("A property's id is its digits, as Google Analytics shows it; \" 1234\" is not.")
      )
    }

    test("a property name is 1 to 40 lower-case letters, digits or dashes") {
      Vector("crawl-log2", "Site", "", "a" * 40, "a" * 41).map(
        PropertyName.of(_).map(PropertyName.value(_).length)
      ) ==> Vector(
        Right(10),
        Left("A property's name is 1 to 40 lower-case letters, digits or dashes; \"Site\" is not."),
        Left("A property's name is 1 to 40 lower-case letters, digits or dashes; \"\" is not."),
        Right(40),
        Left(
          s"A property's name is 1 to 40 lower-case letters, digits or dashes; \"${"a" * 41}\" is not."
        )
      )
    }

    test("a field name is refused empty, holding a space, or over 200 characters") {
      (
        Vector("customEvent:crawler", "", "page path", "a" * 201).map(
          Dimension.of(_).map(Dimension.value)
        ),
        Metric.of("active users").map(Metric.value)
      ) ==> (
        Vector(
          Right("customEvent:crawler"),
          Left("A dimension's name is empty."),
          Left("A dimension's name holds no space; \"page path\" does."),
          Left("A dimension's name is at most 200 characters; this is 201.")
        ),
        Left("A metric's name holds no space; \"active users\" does.")
      )
    }

    test("the declared properties are at least one, their names distinct") {
      val other = Properties.web(name("shop"), id("99"), "the shop")
      Vector(
        Vector(site, other),
        Vector.empty,
        Vector(site, other, site.copy(id = id("5")))
      ).map(Properties.of(_).map(_.all.map(_.name).map(PropertyName.value))) ==> Vector(
        Right(Vector("site", "shop")),
        Left("No property is declared."),
        Left("Two properties are named site; each needs a name of its own.")
      )
    }

    test("a property is found among the declared by its name, and only by it") {
      Properties.of(Vector(site)).map(p => (p.named(name("site")), p.named(name("shop")))) ==>
        Right((Some(site), None))
    }

    test("the declared properties are their first, then the rest, in the order declared") {
      val shop = Properties.web(name("shop"), id("99"), "the shop")
      val blog = Properties.web(name("blog"), id("7"), "the blog")
      Properties.of(Vector(shop, site, blog)).map(p => (p.first, p.rest, p.all)) ==>
        Right((shop, Vector(site, blog), Vector(shop, site, blog)))
    }

    test("a property opens only when its metadata offers every declared name") {
      val zone = java.time.ZoneId.of("UTC")
      Vector(
        (site.dimensions.map(_.field).toSet, site.metrics.map(_.field).toSet),
        (Set(dimension("date")), site.metrics.map(_.field).toSet - metric("sessions"))
      ).map((dims, mets) => Opened.of(site, dims, mets, zone).map(_.declared)) ==> Vector(
        Right(site),
        Left(
          Lacking(
            Vector("pagePath", "pageTitle", "sessionSourceMedium", "country", "deviceCategory")
              .map(dimension),
            Vector(metric("sessions"))
          )
        )
      )
    }

    test(
      "a span's start after its end is refused when both are dates or both are days ago, and a negative number of days ago always"
    ) {
      val first = Day.On(LocalDate.parse("2026-11-01"))
      val last = Day.On(LocalDate.parse("2026-11-30"))
      Vector(
        (first, last),
        (last, first),
        (Day.Ago(7), Day.Ago(0)),
        (Day.Ago(1), Day.Ago(7)),
        (Day.Ago(-1), Day.Ago(0)),
        (Day.Ago(3), first)
      ).map((start, end) => DateSpan.of(start, end).map(_ => ())) ==> Vector(
        Right(()),
        Left("The start, 2026-11-30, is after the end, 2026-11-01."),
        Right(()),
        Left("The start, yesterday, is after the end, 7 days ago."),
        Left("A day is at least 0 days ago; this is -1."),
        Right(())
      )
    }

    test("a filter needs some text to match") {
      Vector("Japan", "").map(
        Filter.of(dimension("country"), Filter.Test.Exact, _).map(_.value)
      ) ==>
        Vector(Right("Japan"), Left("A filter needs some text to match."))
    }

    test("a report asks 1 to 10 metrics and at most 9 dimensions, none twice") {
      Vector(
        asked(metrics = Vector.empty),
        asked(metrics = Vector.fill(11)("sessions")),
        asked(dimensions = Vector.fill(10)("date")),
        asked(dimensions = Vector("date", "pagePath", "date")),
        asked(metrics = Vector("sessions", "activeUsers", "sessions"))
      ).map(_.map(_ => ())) ==> Vector(
        Left(Asked.Fault.Bad("A report asks 1 to 10 metrics; this asks 0.")),
        Left(Asked.Fault.Bad("A report asks 1 to 10 metrics; this asks 11.")),
        Left(Asked.Fault.Bad("A report asks at most 9 dimensions; this asks 10.")),
        Left(Asked.Fault.Bad("The dimension date is asked twice.")),
        Left(Asked.Fault.Bad("The metric sessions is asked twice."))
      )
    }

    test(
      "a report names each field its property does not offer, matched by case, the filter's among them"
    ) {
      val filter = Filter.of(dimension("browser"), Filter.Test.Contains, "Chrome")
      (
        asked(dimensions = Vector("pagePath", "pagepath", "fooBar"), metrics = Vector("barBaz"))
          .map(_ => ()),
        asked(filter = filter.toOption).map(_ => ())
      ) ==> (
        Left(
          Asked.Fault.Unoffered(
            Vector(dimension("pagepath"), dimension("fooBar")),
            Vector(metric("barBaz"))
          )
        ),
        Left(Asked.Fault.Unoffered(Vector(dimension("browser")), Vector.empty))
      )
    }

    test("a report is ordered only by a field it asks") {
      Vector(
        Order.ByMetric(metric("sessions"), descending = true),
        Order.ByDimension(dimension("pagePath"), descending = false),
        Order.ByMetric(metric("activeUsers"), descending = true),
        Order.ByDimension(dimension("date"), descending = false)
      ).map(o => asked(order = Some(o)).map(_.order)) ==> Vector(
        Right(Some(Order.ByMetric(metric("sessions"), descending = true))),
        Right(Some(Order.ByDimension(dimension("pagePath"), descending = false))),
        Left(Asked.Fault.Bad("The order's field, activeUsers, is not among those asked.")),
        Left(Asked.Fault.Bad("The order's field, date, is not among those asked."))
      )
    }

    test("a report reads 1 to 1,000 rows") {
      Vector(0, 1, 1000, 1001).map(n => asked(rows = n).map(_.rows)) ==> Vector(
        Left(Asked.Fault.Bad("A report reads 1 to 1000 rows; this asks 0.")),
        Right(1),
        Right(1000),
        Left(Asked.Fault.Bad("A report reads 1 to 1000 rows; this asks 1001."))
      )
    }

    test("the web menu's names are each a name the parse takes") {
      (
        site.dimensions.map(m => Dimension.of(Dimension.value(m.field))).filter(_.isLeft),
        site.metrics.map(m => Metric.of(Metric.value(m.field))).filter(_.isLeft)
      ) ==> (Vector.empty, Vector.empty)
    }

    test(
      "a refusal tells the model Google's message as a JSON string, cut, and logs its status alone"
    ) {
      val sentence =
        "Google Analytics refused that report as asked (some dimensions and metrics cannot be " +
          "reported together, for one). Try other names or days."
      val long = "x" * 301
      Vector(
        AnalyticsError.Refused("Remove \"sessions\"\nplease."),
        AnalyticsError.Refused(""),
        AnalyticsError.Refused(long)
      ).map(e => (e.message, e.logged)) ==> Vector(
        (
          sentence + " Google said: \"Remove \\\"sessions\\\"\\nplease.\"",
          Some("Google Analytics answered 400")
        ),
        (sentence, Some("Google Analytics answered 400")),
        (sentence + s" Google said: \"${"x" * 300}…\"", Some("Google Analytics answered 400"))
      )
    }

    test("the Data API not turned on is told by its entry in Google Cloud's API library") {
      // GoogleRestTests pins Off's words; this pins the names analytics gives them.
      val off = AnalyticsError.Google(grit.mcp.google.GoogleFailure.Off)
      (
        off.message.contains("turn on the Google Analytics Data API"),
        off.message.contains("grit can read Google Analytics once it is on"),
        off.logged
      ) ==> (
        true,
        true,
        Some("the Google Analytics Data API is not enabled in the account's project")
      )
    }
  }
}
