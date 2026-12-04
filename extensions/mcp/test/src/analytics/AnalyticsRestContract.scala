package grit.mcp.analytics

import grit.mcp.analytics.AnalyticsFixtures.{dimension, metric, week}

import utest.*

/** What [[AnalyticsRest]] answers of any web property: run over the fake, and live against a
  * real one.
  */
trait AnalyticsRestContract extends TestSuite {

  /** The reader under test. */
  protected def rest: AnalyticsRest^

  /** A web property, opened, offering at least the web menu and `itemName`. */
  protected def opened: Opened

  /** The web property `opened` declares. */
  protected def property: Property

  private def report(
      dimensions: Vector[String],
      metrics: Vector[String],
      rows: Int
  ): Either[AnalyticsError, Report] =
    Asked
      .of(opened, dimensions.map(dimension), metrics.map(metric), week, None, None, rows)
      .left
      .map(why => throw new java.lang.AssertionError(why.toString))
      .flatMap(rest.report)

  val tests = Tests {
    test("a report's columns are those asked, each row one key a dimension, one value a metric") {
      val read = report(Vector("pagePath"), Vector("screenPageViews", "activeUsers"), 3)
      read.map(r =>
        (
          r.dimensions,
          r.metrics,
          r.rows.forall(row => row.keys.size == 1 && row.values.size == 2),
          r.rows.size <= 3,
          r.rowCount >= r.rows.size
        )
      ) ==> Right(
        (
          Vector(dimension("pagePath")),
          Vector(metric("screenPageViews"), metric("activeUsers")),
          true,
          true,
          true
        )
      )
    }

    test("a report that matched any row totals each metric asked") {
      val read = report(Vector("pagePath"), Vector("screenPageViews", "activeUsers"), 3)
      read.map(r => if (r.rows.isEmpty) 2 else r.totals.size) ==> Right(2)
    }

    test("a web property opens as declared, offering the web menu's names") {
      rest
        .open(property)
        .map(o =>
          (
            o.declared,
            property.dimensions.map(_.field).filterNot(o.dimensions),
            property.metrics.map(_.field).filterNot(o.metrics)
          )
        ) ==> Right((property, Vector.empty, Vector.empty))
    }

    test("an item's name with a session count is refused as asked") {
      report(Vector("itemName"), Vector("sessions"), 3) match {
        case Left(AnalyticsError.Refused(_)) => ()
        case other => throw new java.lang.AssertionError(s"not refused as asked: $other")
      }
    }
  }
}
