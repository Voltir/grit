package grit.mcp.analytics

import java.time.{LocalDate, ZoneId}

/** Values the analytics suites share. */
object AnalyticsFixtures {

  def dimension(name: String): Dimension =
    Dimension.of(name).fold(why => throw new AssertionError(why), identity)

  def metric(name: String): Metric =
    Metric.of(name).fold(why => throw new AssertionError(why), identity)

  def name(text: String): PropertyName =
    PropertyName.of(text).fold(why => throw new AssertionError(why), identity)

  def id(text: String): PropertyId =
    PropertyId.of(text).fold(why => throw new AssertionError(why), identity)

  /** The web property `site`, id 1234, with the web menu. */
  val site: Property = Properties.web(name("site"), id("1234"), "the site's readers")

  /** `site` opened at New York, offering its menu, `customEvent:crawler` and `itemName`. */
  val opened: Opened = Opened(
    site,
    site.dimensions.map(_.field).toSet ++ Set(
      dimension("customEvent:crawler"),
      dimension("itemName")
    ),
    site.metrics.map(_.field).toSet ++ Set(metric("itemsViewed")),
    ZoneId.of("America/New_York")
  )

  /** The span from `start` to `end`. */
  def span(start: DateSpan.Day, end: DateSpan.Day): DateSpan =
    DateSpan.of(start, end).fold(why => throw new AssertionError(why), identity)

  /** The last week to yesterday. */
  val week: DateSpan = span(DateSpan.Day.Ago(7), DateSpan.Day.Ago(1))

  /** 2026-11-01 to 2026-11-30. */
  val november: DateSpan =
    span(
      DateSpan.Day.On(LocalDate.parse("2026-11-01")),
      DateSpan.Day.On(LocalDate.parse("2026-11-30"))
    )
}
