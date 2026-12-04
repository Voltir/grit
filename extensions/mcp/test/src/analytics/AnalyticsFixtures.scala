package grit.mcp.analytics

import java.time.ZoneId

/** Values the analytics suites share. */
object AnalyticsFixtures {

  private def sure[A](made: Either[Any, A]): A =
    made.fold(why => throw new AssertionError(why.toString), identity)

  def dimension(name: String): Dimension = sure(Dimension.of(name))

  def metric(name: String): Metric = sure(Metric.of(name))

  def name(text: String): PropertyName = sure(PropertyName.of(text))

  def id(text: String): PropertyId = sure(PropertyId.of(text))

  /** The web property `site`, id 1234, with the web menu. */
  val site: Property = Properties.web(name("site"), id("1234"), "the site's readers")

  /** The dimensions `metadata.json` offers: the web menu's, `itemName` and
    * `customEvent:crawler`.
    */
  val offeredDimensions: Set[Dimension] =
    site.dimensions.map(_.field).toSet ++ Set(
      dimension("customEvent:crawler"),
      dimension("itemName")
    )

  /** The metrics `metadata.json` offers: the web menu's. */
  val offeredMetrics: Set[Metric] = site.metrics.map(_.field).toSet

  /** `site` opened at New York, offering what `metadata.json` does. */
  val opened: Opened =
    sure(Opened.of(site, offeredDimensions, offeredMetrics, ZoneId.of("America/New_York")))

  /** The span from `start` to `end`. */
  def span(start: DateSpan.Day, end: DateSpan.Day): DateSpan = sure(DateSpan.of(start, end))

  /** The last week to yesterday. */
  val week: DateSpan = span(DateSpan.Day.Ago(7), DateSpan.Day.Ago(1))

  /** The web property `blog`, id 5678, with the web menu, as [[FakeAnalytics]] answers for it. */
  val blog: Property = Properties.web(name("blog"), id("5678"), "the blog's readers")

  /** The property `crawlers`, id 1234, declaring a menu of its own. */
  val crawlers: Property = Property(
    name("crawlers"),
    id("1234"),
    "visits by crawlers",
    Vector(Meant(dimension("customEvent:crawler"), "the crawler's name")),
    Vector(Meant(metric("eventCount"), "visits"))
  )

  /** `declared` as the properties. */
  def properties(declared: Property*): Properties = sure(Properties.of(declared))
}
