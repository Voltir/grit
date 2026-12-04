package grit.mcp.analytics

import grit.core.clock.Clock

/** [[AnalyticsRestContract]] over [[FakeAnalytics]], its fixtures made by hand from the API's
  * reference.
  */
object AnalyticsRestRecordedTests extends AnalyticsRestContract {

  private val fake = FakeAnalytics.start()

  override def utestAfterAll(): Unit = fake.stop()

  protected def rest: AnalyticsRest^ = fake.rest(Clock.system())
  protected def opened: Opened = AnalyticsFixtures.opened
  protected def property: Property = AnalyticsFixtures.site
}
