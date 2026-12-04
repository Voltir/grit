package grit.mcp.analytics

import java.nio.charset.StandardCharsets.UTF_8

import grit.core.clock.Clock
import grit.mcp.google.FakeGoogleServer

/** The GA4 Data API over a [[FakeGoogleServer]], for the properties [[FakeAnalytics.Id]] and
  * [[FakeAnalytics.SecondId]] alike, as its reference says it answers, and 404 for any other:
  *
  *   - its metadata with `metadata`: the web menu, `itemName` and `customEvent:crawler`;
  *   - a report of `pagePath` by `screenPageViews` and `activeUsers` with `report-by-page`'s rows,
  *     cut to its `limit`, its totals and `rowCount` as written;
  *   - a report of `eventCount` alone with `report-zone`, at New York;
  *   - any other report, 400 `INVALID_ARGUMENT`, as Google answers names it finds incompatible.
  *
  * Filters, orders and dates are carried, not applied: a request's body is what a test reads of
  * them.
  */
final class FakeAnalytics private (google: FakeGoogleServer) {

  for (id <- Vector(FakeAnalytics.Id, FakeAnalytics.SecondId)) {
    google.answering(s"properties/$id/metadata", 200, FakeAnalytics.text("metadata"))
    google.responding(s"properties/$id:runReport")(r => FakeAnalytics.reported(ujson.read(r.body)))
  }

  /** The API's base, as an edge is given it. */
  def api: java.net.URI = google.base

  /** A reader over this fake, reading `clock`. */
  def rest(clock: Clock): AnalyticsRest^{clock} =
    new AnalyticsRest(google.base, FakeGoogleServer.authorizer(), clock)

  /** From now, [[FakeAnalytics.Id]]'s metadata is answered `status` with `body`. */
  def answeringMetadata(status: Int, body: String): Unit =
    google.answering(FakeAnalytics.metadataPath, status, body)

  /** From now, every report of [[FakeAnalytics.Id]] is answered `status` with `body`. */
  def answeringReports(status: Int, body: String): Unit =
    google.answering(FakeAnalytics.reportPath, status, body)

  /** The raw paths requested, in order. */
  def paths: Vector[String] = google.requests.map(_.path)

  /** Every report's body, in the order received. */
  def reports: Vector[ujson.Value] =
    google.requests.filter(_.method == "POST").map(r => ujson.read(r.body))

  def stop(): Unit = google.stop()
}

object FakeAnalytics {

  def start(): FakeAnalytics = new FakeAnalytics(FakeGoogleServer.start())

  /** The property it answers for. */
  val Id: String = "1234"

  /** The second property it answers for, as it does for [[Id]]. */
  val SecondId: String = "5678"

  /** The path a report of [[Id]] is sent to, as Google takes it. */
  val reportPath: String = s"properties/$Id:runReport"

  /** The path [[Id]]'s metadata is read from. */
  val metadataPath: String = s"properties/$Id/metadata"

  /** `analytics/{name}.json` as written. */
  def text(name: String): String = {
    val in = Option(getClass.getResourceAsStream(s"/analytics/$name.json"))
      .getOrElse(throw new java.lang.AssertionError(s"no fixture analytics/$name.json"))
    try new String(in.readAllBytes(), UTF_8)
    finally in.close()
  }

  /** Google's answer to a report it finds incompatible; its message is not a contract. */
  val Refused: String =
    """{"error":{"code":400,"message":"Please remove sessions to make the request compatible.","status":"INVALID_ARGUMENT"}}"""

  private def names(q: ujson.Value, key: String): Vector[String] =
    q.obj.get(key).flatMap(_.arrOpt).toVector.flatten.flatMap(_.obj.get("name").flatMap(_.strOpt))

  // Its 400 is this fake's limit (any names but its two canned reports), not an incompatibility
  // confirmed against GA4: the live contract confirms the real trigger.
  private def reported(q: ujson.Value): (Int, String) =
    if (
      names(q, "dimensions") == Vector("pagePath") &&
      names(q, "metrics") == Vector("screenPageViews", "activeUsers")
    ) {
      val limit = q.obj.get("limit").flatMap(_.strOpt).flatMap(_.toIntOption).getOrElse(10000)
      val answer = ujson.read(text("report-by-page"))
      answer("rows") = ujson.Arr.from(answer("rows").arr.take(limit))
      (200, ujson.write(answer))
    } else if (names(q, "dimensions").isEmpty && names(q, "metrics") == Vector("eventCount"))
      (200, text("report-zone"))
    else (400, Refused)
}
