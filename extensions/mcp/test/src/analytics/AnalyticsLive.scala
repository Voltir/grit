package grit.mcp.analytics

import java.net.URI

import grit.core.clock.Clock
import grit.core.edge.Variable
import grit.mcp.client.{Authorizer, Credential, KeyFiles}
import grit.mcp.drive.DriveLive

/** [[AnalyticsRestContract]] against the GA4 Data API itself, read-only (no model call, no
  * spend), and nothing else read:
  *
  * {{{
  * GRIT_DRIVE_SA_KEY=<the key file's absolute path> GRIT_ANALYTICS_PROPERTY=<the property's id> \
  *   ./mill grit.mcp.test.runMain grit.mcp.analytics.AnalyticsLive
  * }}}
  *
  * The service account the key names must be a Viewer of the property, a web property that
  * offers `itemName`. Before the contract it prints only the property's zone and how many
  * dimensions and metrics its metadata offers. It never prints the key, the property's id, a row
  * or a page, failures included. Exits 1 when a variable is unset, the key or the property is
  * refused, or a test fails.
  */
object AnalyticsLive {

  /** The property the contract reads. */
  val Id: Variable = Variable("GRIT_ANALYTICS_PROPERTY")

  def main(args: Array[String]): Unit = {
    val env = sys.env
    val opened = for {
      raw <- env.get(Variable.value(Id)).toRight(s"${Variable.value(Id)} is unset")
      id <- PropertyId.of(raw).left.map(_ => s"${Variable.value(Id)} names no property")
      name <- PropertyName.of("live")
      _ <- env
        .get(Variable.value(DriveLive.Key))
        .toRight(s"${Variable.value(DriveLive.Key)} is unset")
      authorizer <- Credential
        .open(Credential.serviceAccount(DriveLive.Key, AnalyticsRest.ReadOnly), env, KeyFiles.Local)
        .left
        .map(_.message)
      declared = Properties.web(name, id, "the property the live contract reads")
      property <- reader(authorizer)
        .open(declared)
        .left
        .map(e => s"the property could not be opened: $e")
    } yield (authorizer, property)
    opened match {
      case Left(why) =>
        System.err.println(s"AnalyticsLive could not run: $why")
        sys.exit(1)
      case Right((authorizer, property)) =>
        println(
          s"AnalyticsLive: zone ${property.zone}; ${property.dimensions.size} dimensions and " +
            s"${property.metrics.size} metrics offered"
        )
        val contract = new Live(authorizer, property)
        val run = utest.TestRunner.runAndPrint(contract.tests, "AnalyticsLive")
        val leaves = run.leaves.toVector
        val failed = leaves.count(_.value.isFailure)
        println(s"AnalyticsLive: ${leaves.size - failed} passed, $failed failed")
        if (failed > 0) sys.exit(1)
    }
  }

  private def reader(authorizer: Authorizer): AnalyticsRest^ =
    new AnalyticsRest(URI.create(AnalyticsRest.Api), authorizer, Clock.system())

  /** The contract over the property the variables name, opened. */
  private final class Live(authorizer: Authorizer, live: Opened) extends AnalyticsRestContract {
    protected def rest: AnalyticsRest^ = reader(authorizer)
    protected def opened: Opened = live
    protected def property: Property = live.declared
  }
}
