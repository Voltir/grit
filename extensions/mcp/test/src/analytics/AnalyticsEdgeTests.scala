package grit.mcp.analytics

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

import grit.core.admin.InMemoryAdministration
import grit.core.clock.Clock
import grit.core.document.InMemoryDocuments
import grit.core.edge.{
  Attesting,
  EdgeRefusal,
  EdgeStores,
  Edges,
  InMemoryAcknowledgements,
  InMemoryDeliveries,
  InMemoryEdges,
  InMemoryJoins,
  InMemoryOrigins,
  Permit,
  Registration,
  Route,
  ServedEdge,
  ToolRequest,
  Variable
}
import grit.core.files.NoIntake
import grit.core.id.{CallSlot, ConversationId, EdgeId, EdgeName, PrincipalId, TurnRef, TurnSeq}
import grit.core.inbox.InMemoryInbox
import grit.core.place.Service
import grit.core.review.InMemoryReviews
import grit.core.spend.Budget
import grit.core.store.{InMemoryVoucher, TestJot}
import grit.core.tool.{Outcome, Retry, ToolName}
import grit.core.visibility.{Integrity, Provenance}
import grit.edge.desk.PlaceFragments
import grit.mcp.analytics.AnalyticsFixtures.{blog, dimension, id, metric, properties, site}
import grit.mcp.client.{Credential, FakeTokenServer}

import utest.*

/** [[AnalyticsEdge]] opened over in-memory stores, and [[AnalyticsTools]] run, against
  * [[FakeAnalytics]], with a service account's tokens from a [[FakeTokenServer]].
  */
object AnalyticsEdgeTests extends TestSuite {

  private val tokens = FakeTokenServer.start()

  override def utestAfterAll(): Unit = tokens.stop()

  private def right[A](e: Either[String, A]): A =
    e.fold(why => throw new java.lang.AssertionError(why), identity)

  private val Key = Variable("FAKE_GA_KEY")
  private val Env = Map(Variable.value(Key) -> tokens.keyFile())
  private val Analytics: Service = Service.literal("analytics")
  private val credential = Credential.serviceAccount(Key, AnalyticsRest.ReadOnly)

  private def withFake[A](body: FakeAnalytics => A): A = {
    val fake = FakeAnalytics.start()
    try body(fake)
    finally fake.stop()
  }

  /** What [[AnalyticsEdge]] for `declared`, opened over `fake` with `env`, did: its result, the
    * edges it registered in, and its log; closed after.
    */
  private def opened(
      fake: FakeAnalytics,
      declared: Properties,
      env: Map[String, String] = Env
  ): (Either[EdgeRefusal, Unit], InMemoryEdges, Vector[String]) = {
    val edges = new InMemoryEdges
    val inbox = InMemoryInbox.fresh(Budget(java.time.ZoneOffset.UTC, None))
    val stores = EdgeStores(
      inbox,
      InMemoryAdministration.none(),
      InMemoryJoins.none(),
      inbox.principals,
      new InMemoryDeliveries,
      inbox.ledger,
      new InMemoryAcknowledgements,
      InMemoryReviews.over(inbox),
      new InMemoryOrigins(inbox.conversations),
      (new InMemoryDocuments).reviews.of,
      TestJot(),
      edges,
      new Attesting(InMemoryVoucher.none(), TestJot(), _ => ()),
      new NoIntake
    )
    val log = new ConcurrentLinkedQueue[String]()
    val edge = right(
      AnalyticsEdge.serving(credential, Analytics, declared, api = fake.api.toString)
    )
    val result = edge.open(stores, env, Clock.system(), line => { val _ = log.add(line) }) match {
      case Left(refusal) => Left(refusal)
      case Right(open) => Right(open.close())
    }
    (result, edges, log.asScala.toVector)
  }

  /** `analytics_report` run with `arguments` by [[AnalyticsTools]] opened over `fake` for `site`
    * and `blog`, telling `said` what it says.
    */
  private def run(fake: FakeAnalytics, arguments: ujson.Value, said: String => Unit): Outcome = {
    val turn = TurnRef(ConversationId("c"), TurnSeq.First)
    val q = ToolRequest(
      CallSlot.of(turn, 0, 0).getOrElse(throw new java.lang.AssertionError()),
      ToolRequest.Protocol,
      turn.conversationId,
      Analytics.place,
      PrincipalId.Grit,
      right(ToolName.of("analytics_report")),
      Permit.Free,
      Retry.Rerun,
      arguments,
      Set.empty,
      None,
      grit.dbos.sql.TestTx.atPublic
    )
    val route: Route = Edges
      .authorize(q, Registration(EdgeId("e"), PrincipalId.Grit, Set(q.workspace)), None)
      .fold(r => throw new java.lang.AssertionError(r.toString), identity)
    val clock = Clock.system()
    AnalyticsTools.opening(clock, fake.rest(clock), Analytics, properties(site, blog)) match {
      case Right(tools) => tools.run(route, q, said)
      case Left(failed) => throw new java.lang.AssertionError(failed.toString)
    }
  }

  val tests = Tests {
    test("the edge is named for its service, needs its credential's variable, and is never asked") {
      val edge = right(AnalyticsEdge.serving(credential, Analytics, properties(site)))
      (edge.name, edge.needs, edge.asks) ==> (
        EdgeName("analytics"),
        Vector(Key),
        ServedEdge.Asks.Never
      )
    }

    test("blank instructions, or an API that is no URL, are refused saying which") {
      (
        AnalyticsEdge
          .serving(credential, Analytics, properties(site), instructions = " ")
          .map(_ => ()),
        AnalyticsEdge
          .serving(credential, Analytics, properties(site), api = "not a url")
          .map(_ => ())
      ) ==> (
        Left("the instructions declared for service:analytics are blank"),
        Left("Google Analytics' API not a url is not an absolute URL")
      )
    }

    test(
      "opened on properties that each open, it advertises analytics_report for them at the service's place, its instructions the Place layer, logged"
    ) {
      withFake { fake =>
        val declared = properties(site, blog)
        val (result, edges, log) = opened(fake, declared)
        // An advert keeps its set's id alone: the set with that id is pinned by its content.
        val advertised = AnalyticsTools.offered(declared)
        (
          result,
          advertised.tools.map(e =>
            (ToolName.value(e.name), e.parameters("properties")("property")("enum"))
          ),
          edges.adverts.toVector.map((at, advert) => (at._2, advert.tools, advert.instructions)),
          fake.paths.filter(_.endsWith("metadata")),
          log
        ) ==> (
          Right(()),
          Vector(("analytics_report", ujson.Arr("site", "blog"))),
          Vector(
            (
              Analytics.place,
              advertised.id,
              PlaceFragments
                .declared(Analytics.place, AnalyticsEdge.Instructions)
                .toSeq
                .toVector
                .map(_.id)
            )
          ),
          Vector("properties/1234/metadata", "properties/5678/metadata"),
          Vector("service:analytics: serving analytics_report")
        )
      }
    }

    test(
      "open is refused naming the property, its id and the account's address, when a property lacks a declared name or cannot be read"
    ) {
      withFake { fake =>
        val lacking = site.copy(
          dimensions =
            site.dimensions :+ Meant(dimension("customEvent:missing"), "never registered"),
          metrics = site.metrics :+ Meant(metric("fooCount"), "never registered")
        )
        val unshared = blog.copy(id = id("999"))
        (
          opened(fake, properties(lacking))._1,
          opened(fake, properties(site, unshared))._1
        ) ==> (
          Left(
            EdgeRefusal.Refused(
              "Google Analytics property site (1234) offers no dimension customEvent:missing and " +
                "no metric fooCount, which the deployment declares for it: register each as a " +
                "custom definition in the property, or correct the declared names"
            )
          ),
          Left(
            EdgeRefusal.Refused(
              "reader@example.iam.gserviceaccount.com cannot read Google Analytics property blog " +
                "(999): someone who administers the property adds that address under Admin → " +
                "Property access management, as a Viewer"
            )
          )
        )
      }
    }

    test(
      "open is refused, naming the key's variable, when Google does not take the token; unset, nothing is sent"
    ) {
      withFake { fake =>
        fake.answeringMetadata(401, "{}")
        (opened(fake, properties(site))._1, opened(fake, properties(site), Map.empty)._1) ==> (
          Left(
            EdgeRefusal.Refused(
              "Google Analytics gave no access (Google Analytics refused the token it was " +
                "given); check FAKE_GA_KEY"
            )
          ),
          Left(EdgeRefusal.Missing(Key))
        )
      }
    }

    test(
      "a call over an opened property answers its rows at the service's place, or refuses in words the model reads and logs the cause"
    ) {
      withFake { fake =>
        val said = new ConcurrentLinkedQueue[String]()
        val asked = ujson.Obj(
          "property" -> "blog",
          "dimensions" -> ujson.Arr("pagePath"),
          "metrics" -> ujson.Arr("screenPageViews", "activeUsers"),
          "rows" -> 2
        )
        val answered = run(fake, asked, _ => ())
        val unoffered = run(
          fake,
          ujson.Obj(
            "property" -> "site",
            "dimensions" -> ujson.Arr("crawler"),
            "metrics" -> ujson.Arr("sessions")
          ),
          _ => ()
        )
        val refused = run(
          fake,
          ujson.Obj(
            "property" -> "site",
            "dimensions" -> ujson.Arr("itemName"),
            "metrics" -> ujson.Arr("sessions")
          ),
          line => { val _ = said.add(line) }
        )
        (
          answered match {
            case d: Outcome.Done =>
              d.parts.map(_.map(p => (p.item, p.text.stripPrefix("| ").takeWhile(_ != '|').trim)))
            case other => throw new java.lang.AssertionError(other.toString)
          },
          unoffered,
          refused,
          said.asScala.toVector
        ) ==> (
          Some(
            Vector("\"/\"", "\"/pricing\"").map(
              (Provenance(Analytics.place, Integrity.Authority), _)
            )
          ),
          Outcome.Failed(
            "site offers no dimension named crawler; the nearest it offers: customEvent:crawler."
          ),
          Outcome.Failed(
            "Google Analytics refused that report as asked (some dimensions and metrics cannot be " +
              "reported together, for one). Try other names or days. Google said: \"Please " +
              "remove sessions to make the request compatible.\""
          ),
          Vector("analytics_report: Google Analytics answered 400")
        )
      }
    }
  }
}
