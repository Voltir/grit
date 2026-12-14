package grit.kit.deployment

import scala.concurrent.duration.DurationInt

import grit.core.agent.{Subagent, SubagentFixtures, Subagents}
import grit.core.edge.ServedEdge
import grit.core.files.PagedText
import grit.core.id.{AttesterName, EdgeName}
import grit.core.job.Owned
import grit.core.tool.ToolName
import grit.core.triage.Gate
import grit.core.visibility.{
  Compartment,
  Compartments,
  Integrity,
  Label,
  Level,
  RoomLabels,
  Visibility
}

import utest.*

/** What [[Deployment.of]] refuses. */
object DeploymentTests extends TestSuite {
  import Deployments.edge
  import TestPlugins.name

  private def job(s: String): grit.core.id.JobName =
    grit.core.id.JobName.of(s).fold(sys.error, identity)

  private def key(s: String): grit.core.id.ScheduleKey =
    grit.core.id.ScheduleKey.of(s).fold(sys.error, identity)

  /** A schedule declared under `k`, running `of` daily at 09:00 UTC, cleared for `clearance`. */
  private def declared(
      k: String,
      of: TestPlugins.Named,
      clearance: Label = Label.Public
  ): grit.core.job.Declared[?] =
    grit.core.job.Declared(
      key(k),
      of,
      grit.core.job.SlotRule.Daily(java.time.LocalTime.of(9, 0), java.time.ZoneOffset.UTC),
      TestPlugins.Named.None,
      clearance
    )

  private def compartment(s: String): Compartment = Compartment.of(s).fold(sys.error, identity)

  private val trial = compartment("trial")
  private val client = compartment("client")

  /** `trial` declared, every room public, no group. */
  private val trialDeclared: Visibility =
    Visibility
      .of(
        Compartments.of(Vector(trial)).fold(c => sys.error(Compartment.name(c)), identity),
        RoomLabels.Public,
        Vector.empty,
        Vector.empty
      )
      .fold(r => sys.error(r.toString), identity)

  private val github: grit.core.place.Service =
    grit.core.place.Service.of("github").fold(e => sys.error(e), identity)
  private val repo: grit.core.id.CorpusName =
    grit.core.id.CorpusName.of("repo").fold(e => sys.error(e), identity)
  private val inGithub: Vector[grit.core.place.WorksIn] = Vector(
    grit.core.place.WorksIn(grit.core.place.Place.Everywhere, github)
  )

  /** One source, `repo`, supplied by `github`'s tools. */
  private val repoInGithub = grit.core.triage.Corpora
    .of(
      Vector(
        grit.core.triage
          .Corpus(repo, "the repository", grit.core.place.Place.Everywhere, Some(github))
      )
    )
    .fold(n => sys.error(grit.core.id.CorpusName.value(n)), identity)

  /** Heard turns offered a service's tools when one of its sources reads at least 0.2. */
  private val bySource = grit.core.recipe.TurnRecipe(
    grit.core.recipe.ByFocus.both(
      grit.core.recipe.Shaping(
        grit.core.context.Width.Deployed,
        grit.core.recipe.Offering.BySource(grit.core.period.Probability.clamped(0.2))
      )
    ),
    grit.core.recipe.TurnRecipe.Shipped.addressed
  )

  private val desktop = grit.core.either.Got.got(grit.core.host.MachineName.of("desktop"))
  private val laptop = grit.core.either.Got.got(grit.core.host.MachineName.of("laptop"))
  private val sandbox = grit.core.either.Got.got(grit.core.host.MachineName.of("sandbox"))
  private val other = SubagentFixtures.ok(grit.core.place.Repository.of("other"))

  private def clone(
      r: grit.core.place.Repository,
      at: String = "/clones",
      compile: Option[grit.core.host.Argv] = None,
      shutdown: Option[grit.core.host.Shutdown] = None,
      setUp: Option[grit.core.host.SetUp] = None
  ): RepositoryClone =
    RepositoryClone(
      r,
      java.nio.file.Path.of(at, r.name),
      java.nio.file.Path.of("/copies"),
      compile,
      None,
      shutdown,
      setUp = setUp
    )

  private def of(edges: Vector[grit.core.edge.ServedEdge], tools: Offered = Offered.Read) =
    Deployments.of(edges = edges, tools = tools).map(_ => ())

  val tests = Tests {
    test(
      "the reference allowlist starts no git push, however its options are written, but commits"
    ) {
      def permits(args: String*): Boolean =
        grit.core.host.Argv
          .of("git", args*)
          .exists(Offered.ReferenceAllowlist.permits)
      (
        permits("push", "origin", "grit/w1"),
        permits("-C", ".", "push"),
        permits("-c", "alias.p=push", "push"),
        permits("push"),
        permits("commit", "-m", "fix")
      ) ==> (false, false, false, false, true)
    }
    test(
      "the reference allowlist admits the shell's reads, git's restores and its stash, and no interpreter, rg, git reset or branch checkout"
    ) {
      def permits(words: String*): Boolean =
        grit.core.host.Argv.of(words.head, words.tail*).exists(Offered.ReferenceAllowlist.permits)
      val admitted = Vector(
        Vector("grep", "-rn", "Turn", "core"),
        Vector("find", ".", "-name", "*.scala"),
        Vector("ls"),
        Vector("cat", "a"),
        Vector("head", "-n", "5", "a"),
        Vector("tail", "a"),
        Vector("wc", "-l", "a"),
        Vector("diff", "a", "b"),
        Vector("sed", "-n", "1,5p", "a"),
        Vector("git", "stash", "pop"),
        Vector("git", "restore", "--source", "HEAD~1", "a"),
        Vector("git", "checkout", "--", "a")
      )
      val refused = Vector(
        Vector("python3", "-c", "1"),
        Vector("bash", "scripts/check", "x"),
        Vector("rg", "Turn"),
        Vector("sed", "-n"),
        Vector("sed", "-i", "s/a/b/", "a"),
        Vector("git", "reset", "--hard", "HEAD~1"),
        Vector("git", "checkout", "main"),
        Vector("git", "checkout", "HEAD~1", "--", "a"),
        Vector("curl", "https://example.com")
      )
      (admitted.filterNot(w => permits(w*)), refused.filter(w => permits(w*))) ==>
        (Vector(), Vector())
    }
    test(
      "Offered.All is refused while an edge is Unanswered, and an allowlisted set, which asks no one, is not; an edge that is Never does not block it"
    ) {
      (
        of(Vector(edge("slack", asks = ServedEdge.Asks.Unanswered)), Offered.All),
        of(
          Vector(edge("slack", asks = ServedEdge.Asks.Unanswered)),
          Offered.Allowlisted(Offered.ReferenceAllowlist)
        ),
        of(Vector(edge("github", asks = ServedEdge.Asks.Never)), Offered.All)
      ) ==> (
        Left(DeploymentRefusal.AsksUnanswered(Vector(EdgeName("slack")))),
        Right(()),
        Right(())
      )
    }

    test("tools that ask first are refused when an edge served cannot answer an ask, naming it") {
      (
        of(
          Vector(
            edge("slack", asks = ServedEdge.Asks.Unanswered),
            edge("pager", asks = ServedEdge.Asks.Answered)
          ),
          Offered.All
        ),
        of(Vector(edge("pager", asks = ServedEdge.Asks.Answered)), Offered.All),
        of(Vector(edge("slack", asks = ServedEdge.Asks.Unanswered)), Offered.Read),
        of(Vector.empty, Offered.All)
      ) ==> (
        Left(DeploymentRefusal.AsksUnanswered(Vector(EdgeName("slack")))),
        Right(()),
        Right(()),
        Right(())
      )
    }

    test("two edges of one name are refused") {
      of(
        Vector(
          edge("slack", asks = ServedEdge.Asks.Unanswered),
          edge("slack", asks = ServedEdge.Asks.Unanswered)
        )
      ) ==>
        Left(DeploymentRefusal.EdgeRepeated(EdgeName("slack")))
    }

    test("speaking unprompted with the placer off is refused: no classifier could judge a draft") {
      val limits = grit.core.speech.Limits.suggested(
        grit.core.spend.DailyCap.of("0.25").getOrElse(sys.error("a cap")),
        grit.lifecycle.triage.TriageQuestions.ShippedSpeak
      )
      val off = Placer.Off("no key")
      (
        Deployments
          .of(placer = off, speaking = grit.core.speech.Speaking.Within(limits))
          .map(_ => ()),
        Deployments
          .of(placer = off, speaking = grit.core.speech.Speaking.Shadow(limits))
          .map(_ => ()),
        Deployments.of(placer = off).map(_ => ()),
        Deployments
          .of(placer = Placer.Stub, speaking = grit.core.speech.Speaking.Within(limits))
          .map(_ => ())
      ) ==> (
        Left(DeploymentRefusal.SpeaksUnjudged("no key")),
        Left(DeploymentRefusal.SpeaksUnjudged("no key")),
        Right(()),
        Right(())
      )
    }

    test(
      "two shadows of one name are refused, and shadows with the placer off: no classifier could be asked"
    ) {
      def variant(name: String) = grit.lifecycle.shadow.ShadowVariant(
        grit.core.id.ShadowName.of(name).getOrElse(sys.error("a name")),
        grit.lifecycle.triage.TriageQuestions.V1,
        None,
        grit.core.spend.DailyCap.of("0.01").getOrElse(sys.error("a cap")),
        java.time.Instant.EPOCH
      )
      def shadowed(placer: Placer, shadows: String*) =
        Deployments.of(placer = placer, shadows = shadows.toVector.map(variant)).map(_ => ())
      (
        shadowed(Placer.Jev, "words", "replica", "words"),
        shadowed(Placer.Off("no key"), "words"),
        shadowed(Placer.Off("no key")),
        shadowed(Placer.Jev, "words", "replica"),
        shadowed(Placer.Stub, "words")
      ) ==> (
        Left(
          DeploymentRefusal.ShadowRepeated(
            grit.core.id.ShadowName.of("words").getOrElse(sys.error("a name"))
          )
        ),
        Left(DeploymentRefusal.ShadowsUnasked("no key")),
        Right(()),
        Right(()),
        Right(())
      )
    }

    test(
      "a review is refused unless it names a declared shadow, whose set's gate it keeps, " +
        "or while speaking is off: live's gate would never be reached"
    ) {
      def name(s: String) = grit.core.id.ShadowName.of(s).getOrElse(sys.error("a name"))
      def variant(called: String, questions: grit.lifecycle.triage.TriageQuestions) =
        grit.lifecycle.shadow.ShadowVariant(
          name(called),
          questions,
          None,
          grit.core.spend.DailyCap.of("0.01").getOrElse(sys.error("a cap")),
          java.time.Instant.EPOCH
        )
      val shadows = Vector(
        variant("v2", grit.lifecycle.triage.TriageQuestions.V2),
        variant("v1", grit.lifecycle.triage.TriageQuestions.V1)
      )
      val speaking = grit.core.speech.Speaking.Shadow(
        grit.core.speech.Limits.suggested(
          grit.core.spend.DailyCap.of("0.25").getOrElse(sys.error("a cap")),
          grit.lifecycle.triage.TriageQuestions.ShippedSpeak
        )
      )
      def reviewing(of: String) =
        grit.core.review.Reviewing.of(name(of), 8, 20, 24.hours).getOrElse(sys.error("a review"))
      val prompting = edge(
        "slack",
        asks = ServedEdge.Asks.Unanswered,
        reviews = Some(grit.core.place.Place.read("slack:T1/C1").fold(sys.error, identity))
      )
      def reviewed(of: String, speaks: grit.core.speech.Speaking = speaking) =
        Deployments
          .of(
            edges = Vector(prompting),
            speaking = speaks,
            shadows = shadows,
            review = Some(reviewing(of))
          )
          .map(_.review.map(r => (r.reviewing.shadow, r.gate)))
      (
        reviewed("undeclared"),
        reviewed("v1"),
        reviewed("v2", grit.core.speech.Speaking.Off),
        reviewed("v2"),
        Deployments.of(speaking = speaking, shadows = shadows).map(_.review)
      ) ==> (
        Left(DeploymentRefusal.ReviewUngated(name("undeclared"))),
        Right(Some((name("v1"), grit.lifecycle.triage.TriageQuestions.V1.speak))),
        Left(DeploymentRefusal.ReviewUnspoken),
        Right(Some((name("v2"), grit.lifecycle.triage.TriageQuestions.V2.speak))),
        Right(None)
      )
    }

    test(
      "a review is refused unless exactly one edge posts its prompts, naming those that do"
    ) {
      def name(s: String) = grit.core.id.ShadowName.of(s).getOrElse(sys.error("a name"))
      val shadows = Vector(
        grit.lifecycle.shadow.ShadowVariant(
          name("v2"),
          grit.lifecycle.triage.TriageQuestions.V2,
          None,
          grit.core.spend.DailyCap.of("0.01").getOrElse(sys.error("a cap")),
          java.time.Instant.EPOCH
        )
      )
      val speaking = grit.core.speech.Speaking.Shadow(
        grit.core.speech.Limits.suggested(
          grit.core.spend.DailyCap.of("0.25").getOrElse(sys.error("a cap")),
          grit.lifecycle.triage.TriageQuestions.ShippedSpeak
        )
      )
      val review =
        grit.core.review.Reviewing.of(name("v2"), 8, 20, 24.hours).getOrElse(sys.error("a review"))
      def at(text: String) = grit.core.place.Place.read(text).fold(sys.error, identity)
      def reviewing(called: String, place: String) =
        edge(called, asks = ServedEdge.Asks.Unanswered, reviews = Some(at(place)))
      def reviewed(edges: grit.core.edge.ServedEdge*) =
        Deployments
          .of(
            edges = edges.toVector,
            speaking = speaking,
            shadows = shadows,
            review = Some(review)
          )
          .map(_.review.map(_.place))
      val quiet = edge("mcp", asks = ServedEdge.Asks.Unanswered)
      (
        reviewed(quiet),
        reviewed(reviewing("slack", "slack:T1/C1"), reviewing("other", "slack:T1/C2")),
        reviewed(quiet, reviewing("slack", "slack:T1/C1"))
      ) ==> (
        Left(DeploymentRefusal.ReviewUnposted(Vector.empty)),
        Left(DeploymentRefusal.ReviewUnposted(Vector(EdgeName("slack"), EdgeName("other")))),
        Right(Some(at("slack:T1/C1")))
      )
    }

    test(
      "speaking by a gate that reads a question live triage does not ask is refused, naming it"
    ) {
      def speaks(gate: grit.core.triage.Gate) = {
        val limits = grit.core.speech.Limits.suggested(
          grit.core.spend.DailyCap.of("0.25").getOrElse(sys.error("a cap")),
          gate
        )
        (
          Deployments.of(speaking = grit.core.speech.Speaking.Within(limits)).map(_ => ()),
          Deployments.of(speaking = grit.core.speech.Speaking.Shadow(limits)).map(_ => ())
        )
      }
      val chatter = grit.core.triage.Reading.Chosen(grit.core.triage.Tags.V1.kind, "chatter")
      (
        speaks(grit.lifecycle.triage.TriageQuestions.V1.speak),
        speaks(grit.lifecycle.triage.TriageQuestions.ShippedSpeak)
      ) ==> (
        (
          Left(DeploymentRefusal.SpeechUnread(chatter)),
          Left(DeploymentRefusal.SpeechUnread(chatter))
        ),
        (Right(()), Right(()))
      )
    }

    test(
      "speaking by a placement gate that reads a question live triage does not ask is refused, naming it; the suggested one is not"
    ) {
      def places(toRoom: grit.core.speech.ToRoom) = {
        val limits = grit.core.speech.Limits
          .suggested(
            grit.core.spend.DailyCap.of("0.25").getOrElse(sys.error("a cap")),
            grit.lifecycle.triage.TriageQuestions.ShippedSpeak
          )
          .copy(toRoom = Some(toRoom))
        (
          Deployments.of(speaking = grit.core.speech.Speaking.Within(limits)).map(_ => ()),
          Deployments.of(speaking = grit.core.speech.Speaking.Shadow(limits)).map(_ => ())
        )
      }
      val chatter = grit.core.triage.Reading.Chosen(grit.core.triage.Tags.V1.kind, "chatter")
      (
        places(
          grit.core.speech.ToRoom.Suggested
            .copy(gate = grit.lifecycle.triage.TriageQuestions.V1.speak)
        ),
        places(grit.core.speech.ToRoom.Suggested)
      ) ==> (
        (
          Left(DeploymentRefusal.PlacementUnread(chatter)),
          Left(DeploymentRefusal.PlacementUnread(chatter))
        ),
        (Right(()), Right(()))
      )
    }

    test(
      "live triage that does not ask durable as a yes/no is refused: every period would earn a closing"
    ) {
      import grit.lifecycle.triage.TriageQuestions
      import grit.lifecycle.triage.TriageQuestions.Item
      def asking(question: grit.core.classify.Question) =
        TriageQuestions
          .of(
            Item.One(grit.core.triage.Earning.Durable, question),
            Vector.empty,
            Gate.Open
          )
          .getOrElse(sys.error("a set"))
      val open = grit.core.id.QuestionName.of("open").getOrElse(sys.error("a name"))
      val unasked = TriageQuestions
        .of(
          Item.One(open, grit.core.classify.Question.YesNo("?", None, None)),
          Vector.empty,
          Gate.Open
        )
        .getOrElse(sys.error("a set"))
      val chosen = grit.core.classify.Question
        .choice(
          "?",
          grit.core.classify.Question.Key("yes", None),
          grit.core.classify.Question.Key("no", None)
        )
        .getOrElse(sys.error("a choice"))
      (
        Deployment.earning(TriageQuestions.shipped(grit.core.persona.Persona.Grit)),
        Deployment.earning(TriageQuestions.V1),
        Deployment.earning(asking(grit.core.classify.Question.YesNo("?", None, None))),
        Deployment.earning(unasked),
        Deployment.earning(asking(chosen))
      ) ==> (
        Right(()),
        Right(()),
        Right(()),
        Left(DeploymentRefusal.DurableUnasked),
        Left(DeploymentRefusal.DurableUnasked)
      )
    }

    test(
      "a recipe offering a service by a question live triage does not ask is refused, naming it"
    ) {
      import grit.lifecycle.triage.TriageQuestions
      val read = grit.core.triage.Reading.Yes(
        grit.core.id.QuestionName.per(grit.core.triage.Tags.V2.sourcePrefix, repo)
      )
      (
        Deployment.read(
          bySource,
          repoInGithub,
          TriageQuestions.shipped(grit.core.persona.Persona.Grit)
        ),
        Deployment.read(bySource, repoInGithub, TriageQuestions.V1),
        Deployment.read(grit.core.recipe.TurnRecipe.Shipped, repoInGithub, TriageQuestions.V1),
        Deployments
          .of(worksIn = inGithub, knowledge = repoInGithub, recipe = bySource)
          .map(_ => ())
      ) ==> (
        Right(()),
        Left(DeploymentRefusal.RecipeUnread(read)),
        Right(()),
        Right(())
      )
    }

    test(
      "a recipe offering by source with the placer off is refused: nothing could weigh a message"
    ) {
      val addressed = grit.core.recipe.TurnRecipe.Shipped.copy(addressed = bySource.heard.focused)
      def declared(recipe: grit.core.recipe.TurnRecipe, placer: Placer) = Deployments
        .of(worksIn = inGithub, knowledge = repoInGithub, recipe = recipe, placer = placer)
        .map(_ => ())
      (
        declared(addressed, Placer.Off("no key")),
        declared(bySource, Placer.Off("no key")),
        declared(addressed, Placer.Stub),
        declared(grit.core.recipe.TurnRecipe.Shipped, Placer.Off("no key"))
      ) ==> (
        Left(DeploymentRefusal.RecipeUnweighed("no key")),
        Left(DeploymentRefusal.RecipeUnweighed("no key")),
        Right(()),
        Right(())
      )
    }

    test(
      "a recipe offering by source with no corpus supplying a service is refused"
    ) {
      val addressed = grit.core.recipe.TurnRecipe.Shipped.copy(addressed = bySource.heard.focused)
      val unsupplying = grit.core.triage.Corpora
        .of(repoInGithub.all.map(_.copy(supplies = None)))
        .fold(n => sys.error(n.toString), identity)
      def declared(
          recipe: grit.core.recipe.TurnRecipe,
          knowledge: grit.core.triage.Corpora
      ) =
        Deployments.of(worksIn = inGithub, knowledge = knowledge, recipe = recipe).map(_ => ())
      (
        declared(addressed, grit.core.triage.Corpora.Empty),
        declared(bySource, unsupplying),
        declared(addressed, repoInGithub),
        declared(grit.core.recipe.TurnRecipe.Shipped, grit.core.triage.Corpora.Empty)
      ) ==> (
        Left(DeploymentRefusal.RecipeUnsourced),
        Left(DeploymentRefusal.RecipeUnsourced),
        Right(()),
        Right(())
      )
    }

    test(
      "a corpus supplying a service no worksIn or reaches link offers is refused"
    ) {
      def declared(
          worksIn: Vector[grit.core.place.WorksIn],
          reaches: Vector[grit.core.place.Reaches]
      ) = Deployments
        .of(worksIn = worksIn, reaches = reaches, knowledge = repoInGithub)
        .map(_ => ())
      (
        declared(Vector.empty, Vector.empty),
        declared(inGithub, Vector.empty),
        declared(
          Vector.empty,
          Vector(grit.core.place.Reaches(grit.core.place.Place.Everywhere, github))
        )
      ) ==> (
        Left(DeploymentRefusal.OffersUnlinked(repo, github)),
        Right(()),
        Right(())
      )
    }

    test("a recipe drawing a window wider than the assembly's is refused; at or under it is not") {
      // Deployments.of assembles within 1000 tokens.
      def drawn(budget: Long) = Deployments
        .of(recipe =
          grit.core.recipe.TurnRecipe.Shipped.copy(addressed =
            grit.core.recipe.Shaping(
              grit.core.context.Width.Within(grit.core.message.Tokens(budget), 4),
              grit.core.recipe.Offering.All
            )
          )
        )
        .map(_ => ())
      (drawn(1001), drawn(1000), drawn(400)) ==> (
        Left(
          DeploymentRefusal
            .Widens(grit.core.message.Tokens(1001), grit.core.message.Tokens(1000))
        ),
        Right(()),
        Right(())
      )
    }

    test("a sweep under a second is refused; a second is not") {
      (
        Deployments.of(sweep = 999.millis).map(_ => ()),
        Deployments.of(sweep = 1.second).map(_ => ())
      ) ==> (Left(DeploymentRefusal.SweepTooOften(999.millis)), Right(()))
    }

    test("two plugins of one name are refused, naming it") {
      Deployments
        .of(plugins =
          Vector(
            new TestPlugins.Keys(name("a")),
            new TestPlugins.Keys(name("a"), ToolName("other"))
          )
        )
        .map(_ => ()) ==> Left(DeploymentRefusal.PluginRepeated(name("a")))
    }

    test("a plugin needing one the deployment lacks is refused, naming both; present, accepted") {
      val keys = new TestPlugins.Keys(name("keys"))
      val reading = new TestPlugins.Reading(name("reading"), keys, declared = true)
      (
        Deployments.of(plugins = Vector(reading)).map(_ => ()),
        Deployments.of(plugins = Vector(keys, reading)).map(_ => ())
      ) ==> (Left(DeploymentRefusal.PluginUnmet(name("reading"), name("keys"))), Right(()))
    }

    test("a plugin's tool named as another plugin's, or as one of grit's own, is refused") {
      val keys = new TestPlugins.Keys(name("keys"))
      (
        Deployments
          .of(plugins = Vector(keys, new TestPlugins.Keys(name("more"))))
          .map(_ => ()),
        Deployments
          .of(plugins = Vector(new TestPlugins.Keys(name("asks"), ToolName("about"))))
          .map(_ => ()),
        Deployments
          .of(plugins = Vector(new TestPlugins.Keys(name("verdict"), ToolName("topic"))))
          .map(_ => ())
      ) ==> (
        Left(DeploymentRefusal.ToolRepeated(ToolName("keys"))),
        Left(DeploymentRefusal.ToolRepeated(ToolName("about"))),
        Left(DeploymentRefusal.ToolRepeated(ToolName("topic")))
      )
    }

    test("a plugin's tool asking for a plugin its own does not need is refused, naming both") {
      val keys = new TestPlugins.Keys(name("keys"))
      Deployments
        .of(plugins =
          Vector(keys, new TestPlugins.Reading(name("reading"), keys, declared = false))
        )
        .map(_ => ()) ==> Left(DeploymentRefusal.ToolUnneeded(name("reading"), name("keys")))
    }

    test("a plugin's tool booking a job not its plugin's is refused, naming both; its own is not") {
      val nudge = new TestPlugins.Named("nudge")
      def booking(jobs: Vector[grit.core.job.Job[?]]) =
        Deployments
          .of(plugins = Vector(new TestPlugins.Booking(name("books"), nudge, jobs)))
          .map(_ => ())
      (booking(Vector(nudge)), booking(Vector(new TestPlugins.Named("remind")))) ==> (
        Right(()),
        Left(
          DeploymentRefusal.JobUnowned(
            name("books"),
            grit.core.id.JobName.of("nudge").fold(sys.error, identity)
          )
        )
      )
    }

    test("two jobs of one name, among the plugins' and the deployment's own, are refused") {
      val nudge = new TestPlugins.Named("nudge")
      def books(n: String) = new TestPlugins.Booking(name(n), nudge, Vector(nudge))
      (
        Deployments.of(plugins = Vector(books("a")), jobs = Vector(nudge)).map(_ => ()),
        Deployments
          .of(plugins =
            Vector(
              new TestPlugins.Declaring(name("a"), Vector(nudge), Vector()),
              new TestPlugins.Declaring(name("b"), Vector(new TestPlugins.Named("nudge")), Vector())
            )
          )
          .map(_ => ()),
        Deployments
          .of(plugins = Vector(books("a")), jobs = Vector(new TestPlugins.Named("standup")))
          .map(_ => ())
      ) ==> (
        Left(DeploymentRefusal.JobRepeated(job("nudge"))),
        Left(DeploymentRefusal.JobRepeated(job("nudge"))),
        Right(())
      )
    }

    test("two schedules one declarer declares under one key are refused; two declarers' are not") {
      val nudge = new TestPlugins.Named("nudge")
      (
        Deployments
          .of(
            jobs = Vector(nudge),
            schedules = Vector(declared("daily", nudge), declared("daily", nudge))
          )
          .map(_ => ()),
        Deployments
          .of(
            plugins = Vector(new TestPlugins.Declaring(name("p"), Vector(), Vector())),
            jobs = Vector(nudge),
            schedules = Vector(declared("daily", nudge))
          )
          .map(_ => ())
      ) ==> (
        Left(
          DeploymentRefusal.ScheduleRepeated(
            grit.core.id.ScheduleId.declared(grit.core.id.Declarer.Deployment, key("daily"))
          )
        ),
        Right(())
      )
      // The same key under a plugin and under the deployment names two schedules.
      val owned = new TestPlugins.Named("owned")
      Deployments
        .of(
          plugins = Vector(
            new TestPlugins.Declaring(name("p"), Vector(owned), Vector(declared("daily", owned)))
          ),
          jobs = Vector(nudge),
          schedules = Vector(declared("daily", nudge))
        )
        .map(_.declared.map((by, d) => d.id(by))) ==> Right(
        Vector(
          grit.core.id.ScheduleId.declared(grit.core.id.Declarer.Plugin(name("p")), key("daily")),
          grit.core.id.ScheduleId.declared(grit.core.id.Declarer.Deployment, key("daily"))
        )
      )
    }

    test("a declared schedule whose job is not the deployment's job of that name is refused") {
      val nudge = new TestPlugins.Named("nudge")
      val id = grit.core.id.ScheduleId.declared(grit.core.id.Declarer.Deployment, key("daily"))
      (
        Deployments.of(schedules = Vector(declared("daily", nudge))).map(_ => ()),
        // Another job under the same name: its runs would read their parameters with this one.
        Deployments
          .of(
            jobs = Vector(nudge),
            schedules = Vector(declared("daily", new TestPlugins.Named("nudge")))
          )
          .map(_ => ()),
        Deployments
          .of(jobs = Vector(nudge), schedules = Vector(declared("daily", nudge)))
          .map(_ => ())
      ) ==> (
        Left(DeploymentRefusal.ScheduleJobless(id, job("nudge"))),
        Left(DeploymentRefusal.ScheduleJobless(id, job("nudge"))),
        Right(())
      )
    }

    test("a plugin declaring a schedule of a job not its own is refused, naming both") {
      val nudge = new TestPlugins.Named("nudge")
      (
        Deployments
          .of(
            plugins = Vector(
              new TestPlugins.Declaring(name("owner"), Vector(nudge), Vector()),
              new TestPlugins.Declaring(name("other"), Vector(), Vector(declared("daily", nudge)))
            )
          )
          .map(_ => ()),
        Deployments
          .of(plugins =
            Vector(
              new TestPlugins.Declaring(
                name("owner"),
                Vector(nudge),
                Vector(declared("daily", nudge))
              )
            )
          )
          .map(_ => ())
      ) ==> (Left(DeploymentRefusal.ScheduleUnowned(name("other"), job("nudge"))), Right(()))
    }

    test(
      "a plugin naming a compartment its deployment's visibility does not declare is refused, naming both"
    ) {
      def naming(cs: Compartment*) = Vector(new TestPlugins.Naming(name("p"), cs.toVector))
      (
        Deployments.of(plugins = naming(trial, client), visibility = trialDeclared).map(_ => ()),
        Deployments.of(plugins = naming(trial)).map(_ => ()),
        Deployments.of(plugins = naming(trial), visibility = trialDeclared).map(_ => ())
      ) ==> (
        Left(DeploymentRefusal.CompartmentUndeclared(Requirer.ByPlugin(name("p")), client)),
        Left(DeploymentRefusal.CompartmentUndeclared(Requirer.ByPlugin(name("p")), trial)),
        Right(())
      )
    }

    test(
      "an edge naming a compartment its deployment's visibility does not declare is refused, naming both"
    ) {
      def naming(cs: Compartment*) =
        Vector(edge("slack", asks = ServedEdge.Asks.Unanswered, naming = cs.toVector))
      (
        Deployments.of(edges = naming(trial, client), visibility = trialDeclared).map(_ => ()),
        Deployments.of(edges = naming(trial)).map(_ => ()),
        Deployments.of(edges = naming(trial), visibility = trialDeclared).map(_ => ())
      ) ==> (
        Left(DeploymentRefusal.CompartmentUndeclared(Requirer.ByEdge(EdgeName("slack")), client)),
        Left(DeploymentRefusal.CompartmentUndeclared(Requirer.ByEdge(EdgeName("slack")), trial)),
        Right(())
      )
    }

    test("identities trusting an attester no edge served is are refused, naming it") {
      def ok[A](e: Either[String, A]): A = e.fold(sys.error, identity)
      val realm = ok(grit.core.identity.Realm.of("slack", "T1"))
      val trusting = grit.core.identity.Identities
        .of(Vector(grit.core.identity.Vouching(AttesterName("slack"), realm)), Set.empty)
        .fold(r => sys.error(r.message), identity)
      // An edge named slack is not the attester slack unless it says so.
      val refused =
        Deployments.of(
          edges = Vector(edge("slack", asks = ServedEdge.Asks.Unanswered)),
          identities = trusting
        )
      (
        refused.map(_ => ()),
        refused.left.map(_.message),
        Deployments
          .of(
            edges =
              Vector(edge("chat", asks = ServedEdge.Asks.Unanswered, attests = Some("slack"))),
            identities = trusting
          )
          .map(_.identities.realmsOf(AttesterName("slack")))
      ) ==> (
        Left(DeploymentRefusal.AttesterUnserved(AttesterName("slack"))),
        Left("the identities trust slack to attest a realm, and no edge served is slack"),
        Right(Set(realm))
      )
    }

    test("two edges served saying they are one attester are refused, naming both") {
      val refused = Deployments.of(edges =
        Vector(
          edge("slack", asks = ServedEdge.Asks.Unanswered, attests = Some("slack")),
          edge("chat", asks = ServedEdge.Asks.Unanswered, attests = Some("slack"))
        )
      )
      (refused.map(_ => ()), refused.left.map(_.message)) ==> (
        Left(
          DeploymentRefusal
            .AttesterTwice(AttesterName("slack"), EdgeName("slack"), EdgeName("chat"))
        ),
        Left("two edges served, slack and chat, say they are slack")
      )
    }

    test("a group naming a realm no attester is trusted for is refused, naming the realm") {
      def ok[A](e: Either[String, A]): A = e.fold(sys.error, identity)
      val t1 = ok(grit.core.identity.Realm.of("slack", "T1"))
      val t2 = ok(grit.core.identity.Realm.of("slack", "T2"))
      val members = ok(grit.core.visibility.GroupName.of("members"))
      def grouping(realm: grit.core.identity.Realm): Visibility =
        Visibility
          .of(
            Compartments.of(Vector(trial)).fold(c => sys.error(Compartment.name(c)), identity),
            RoomLabels.Public,
            Vector(grit.core.visibility.Group(members, Set.empty, Set(realm))),
            Vector(grit.core.visibility.Grant(members, Label.at(Level.Internal)))
          )
          .fold(r => sys.error(r.toString), identity)
      val trusting = grit.core.identity.Identities
        .of(Vector(grit.core.identity.Vouching(AttesterName("slack"), t1)), Set.empty)
        .fold(r => sys.error(r.message), identity)
      def deployed(realm: grit.core.identity.Realm) =
        Deployments.of(
          edges = Vector(edge("slack", asks = ServedEdge.Asks.Unanswered, attests = Some("slack"))),
          visibility = grouping(realm),
          identities = trusting
        )
      (
        deployed(t2).map(_ => ()),
        deployed(t2).left.map(_.message),
        deployed(t1).map(_ => ())
      ) ==> (
        Left(DeploymentRefusal.RealmUnvouched(t2)),
        Left("a group names the realm slack:T2/, which the identities trust no attester for"),
        Right(())
      )
    }

    test(
      "a declared schedule cleared for a compartment its deployment's visibility does not declare is refused, naming both"
    ) {
      val nudge = new TestPlugins.Named("nudge")
      val inClient = Label.at(Level.Internal, client)
      val inTrial = Label.at(Level.Confidential, trial)
      (
        Deployments
          .of(
            jobs = Vector(nudge),
            schedules = Vector(declared("daily", nudge, inClient)),
            visibility = trialDeclared
          )
          .map(_ => ()),
        Deployments
          .of(
            plugins = Vector(
              new TestPlugins.Declaring(
                name("p"),
                Vector(nudge),
                Vector(declared("daily", nudge, inClient))
              )
            ),
            visibility = trialDeclared
          )
          .map(_ => ()),
        Deployments
          .of(
            jobs = Vector(nudge),
            schedules = Vector(declared("daily", nudge, inTrial)),
            visibility = trialDeclared
          )
          .map(_ => ())
      ) ==> (
        Left(
          DeploymentRefusal.CompartmentUndeclared(
            Requirer.BySchedule(
              grit.core.id.ScheduleId.declared(grit.core.id.Declarer.Deployment, key("daily"))
            ),
            client
          )
        ),
        Left(
          DeploymentRefusal.CompartmentUndeclared(
            Requirer.BySchedule(
              grit.core.id.ScheduleId
                .declared(grit.core.id.Declarer.Plugin(name("p")), key("daily"))
            ),
            client
          )
        ),
        Right(())
      )
    }

    test(
      "a deployment labelling rooms above public is accepted beside an edge that posts and answers a review"
    ) {
      def at(text: String) = grit.core.place.Place.read(text).fold(sys.error, identity)
      val labelled = Visibility
        .of(
          Compartments.Shipped,
          RoomLabels
            .of(
              Vector(at("slack:acme/#trial") -> Label.at(Level.Internal)),
              grit.core.visibility.Labelled.Mapped(Label.Public)
            )
            .fold(p => sys.error(p.written), identity),
          Vector.empty,
          Vector.empty
        )
        .fold(r => sys.error(r.toString), identity)
      val posting =
        edge("slack", asks = ServedEdge.Asks.Unanswered, reviews = Some(at("slack:acme/C1")))
      Deployments
        .of(
          edges = Vector(edge("mcp", asks = ServedEdge.Asks.Unanswered), posting),
          visibility = labelled
        )
        .map(_ => ()) ==> Right(())
    }

    test(
      "an accepted deployment runs every job, its plugins' and its own, by name, knowing whose"
    ) {
      val (nudge, standup) = (new TestPlugins.Named("nudge"), new TestPlugins.Named("standup"))
      Deployments
        .of(
          plugins = Vector(new TestPlugins.Declaring(name("p"), Vector(nudge), Vector())),
          jobs = Vector(standup)
        )
        .map(d =>
          (
            d.allJobs.named(job("nudge")),
            d.allJobs.named(job("standup")),
            d.allJobs.named(job("other"))
          )
        ) ==> Right(
        (Some(Owned.Plugins(name("p"), nudge)), Some(Owned.Deployments(standup)), None)
      )
    }

    test("a command named as a tool or as another command is refused, naming the repeated name") {
      def commanding(p: String, called: ToolName, tools: Vector[grit.core.plugin.PluginTool[?]]) =
        new TestPlugins.Commanding(
          name(p),
          Vector(new TestPlugins.Says(called)),
          tools
        )
      val refused = Vector(
        // as its own plugin's tool, as another plugin's, as grit's own, as another command
        Deployments.of(plugins =
          Vector(commanding("a", ToolName("keys"), Vector(new TestPlugins.Keys(name("k")).tools*)))
        ),
        Deployments.of(plugins =
          Vector(new TestPlugins.Keys(name("k")), commanding("a", ToolName("keys"), Vector()))
        ),
        Deployments.of(plugins = Vector(commanding("a", ToolName("about"), Vector()))),
        Deployments.of(plugins =
          Vector(
            commanding("a", ToolName("say"), Vector()),
            commanding("b", ToolName("say"), Vector())
          )
        )
      ).map(_.map(_ => ()))
      refused ==> Vector(
        Left(DeploymentRefusal.CommandRepeated(ToolName("keys"))),
        Left(DeploymentRefusal.CommandRepeated(ToolName("keys"))),
        Left(DeploymentRefusal.CommandRepeated(ToolName("about"))),
        Left(DeploymentRefusal.CommandRepeated(ToolName("say")))
      )
      Deployments
        .of(plugins =
          Vector(
            commanding("a", ToolName("say"), Vector()),
            commanding("b", ToolName("tell"), Vector())
          )
        )
        .map(_ => ()) ==> Right(())
    }

    test("a keeping command of a plugin with no documents is refused") {
      val notes = new TestPlugins.Notes(ToolName("note"))
      (
        Deployments
          .of(plugins = Vector(new TestPlugins.Commanding(name("p"), Vector(notes))))
          .map(_ => ()),
        Deployments
          .of(plugins =
            Vector(
              new TestPlugins.Commanding(
                name("p"),
                Vector(notes),
                documents = Some(TestPlugins.Tallies)
              )
            )
          )
          .map(_ => ())
      ) ==> (Left(DeploymentRefusal.CommandUnshelved(name("p"), ToolName("note"))), Right(()))
    }

    test("a plugin's keeping job is refused unless its plugin keeps documents") {
      val tally = new TestPlugins.Tallying("tally")
      Deployments
        .of(plugins = Vector(new TestPlugins.Declaring(name("p"), Vector(tally), Vector())))
        .map(_ => ()) ==> Left(DeploymentRefusal.KeepsUnshelved(name("p"), job("tally")))
    }

    test("of two plugins with keeping jobs, the refusal names the one that keeps no documents") {
      val (kept, unshelved) =
        (new TestPlugins.Tallying("kept"), new TestPlugins.Tallying("unshelved"))
      Deployments
        .of(plugins =
          Vector(
            new TestPlugins.Declaring(name("a"), Vector(kept), Vector(), Some(TestPlugins.Tallies)),
            new TestPlugins.Declaring(name("b"), Vector(unshelved), Vector())
          )
        )
        .map(_ => ()) ==> Left(DeploymentRefusal.KeepsUnshelved(name("b"), job("unshelved")))
    }

    test(
      "a plugin's dreaming job is refused unless its plugin keeps documents, and runs under its terms when it does"
    ) {
      val dream = new TestPlugins.Dreaming("dream")
      val refused = Deployments
        .of(plugins = Vector(new TestPlugins.Declaring(name("p"), Vector(dream), Vector())))
        .map(_ => ())
      val kept = Deployments
        .of(plugins =
          Vector(
            new TestPlugins.Declaring(name("p"), Vector(dream), Vector(), Some(TestPlugins.Tallies))
          )
        )
        .map(_.allJobs.named(job("dream")))
      (refused, kept) ==> (
        Left(DeploymentRefusal.KeepsUnshelved(name("p"), job("dream"))),
        Right(Some(Owned.Dreams(name("p"), TestPlugins.Tallies.terms, dream)))
      )
    }

    test("an accepted deployment runs a plugin's keeping job under its plugin's terms") {
      val tally = new TestPlugins.Tallying("tally")
      Deployments
        .of(plugins =
          Vector(
            new TestPlugins.Declaring(name("p"), Vector(tally), Vector(), Some(TestPlugins.Tallies))
          )
        )
        .map(_.allJobs.named(job("tally"))) ==>
        Right(Some(Owned.Keeps(name("p"), TestPlugins.Tallies.terms, tally)))
    }

    test(
      "a deployment runs under grit's epoch joined with its version, two versions under two strings"
    ) {
      val second = DeploymentVersion.of("2").fold(r => sys.error(r.message), identity)
      val (first, next) = (
        Deployments.of().map(_.runsUnder),
        Deployments.of(version = second).map(_.runsUnder)
      )
      first ==> Right(s"${grit.turn.Turn.Epoch}+1")
      next ==> Right(s"${grit.turn.Turn.Epoch}+2")
      next.map(grit.turn.Turn.epochOf) ==> Right(grit.turn.Turn.Epoch)
    }

    test("a version holding +, a space or nothing, or over 32 characters, is refused") {
      val malformed = Vector("a+b", "a b", "", "v" * 33)
      malformed.map(DeploymentVersion.of) ==> malformed.map(r =>
        Left(DeploymentRefusal.VersionMalformed(r))
      )
      DeploymentVersion.of("v1.2-rc" + "x" * 25).map(DeploymentVersion.value) ==>
        Right("v1.2-rc" + "x" * 25)
    }

    test("a deployment declared with every argument but jobs and schedules has none of either") {
      val assigned = grit.core.model.Assignment(
        grit.core.model.ModelRef(
          grit.core.model.ModelId.of("openai/gpt-oss-120b").getOrElse(sys.error("model id")),
          None
        ),
        100,
        None
      )
      Deployment
        .of(
          edges = Vector.empty,
          worksIn = Vector.empty,
          reaches = Vector.empty,
          plugins = Vector.empty,
          policy = grit.core.model.Policy.one(assigned, assigned, assigned, assigned),
          offer =
            Offer(Offered.Read, grit.turn.TurnLoop.Rounds.of(4).getOrElse(sys.error("rounds"))),
          assembly = Assembly.Linear(grit.core.message.Tokens(1000)),
          placer = Placer.Stub,
          lifecycle = grit.core.period.LifecycleSettings.Default,
          budget = grit.core.spend.Budget(java.time.ZoneOffset.UTC, None),
          speaking = grit.core.speech.Speaking.Off,
          sweep = 30.seconds,
          shadows = Vector.empty,
          knowledge = grit.core.triage.Corpora.Empty,
          recipe = grit.core.recipe.TurnRecipe.Shipped,
          persona = grit.core.persona.Persona.Grit,
          review = None,
          formats = PagedText.formats
        )
        .map(d => (d.jobs, d.schedules, d.declared)) ==> Right((Vector(), Vector(), Vector()))
    }

    test("a deployment keeps the subagents it declares, and has none unless it declares them") {
      import SubagentFixtures.{coder, coding, ok}
      val subagent = ok(SubagentFixtures.subagent(coder, coding, Integrity.Member))
      val subagents = ok(Subagents.of(Vector(subagent)))
      Deployments
        .of(subagents = subagents, repositories = Vector(clone(SubagentFixtures.scratch)))
        .map(_.subagents(coder)) ==> Right(Some(subagent))
      Deployments.of().map(_.subagents(coder)) ==> Right(None)
    }

    test("a coding type working in a repository no clone is declared of is refused, naming both") {
      import SubagentFixtures.{coder, coding, ok, scratch}
      val subagents =
        ok(Subagents.of(Vector(ok(SubagentFixtures.subagent(coder, coding, Integrity.Member)))))
      val refused = Deployments.of(subagents = subagents, repositories = Vector(clone(other)))
      (refused.map(_ => ()), refused.left.map(_.message)) ==> (
        Left(DeploymentRefusal.CloneUndeclared(coder, scratch)),
        Left("the coding subagent coder works in scratch, and no clone of it is declared")
      )
    }

    test("a repository declared twice is refused") {
      Deployments
        .of(repositories = Vector(clone(other), clone(other, "/elsewhere")))
        .map(_ => ()) ==> Left(DeploymentRefusal.RepositoryRepeated(other))
    }

    test("two coding types at one repository under different allowlists are refused, naming both") {
      import SubagentFixtures.{coder, coding, ok, scratch}
      val wider = coding.copy(allowlist =
        ok(
          grit.core.host.Allowlist.of(
            Vector(
              grit.core.host.Allowlist.Rule.Exactly(ok(grit.core.host.Argv.of("git", "diff")))
            ),
            1.minute
          )
        )
      )
      val reviewer = ok(grit.core.id.AgentType.of("reviewer"))
      val subagents = ok(
        Subagents.of(
          Vector(
            ok(SubagentFixtures.subagent(coder, coding, Integrity.Member)),
            ok(SubagentFixtures.subagent(reviewer, wider, Integrity.Member))
          )
        )
      )
      Deployments
        .of(subagents = subagents, repositories = Vector(clone(scratch)))
        .map(_ => ()) ==> Left(DeploymentRefusal.AllowlistsDiffer(scratch, Vector(coder, reviewer)))
    }

    test(
      "a hosted repository whose compile its allowlist does not permit is refused, naming both; " +
        "one it permits is hosted with it"
    ) {
      import SubagentFixtures.{coder, coding, ok, scratch}
      val subagents =
        ok(Subagents.of(Vector(ok(SubagentFixtures.subagent(coder, coding, Integrity.Member)))))
      val build = ok(grit.core.host.Argv.of("./mill", "__.compile"))
      val status = ok(grit.core.host.Argv.of("git", "status"))
      val refused =
        Deployments.of(
          subagents = subagents,
          repositories = Vector(clone(scratch, compile = Some(build)))
        )
      (
        refused.map(_ => ()),
        refused.left.map(_.message),
        Deployments
          .of(subagents = subagents, repositories = Vector(clone(scratch, compile = Some(status))))
          .map(_.hosted.map(_.cloned.compile))
      ) ==> (
        Left(DeploymentRefusal.CompileUnlisted(scratch, build)),
        Left(
          "the repository scratch declares the compile `./mill __.compile`, which the allowlist " +
            "its coding subagents run under does not permit"
        ),
        Right(Vector(Some(status)))
      )
    }

    test("a hosted repository whose compile an outside rule of its allowlist permits is refused") {
      import SubagentFixtures.{coder, ok, scratch}
      val build = ok(grit.core.host.Argv.of("./mill", "__.compile"))
      val rule = grit.core.host.Allowlist.Rule.Leading(ok(grit.core.host.Argv.of("./mill")))
      val outside = ok(grit.core.host.Allowlist.of(Vector(rule), 1.minute, outside = Vector(rule)))
      val refused = Deployments.of(
        subagents = ok(
          Subagents.of(
            Vector(
              ok(
                SubagentFixtures.subagent(
                  coder,
                  Subagent.Tools.Coding(Vector.empty, scratch, outside),
                  Integrity.Member
                )
              )
            )
          )
        ),
        repositories = Vector(clone(scratch, compile = Some(build)))
      )
      (refused.map(_ => ()), refused.left.map(_.message)) ==> (
        Left(DeploymentRefusal.CompileOutside(scratch, build)),
        Left(
          "the repository scratch declares the compile `./mill __.compile`, which an outside " +
            "rule of the allowlist its coding subagents run under permits: a compile's output " +
            "gates commits, so it may not come from outside the repository"
        )
      )
    }

    test(
      "a hosted repository whose shutdown no rule of its allowlist clears is refused, naming both; " +
        "one it clears is hosted with it"
    ) {
      import SubagentFixtures.{coder, ok, scratch}
      val status = ok(grit.core.host.Argv.of("git", "status"))
      val rule = grit.core.host.Allowlist.Rule.Exactly(status)
      val clears = ok(grit.core.host.Allowlist.of(Vector(rule), 1.minute, Vector(rule)))
      def hosted(allowlist: grit.core.host.Allowlist) =
        ok(
          Subagents.of(
            Vector(
              ok(
                SubagentFixtures.subagent(
                  coder,
                  Subagent.Tools.Coding(Vector.empty, scratch, allowlist),
                  Integrity.Member
                )
              )
            )
          )
        )
      val shutdown = grit.core.host.Shutdown(status, None)
      val unlisted = hosted(SubagentFixtures.coding.allowlist)
      val refused = Deployments.of(
        subagents = unlisted,
        repositories = Vector(clone(scratch, shutdown = Some(shutdown)))
      )
      (
        refused.map(_ => ()),
        refused.left.map(_.message),
        Deployments
          .of(
            subagents = hosted(clears),
            repositories = Vector(clone(scratch, shutdown = Some(shutdown)))
          )
          .map(_.hosted.map(_.cloned.shutdown))
      ) ==> (
        Left(DeploymentRefusal.ShutdownUncleared(scratch, status)),
        Left(
          "the repository scratch declares the shutdown `git status`, which the allowlist its " +
            "coding subagents run under does not clear"
        ),
        Right(Vector(Some(shutdown)))
      )
    }

    test(
      "a set-up no rule of its repository's allowlist clears is refused, naming both; one no " +
        "coding subagent hosts is refused, saying so; one its allowlist clears is hosted with it"
    ) {
      import SubagentFixtures.{coder, ok, scratch}
      val install = ok(grit.core.host.Argv.of("npm", "ci"))
      val rule = grit.core.host.Allowlist.Rule.Exactly(install)
      val clears = ok(grit.core.host.Allowlist.of(Vector(rule), 1.minute, Vector(rule)))
      def hosted(allowlist: grit.core.host.Allowlist) =
        ok(
          Subagents.of(
            Vector(
              ok(
                SubagentFixtures.subagent(
                  coder,
                  Subagent.Tools.Coding(Vector.empty, scratch, allowlist),
                  Integrity.Member
                )
              )
            )
          )
        )
      val setUp = ok(grit.core.host.SetUp.of(install, 5.minutes))
      val declaring = Vector(clone(scratch, setUp = Some(setUp)))
      val refused = Deployments.of(
        subagents = hosted(SubagentFixtures.coding.allowlist),
        repositories = declaring
      )
      val unhosted = Deployments.of(repositories = declaring)
      (
        refused.map(_ => ()),
        refused.left.map(_.message),
        unhosted.map(_ => ()),
        unhosted.left.map(_.message),
        Deployments
          .of(subagents = hosted(clears), repositories = declaring)
          .map(_.hosted.map(_.cloned.setUp))
      ) ==> (
        Left(DeploymentRefusal.SetUpUncleared(scratch, install)),
        Left(
          "the repository scratch declares the set-up `npm ci`, which no allowlist its coding " +
            "subagents run under clears"
        ),
        Left(DeploymentRefusal.SetUpUnhosted(scratch, install)),
        Left(
          "the repository scratch declares the set-up `npm ci`, but no coding subagent works in " +
            "it, so no allowlist clears it"
        ),
        Right(Vector(Some(setUp)))
      )
    }

    test("an edge named as grit names a repository's edge is refused") {
      Deployments
        .of(edges = Vector(edge("repository:scratch", asks = ServedEdge.Asks.Unanswered)))
        .map(_ => ()) ==>
        Left(DeploymentRefusal.EdgeReserved(EdgeName("repository:scratch")))
    }

    test(
      "a deployment hosts each repository a coding type works in, with its allowlist, and no other"
    ) {
      import SubagentFixtures.{coder, coding, ok, scratch}
      val subagents =
        ok(Subagents.of(Vector(ok(SubagentFixtures.subagent(coder, coding, Integrity.Member)))))
      Deployments
        .of(subagents = subagents, repositories = Vector(clone(other), clone(scratch)))
        .map(_.hosted.map(h => (h.cloned, h.allowlist))) ==>
        Right(Vector((clone(scratch), coding.allowlist)))
    }

    test("a repository held on two machines is refused, naming both") {
      import SubagentFixtures.scratch
      Deployments
        .of(
          repositories = Vector(clone(scratch)),
          holding = Vector(scratch -> laptop, scratch -> sandbox),
          runs = Map(laptop -> 1, sandbox -> 1)
        )
        .map(_ => ()) ==> Left(
        DeploymentRefusal.MachinesMisdeclared(
          "the repository scratch is held on two machines, laptop and sandbox"
        )
      )
    }

    test("a machine other than the engine's holding a repository with no run limit is refused") {
      import SubagentFixtures.scratch
      Deployments
        .of(repositories = Vector(clone(scratch)), holding = Vector(scratch -> laptop))
        .map(_ => ()) ==> Left(
        DeploymentRefusal.MachinesMisdeclared(
          "the machine laptop holds a repository and has no run limit"
        )
      )
    }

    test("an edge whose credentials name an undeclared machine is refused, naming both") {
      import grit.core.host.MachineName
      val served = edge("serve", ServedEdge.Asks.Unanswered, on = Set(MachineName.Local, laptop))
      val commands = edge("commands", ServedEdge.Asks.Unanswered, on = Set(laptop, sandbox))
      val refused = Deployments.of(edges = Vector(served, commands), runs = Map(laptop -> 1))
      (
        refused.map(_ => ()),
        refused.left.map(_.message),
        Deployments.of(edges = Vector(served), runs = Map(laptop -> 1)).map(_.machines.all)
      ) ==> (
        Left(DeploymentRefusal.MachineUndeclared(EdgeName("commands"), sandbox)),
        Left(
          "the credentials of the edge commands name the machine sandbox, which the deployment does not declare"
        ),
        Right(Set(MachineName.Local, laptop))
      )
    }

    test("a repository held on a machine with no clone of it declared is refused, naming both") {
      import SubagentFixtures.scratch
      Deployments
        .of(holding = Vector(scratch -> laptop), runs = Map(laptop -> 1))
        .map(_ => ()) ==> Left(DeploymentRefusal.HoldingUncloned(scratch, laptop))
    }

    test("a refusal of a held repository with no clone says which machine holds which") {
      import SubagentFixtures.scratch
      DeploymentRefusal.HoldingUncloned(scratch, laptop).message ==>
        "the machine laptop is declared to hold scratch, and no clone of it is declared"
    }

    test("each hosted repository is on the machine it is held on, the engine's when none") {
      import SubagentFixtures.{coder, coding, ok, scholar, scratch}
      val subagents = ok(
        Subagents.of(
          Vector(
            ok(SubagentFixtures.subagent(coder, coding, Integrity.Member)),
            ok(
              SubagentFixtures.subagent(scholar, coding.copy(repository = other), Integrity.Member)
            )
          )
        )
      )
      Deployments
        .of(
          subagents = subagents,
          repositories = Vector(clone(other), clone(scratch)),
          machine = desktop,
          holding = Vector(scratch -> laptop),
          runs = Map(laptop -> 2)
        )
        .map(d =>
          Vector(desktop, laptop, sandbox).map(m => d.hostedOn(m).map(_.cloned.repository))
        ) ==> Right(Vector(Vector(other), Vector(scratch), Vector.empty))
    }
  }
}
