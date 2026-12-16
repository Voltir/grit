package grit.turn

import java.time.Instant

import scala.collection.immutable.VectorMap

import grit.core.classify.Answer
import grit.core.context.Width
import grit.core.edge.InMemoryEdges
import grit.core.flow.TestTainted
import grit.core.id.{
  ClaimHolder,
  ConversationId,
  CorpusName,
  EdgeName,
  EntryId,
  EntrySeq,
  QuestionName,
  TestCallSlots,
  ToolCallId,
  TurnRef,
  TurnSeq
}
import grit.core.identity.{Account, TestAccounts}
import grit.core.message.{AssistantBlock, Message, Tokens, Usage}
import grit.core.period.Probability
import grit.core.persona.Persona
import grit.core.place.{Directory, Place, Reaches, Repository, Service, WorkName, WorksIn}
import grit.core.prompt.{Fragment, Layer, SystemPrompt}
import grit.core.recipe.{ByFocus, Offering, ServiceOffer, Shaping, TurnRecipe}
import grit.core.speech.Venue
import grit.core.store.{
  Entry,
  InMemoryConversationStore,
  InMemoryEntryStore,
  InMemoryPrincipals,
  InMemoryVoiceStore,
  Origin,
  Payload,
  TestJot,
  Tx
}
import grit.core.tool.{
  Args,
  Believed,
  Bound,
  Field,
  Gate,
  Hosted,
  Outcome,
  Repairs,
  Retry,
  Tool,
  ToolName,
  ToolSet,
  ToolSpec,
  Toolbox,
  Writes
}
import grit.core.triage.{Bound as TriageBound, Corpora, Corpus, Gate as TriageGate, Reading, Tags}
import grit.core.visibility.Integrity
import grit.core.visibility.{Clearance, Cleared, Label, Level, Party, TestLabels, Visibility}
import grit.dbos.sql.TestTx

import utest.*

/** [[TurnOffer.decide]]: the prompt a turn is offered, by where it happens. */
object TurnOfferTests extends TestSuite {
  import TurnFixtures.{Prompts, ToolSets, budget}

  private val slack = Origin.Slack("T1", "C1", "1.0")

  /** The prompt `origin`'s first turn is offered, and
    * the root it was recorded with; the turn starts with `root`.
    */
  private def offeredAs(
      origin: Origin,
      root: Payload,
      persona: Persona = Persona.Grit,
      weighed: Option[Tags] = None,
      renders: Map[EdgeName, String] = Map.empty,
      voices: InMemoryVoiceStore = new InMemoryVoiceStore,
      holder: Origin -> Option[ClaimHolder] = _ => None
  ): (String, TurnOffer.Root) = {
    given grit.core.store.Tx = TestTx.fake
    val r = recordedAs(origin, root, persona, weighed, renders, voices, holder)
    Prompts
      .prompt(r.prompt)
      .fold(e => throw new java.lang.AssertionError(e.toString), p => (p.render, r.root))
  }

  /** What [[offeredAs]] records, the turn decided on as `answering` and placed at `venue`. */
  private def recordedAs(
      origin: Origin,
      root: Payload,
      persona: Persona = Persona.Grit,
      weighed: Option[Tags] = None,
      renders: Map[EdgeName, String] = Map.empty,
      voices: InMemoryVoiceStore = new InMemoryVoiceStore,
      holder: Origin -> Option[ClaimHolder] = _ => None,
      answering: Boolean = false,
      venue: Venue = Venue.Thread
  ): TurnOffer.Recorded = {
    given grit.core.store.Tx = TestTx.fake
    val conversations = new InMemoryConversationStore
    val c: ConversationId = conversations
      .findOrCreate(origin, Account.Local, Label.Public)
      .fold(e => throw new java.lang.AssertionError(e.toString), _.id)
    val edges = new InMemoryEdges
    val hosting = TurnHosting(
      conversations,
      Prompts,
      ToolSets,
      edges,
      edges,
      voices,
      TurnFixtures.LocalAsker
    )
    val tooling = TurnTooling[{}](
      Toolbox.of[{}]().fold(d => throw new java.lang.AssertionError(d.toString), identity),
      Toolbox.Empty,
      Vector.empty,
      new TestJot,
      budget(5),
      persona = persona,
      renders = renders
    )
    val entries = new InMemoryEntryStore
    entries.insert(
      Entry(
        EntryId("root"),
        c,
        TurnSeq.First,
        None,
        EntrySeq(0),
        root,
        Instant.EPOCH,
        Integrity.Member
      )
    )
    TurnOffer
      .decide(
        hosting,
        entries,
        new InMemoryPrincipals,
        java.time.ZoneOffset.UTC,
        tooling,
        TurnRef(c, TurnSeq.First),
        weighed,
        answering,
        venue,
        Tx.classification,
        holder
      )
      .fold(f => throw new java.lang.AssertionError(f.toString), identity)
  }

  /** The prompt `origin`'s first turn, a person's message to grit, is offered. */
  private def offered(origin: Origin): String =
    offeredAs(origin, Payload.Message(Message.User("hi")))._1

  /** A tool named `name` that says `name` back, asking first when `asks`. */
  private def tool(name: ToolName, asks: Boolean): Tool[String] =
    Tool(
      ToolSpec(
        name,
        s"Says ${ToolName.value(name)}.",
        Args.of((text = Field.text("What."))).map(_.text)
      ),
      if (asks) Gate.Ask(t => t) else Gate.Free,
      t => t,
      Believed.Default,
      _ => Outcome.Done(ToolName.value(name))
    )

  private def box(tools: Tool[String]*): Toolbox[{}] =
    Toolbox.of[{}](tools*).fold(d => throw new java.lang.AssertionError(d.toString), identity)

  /** The names of the tools `origin`'s first turn is offered, `about` offered everywhere,
    * `propose` and `probe` to the operator, and `label_room` and `quiet_room` administering; the
    * turn starts with `root` when given, which triage decided to answer when `answering`.
    */
  private def names(
      origin: Origin,
      root: Option[Payload] = None,
      answering: Boolean = false,
      subagents: Spawnable = Spawnable.empty,
      principals: InMemoryPrincipals = new InMemoryPrincipals
  ): Vector[String] = {
    given grit.core.store.Tx = TestTx.fake
    val conversations = new InMemoryConversationStore
    val c: ConversationId = conversations
      .findOrCreate(origin, Account.Local, Label.Public)
      .fold(e => throw new java.lang.AssertionError(e.toString), _.id)
    val edges = new InMemoryEdges
    val hosting = TurnHosting(
      conversations,
      Prompts,
      ToolSets,
      edges,
      edges,
      new InMemoryVoiceStore,
      TurnFixtures.LocalAsker
    )
    val tooling = TurnTooling[{}](
      box(tool(ToolName("about"), asks = false)),
      box(tool(ToolName("propose"), asks = true), tool(ToolName("probe"), asks = true)),
      Vector.empty,
      new TestJot,
      budget(5),
      administering =
        box(tool(ToolName("label_room"), asks = true), tool(ToolName("quiet_room"), asks = true)),
      subagents = subagents
    )
    val entries = new InMemoryEntryStore
    root.foreach(payload =>
      entries.insert(
        Entry(
          EntryId("root"),
          c,
          TurnSeq.First,
          None,
          EntrySeq(0),
          payload,
          Instant.EPOCH,
          Integrity.Member
        )
      )
    )
    TurnOffer
      .decide(
        hosting,
        entries,
        principals,
        java.time.ZoneOffset.UTC,
        tooling,
        TurnRef(c, TurnSeq.First),
        None,
        answering,
        Venue.Thread,
        Tx.classification,
        _ => None
      )
      .flatMap(r => ToolSets.get(r.tools).left.map(e => TurnFailure.Store(e.toString)))
      .fold(
        f => throw new java.lang.AssertionError(f.toString),
        _.tools.map(t => ToolName.value(t.name))
      )
  }

  private val github: Service =
    Service.of("github").fold(e => throw new java.lang.AssertionError(e), identity)

  private def named(name: String): ToolName =
    ToolName.of(name).fold(e => throw new java.lang.AssertionError(e.toString), identity)

  /** An advert's entry for a tool named `name`, asking first when `asks`. */
  private def advert(name: String, asks: Boolean = false): ToolSet.Entry =
    ToolSet.Entry(named(name), s"Does $name.", ujson.Obj("type" -> "object"), asks, Retry.Rerun)

  /** `hosted`, a hosted tool the engine describes, named `name`. */
  private def described(name: String): Hosted[String] =
    new Hosted(
      ToolSpec(named(name), s"Does $name.", Args.of((text = Field.text("What."))).map(_.text)),
      Gate.Free,
      t => t,
      Believed.Default
    )

  /** The recorded offer of `slack`'s first turn, linked by `links`, and its set's names, while
    * an edge at `github`'s place advertises `entries`; the engine has `about` of its own and
    * describes the hosted `fetch`.
    */
  private def linked(
      links: Vector[WorksIn],
      entries: Vector[ToolSet.Entry]
  ): (TurnOffer.Recorded, Vector[String]) = {
    given grit.core.store.Tx = TestTx.fake
    val conversations = new InMemoryConversationStore
    val c: ConversationId = conversations
      .findOrCreate(slack, Account.Local, Label.Public)
      .fold(e => throw new java.lang.AssertionError(e.toString), _.id)
    val edges = new InMemoryEdges
    val set =
      ToolSet.of(entries).fold(d => throw new java.lang.AssertionError(d.toString), identity)
    ToolSets.keep(set)
    edges.advertiseAs(edges.register(Set(github.place)), github.place, set, Vector.empty)
    val hosting = TurnHosting(
      conversations,
      Prompts,
      ToolSets,
      edges,
      edges,
      new InMemoryVoiceStore,
      TurnFixtures.LocalAsker
    )
    val tooling = TurnTooling[{}](
      box(tool(ToolName("about"), asks = false)),
      Toolbox.Empty,
      Vector(described("fetch")),
      new TestJot,
      budget(5),
      worksIn = links
    )
    TurnOffer
      .decide(
        hosting,
        new InMemoryEntryStore,
        new InMemoryPrincipals,
        java.time.ZoneOffset.UTC,
        tooling,
        TurnRef(c, TurnSeq.First),
        None,
        false,
        Venue.Thread,
        Tx.classification,
        _ => None
      )
      .flatMap(r =>
        ToolSets
          .get(r.tools)
          .left
          .map(e => TurnFailure.Store(e.toString))
          .map(set => r -> set.tools.map(t => ToolName.value(t.name)))
      )
      .fold(f => throw new java.lang.AssertionError(f.toString), identity)
  }

  private val elsewhere: Service =
    Service.of("elsewhere").fold(e => throw new java.lang.AssertionError(e), identity)

  /** The recorded offer of `slack`'s first turn, rooted on `root`, its set's names and its
    * rendered prompt: the conversation works in `github`, whose edge advertises
    * `github_search`, and reaches `elsewhere`, as `heard` lets a heard turn, whose edge
    * advertises `entries` with the Place fragments `declared`; the engine has `about` of its own.
    */
  private def reaching(
      root: Payload,
      entries: Vector[ToolSet.Entry],
      recipe: TurnRecipe = TurnRecipe.Shipped,
      knowledge: Corpora = Corpora.Empty,
      weighed: Option[Tags] = None,
      answering: Boolean = false,
      declared: Vector[Fragment] = Vector.empty,
      heard: Reaches.Heard = Reaches.Heard.Never
  ): (TurnOffer.Recorded, Vector[String], String) = {
    given grit.core.store.Tx = TestTx.fake
    val conversations = new InMemoryConversationStore
    val c: ConversationId = conversations
      .findOrCreate(slack, Account.Local, Label.Public)
      .fold(e => throw new java.lang.AssertionError(e.toString), _.id)
    val edges = new InMemoryEdges
    def advertising(at: Place, tools: Vector[ToolSet.Entry], fragments: Vector[Fragment]): Unit = {
      val set =
        ToolSet.of(tools).fold(d => throw new java.lang.AssertionError(d.toString), identity)
      ToolSets.keep(set)
      val _ = Prompts.keep(fragments)
      edges.advertiseAs(edges.register(Set(at)), at, set, fragments)
    }
    advertising(github.place, Vector(advert("github_search")), Vector.empty)
    advertising(elsewhere.place, entries, declared)
    val hosting = TurnHosting(
      conversations,
      Prompts,
      ToolSets,
      edges,
      edges,
      new InMemoryVoiceStore,
      TurnFixtures.LocalAsker
    )
    val slackTeams = Place.under(grit.core.place.Namespace.Slack, Vector.empty)
    val tooling = TurnTooling[{}](
      box(tool(ToolName("about"), asks = false)),
      Toolbox.Empty,
      Vector.empty,
      new TestJot,
      budget(5),
      worksIn = Vector(WorksIn(slackTeams, github)),
      reaches = Vector(Reaches(slackTeams, elsewhere, heard)),
      recipe = recipe,
      knowledge = knowledge
    )
    val log = new InMemoryEntryStore
    log.insert(
      Entry(
        EntryId("root"),
        c,
        TurnSeq.First,
        None,
        EntrySeq(0),
        root,
        Instant.EPOCH,
        Integrity.Member
      )
    )
    TurnOffer
      .decide(
        hosting,
        log,
        new InMemoryPrincipals,
        java.time.ZoneOffset.UTC,
        tooling,
        TurnRef(c, TurnSeq.First),
        weighed,
        answering,
        Venue.Thread,
        Tx.classification,
        _ => None
      )
      .flatMap(r =>
        (for {
          set <- ToolSets.get(r.tools)
          prompt <- Prompts.prompt(r.prompt)
        } yield (r, set.tools.map(t => ToolName.value(t.name)), prompt.render)).left
          .map(e => TurnFailure.Store(e.toString))
      )
      .fold(f => throw new java.lang.AssertionError(f.toString), identity)
  }

  private val repo: CorpusName =
    CorpusName.of("repo").fold(e => throw new java.lang.AssertionError(e), identity)

  /** A catalog whose one source, `repo`, is supplied by `github`'s tools. */
  private val repoInGithub: Corpora = Corpora
    .of(Vector(Corpus(repo, "the repository", Place.Everywhere, Some(github))))
    .fold(n => throw new java.lang.AssertionError(n), identity)

  /** Triage's tags for a root whose `repo` source reads `p`. */
  private def repoReads(p: Double): Option[Tags] = Some(
    Tags.Weighed(
      VectorMap(QuestionName.per(Tags.V2.sourcePrefix, repo) -> Answer.YesNo(p)),
      "jev",
      Usage.Zero
    )
  )

  /** Heard turns offered a service's tools when one of its sources reads at least 0.2, their
    * windows drawn `narrow`; addressed turns as shipped.
    */
  private val narrow = Width.Within(Tokens(9000), 4)
  private val heardBySource = TurnRecipe(
    ByFocus.both(Shaping(narrow, Offering.BySource(Probability.clamped(0.2)))),
    TurnRecipe.Shipped.addressed
  )

  private val heardRoot = Payload.Heard("someone should look at the repo")

  private def set(entries: ToolSet.Entry*): ToolSet =
    ToolSet.of(entries.toVector).fold(d => throw new java.lang.AssertionError(d.toString), identity)

  private def expected(origin: Origin, persona: Persona): String =
    SystemPrompt
      .of(
        Vector(
          TurnPrompt.Base,
          TurnPrompt.Candour,
          TurnPrompt.Answering,
          TurnPrompt.Security,
          TurnPrompt.TagRule,
          TurnPrompt.edge(origin)
        ) ++
          TurnPrompt.destination(origin) ++ TurnPrompt.called(persona, origin) :+
          TurnPrompt.room(origin, Label.Public) :+
          TurnPrompt.reach(None, TurnPrompt.Serving.Unserved)
      )
      .render

  private val confidentialTrial = Label.at(Level.Confidential, TurnFixtures.trial)
  private val internal = Label.at(Level.Internal)
  private val internalFinance = Label.at(Level.Internal, TurnFixtures.finance)

  private def service(name: String): Service =
    Service.of(name).fold(e => throw new java.lang.AssertionError(e), identity)

  private val vault = service("vault")
  private val attic = service("attic")
  private val trialRoom = TestLabels.place("slack:T1/C-trial")
  private val general = TestLabels.place("slack:T1/C-general")
  private val dir = Directory.of("/work").fold(e => throw new java.lang.AssertionError(e), identity)

  /* The deployment: a trial room and a public one to post in; github and elsewhere contain
   * internal {}, vault restricted {}, attic is unplaced; github is trusted with confidential
   * {trial}, elsewhere with nothing declared. */
  private val labelled: Visibility = TurnFixtures.labelling(
    Vector(
      slack.place -> confidentialTrial,
      Place.of(dir) -> confidentialTrial,
      trialRoom -> confidentialTrial,
      general -> Label.Public,
      github.place -> internal,
      elsewhere.place -> internal,
      vault.place -> Label.at(Level.Restricted)
    ),
    Vector(Cleared(Party.Service(github), confidentialTrial))
  )

  /** `post_x`, writing to `trial` (at [[trialRoom]]) or `general`; `post_y`, to `general`. */
  private def writing(name: String, to: VectorMap[String, Place]): ToolSet.Entry =
    advert(name).copy(writes =
      Some(
        Writes.of(to, p => p, "Where.").fold(e => throw new java.lang.AssertionError(e), _.placed)
      )
    )
  private val postX = writing("post_x", VectorMap("trial" -> trialRoom, "general" -> general))
  private val postY = writing("post_y", VectorMap("general" -> general))

  /** The recorded offer of `origin`'s first turn, a person's message, its set and its rendered
    * prompt, decided in `tx`: linked by `worksIn` and `reaches`, each place of `adverts`
    * advertising its entries; the engine has `about` of its own and describes `hosted`, and
    * `hostedAt` by workspace.
    */
  private def offeredIn(
      tx: Tx,
      origin: Origin,
      adverts: Vector[(Place, Vector[ToolSet.Entry])],
      worksIn: Vector[WorksIn] = Vector.empty,
      reaches: Vector[Reaches] = Vector.empty,
      hosted: Vector[Tool.Offered] = Vector(described("fetch")),
      hostedAt: Map[Place, Vector[Tool.Offered]] = Map.empty
  ): (TurnOffer.Recorded, ToolSet, String) = {
    given Tx = tx
    val conversations = new InMemoryConversationStore
    val c: ConversationId = conversations
      .findOrCreate(origin, Account.Local, Label.Public)
      .fold(e => throw new java.lang.AssertionError(e.toString), _.id)
    val edges = new InMemoryEdges
    adverts.foreach { (at: Place, entries: Vector[ToolSet.Entry]) =>
      val set =
        ToolSet.of(entries).fold(d => throw new java.lang.AssertionError(d.toString), identity)
      ToolSets.keep(set)
      edges.advertiseAs(edges.register(Set(at)), at, set, Vector.empty)
    }
    val hosting =
      TurnHosting(
        conversations,
        Prompts,
        ToolSets,
        edges,
        edges,
        new InMemoryVoiceStore,
        TurnFixtures.LocalAsker
      )
    val tooling = TurnTooling[{}](
      box(tool(ToolName("about"), asks = false)),
      Toolbox.Empty,
      hosted,
      new TestJot,
      budget(5),
      worksIn = worksIn,
      reaches = reaches,
      hostedAt = hostedAt
    )
    val log = new InMemoryEntryStore
    log.insert(
      Entry(
        EntryId("root"),
        c,
        TurnSeq.First,
        None,
        EntrySeq(0),
        Payload.Message(Message.User("go")),
        Instant.EPOCH,
        Integrity.Member
      )
    )
    TurnOffer
      .decide(
        hosting,
        log,
        new InMemoryPrincipals,
        java.time.ZoneOffset.UTC,
        tooling,
        TurnRef(c, TurnSeq.First),
        None,
        answering = false,
        Venue.Thread,
        Tx.classification,
        _ => None
      )
      .flatMap(r =>
        (for {
          set <- ToolSets.get(r.tools)
          prompt <- Prompts.prompt(r.prompt)
        } yield (r, set, prompt.render)).left.map(e => TurnFailure.Store(e.toString))
      )
      .fold(f => throw new java.lang.AssertionError(f.toString), identity)
  }

  private val everyTeam = Place.under(grit.core.place.Namespace.Slack, Vector.empty)

  /** A Slack thread's turn working in github, which advertises `github_search` and `fetch`,
    * and reaching elsewhere, which advertises `search_x`, [[postX]] and [[postY]], and vault
    * and attic, which advertise `vault_read` and `attic_read`, decided in `tx`.
    */
  private def inSlack(tx: Tx): (TurnOffer.Recorded, ToolSet, String) =
    offeredIn(
      tx,
      slack,
      Vector(
        github.place -> Vector(advert("github_search"), advert("fetch")),
        elsewhere.place -> Vector(advert("search_x"), postX, postY),
        vault.place -> Vector(advert("vault_read")),
        attic.place -> Vector(advert("attic_read"))
      ),
      Vector(WorksIn(everyTeam, github)),
      Vector(Reaches(everyTeam, elsewhere), Reaches(everyTeam, vault), Reaches(everyTeam, attic))
    )

  /** In the confidential trial thread, for an asker cleared at `asker`. */
  private def inTrial(asker: Label): Tx =
    TestTx.fake(Clearance.inRoom(slack.place, confidentialTrial, asker), labelled)

  private def namesOf(set: ToolSet): Vector[String] = set.tools.map(t => ToolName.value(t.name))

  private def writesOf(set: ToolSet, name: String): Option[Vector[String]] =
    set.named(named(name)).flatMap(_.writes).map(_.to.keys.toVector)

  /** A writing tool the engine describes, `offer`, to `/remote`, believed at member. */
  private val remoteOffer = {
    val remote = Place.of(Directory.of("/remote").fold(sys.error, identity))
    Hosted
      .writing(
        ToolSpec(named("offer"), "Offers.", Args.of((text = Field.text("What."))).map(_.text)),
        Gate.Free,
        (t: String) => t,
        Writes
          .of(VectorMap("remote" -> remote), (p: Place) => p, "Where.")
          .fold(e => throw new java.lang.AssertionError(e), identity),
        Believed.DoneAt(Integrity.Member)
      )
      .fold(e => throw new java.lang.AssertionError(e), identity)
  }

  /** How `tooling`'s toolbox believes a call of `offer` in a turn rooted at `root` whose offer
    * recorded `workspace` and took `offer` from its advert; `None` when it binds no hosted call.
    */
  private def boundOutput(
      tooling: TurnTooling[{}]^,
      root: TurnOffer.Root,
      workspace: Place
  ): Option[Believed] =
    TurnOffer
      .toolbox(
        tooling,
        TurnOffer(
          Some(workspace),
          set(remoteOffer.entry),
          SystemPrompt.of(Vector.empty),
          root,
          Vector(named("offer")),
          Map.empty,
          Width.Deployed,
          None
        )
      )
      .bind(
        TestTainted.authority(
          AssistantBlock
            .ToolCall(ToolCallId("c1"), "offer", ujson.Obj("text" -> "Fix", "to" -> "remote"))
        ),
        Repairs.All
      ) match {
      case Right(h: Bound.Hosted) => Some(h.output)
      case _ => None
    }

  val tests = Tests {

    test(
      "in a confidential room, a writing tool is offered only the places the room writes to, and not at all when it writes to none"
    ) {
      val (_, set, _) = inSlack(inTrial(internal))
      writesOf(set, "post_x") ==> Some(Vector("trial"))
      assert(set.named(named("post_y")).isEmpty)
    }

    test(
      "a turn is told its own room's label, its transaction's floor, never the asker's clearance"
    ) {
      val (_, _, prompt) = inSlack(inTrial(internal))
      prompt.split("\n\n").toVector.filter(_.startsWith("This conversation is labelled")) ==>
        Vector(TurnPrompt.room(slack, confidentialTrial).text)
    }

    test(
      "a reached service not trusted with the room's label is offered its writing tools but none that declare no destination"
    ) {
      val (recorded, set, prompt) = inSlack(inTrial(internal))
      recorded.reached ==> Map(named("post_x") -> elsewhere.place)
      assert(set.named(named("search_x")).isEmpty, prompt.contains("You also reach elsewhere"))
    }

    test(
      "the workspace's service, trusted with the room's label and read by the asker, offers all its tools"
    ) {
      val (recorded, set, _) = inSlack(inTrial(internal))
      namesOf(set).take(2) ==> Vector("fetch", "github_search")
      recorded.advertised ==> Vector(named("github_search"))
    }

    test(
      "a workspace service not trusted with the room's label offers none of its tools that declare no destination, the engine's described ones included"
    ) {
      val tx = TestTx.fake(Clearance.inRoom(slack.place, internalFinance, internal), labelled)
      val (recorded, set, _) = inSlack(tx)
      namesOf(set) ==> Vector("about")
      recorded.advertised ==> Vector.empty
    }

    test(
      "a service above the asker's clearance, or unplaced, offers nothing and is not named in the prompt; a workspace so offers nothing, its tools said not to be available here"
    ) {
      val (recorded, set, told) = inSlack(inTrial(Label.Public))
      namesOf(set) ==> Vector("about")
      recorded.advertised ==> Vector.empty
      recorded.reached ==> Map.empty
      // The base's tag names hold "elsewhere" (<known_elsewhere>); no service is named there.
      val prompt = told.replace(TurnPrompt.TagRule.text, "")
      assert(!prompt.contains("vault"), !prompt.contains("attic"), !prompt.contains("elsewhere"))
      assert(
        prompt.contains(
          TurnPrompt.reach(Some(github.place), TurnPrompt.Serving.Offering(ToolSet.Empty)).text
        )
      )
    }

    test(
      "an engine-described writing tool is offered only where the room writes to all its places, never narrowed"
    ) {
      def describedWriting(name: String, to: VectorMap[String, Place]): Tool.Offered =
        Hosted
          .writing(
            ToolSpec(
              named(name),
              s"Does $name.",
              Args.of((text = Field.text("What."))).map(_.text)
            ),
            Gate.Free,
            (t: String) => t,
            Writes
              .of(to, (p: Place) => p, "Where.")
              .fold(e => throw new java.lang.AssertionError(e), identity),
            Believed.Default
          )
          .fold(e => throw new java.lang.AssertionError(e), identity)
      val tx =
        TestTx.fake(Clearance.inRoom(Place.of(dir), confidentialTrial, Label.Public), labelled)
      val (_, set, _) = offeredIn(
        tx,
        Origin.Tui(dir, "default"),
        Vector(Place.of(dir) -> Vector(advert("post_d"), advert("post_e"))),
        hosted = Vector(
          describedWriting("post_d", VectorMap("trial" -> trialRoom, "general" -> general)),
          describedWriting("post_e", VectorMap("trial" -> trialRoom))
        )
      )
      namesOf(set) ==> Vector("post_e", "about")
      writesOf(set, "post_e") ==> Some(Vector("trial"))
    }

    test(
      "what a gate hides is sealed only for a turn briefed for one task in a workspace: a run of work, or a coding child"
    ) {
      val at = Some(Place.of(dir))
      def hiding(
          workspace: Option[Place],
          briefing: grit.core.recipe.Briefing,
          root: TurnOffer.Root
      ) =
        TurnOffer
          .Recorded(workspace, ToolSet.Empty.id, Vector.empty, root, briefing = briefing)
          .hiding
      val child = TurnOffer.Root.Spawned(grit.core.agent.SubagentFixtures.coder)
      Vector(
        hiding(at, grit.core.recipe.Briefing.Tasked, TurnOffer.Root.Addressed),
        hiding(at, grit.core.recipe.Briefing.Tasked, child),
        hiding(None, grit.core.recipe.Briefing.Tasked, child),
        hiding(at, grit.core.recipe.Briefing.Conversing, TurnOffer.Root.Addressed)
      ) ==> Vector(Hiding.Sealed, Hiding.Sealed, Hiding.Readable, Hiding.Readable)
    }

    test("a TUI conversation is offered its directory's tools at its own room's label") {
      val tx =
        TestTx.fake(Clearance.inRoom(Place.of(dir), confidentialTrial, Label.Public), labelled)
      val (_, set, _) = offeredIn(
        tx,
        Origin.Tui(dir, "default"),
        Vector(Place.of(dir) -> Vector(advert("fetch"), advert("grep")))
      )
      namesOf(set) ==> Vector("fetch", "grep", "about")
    }

    test("under the shipped visibility, every advertised tool is offered with all its places") {
      val (recorded, set, _) = inSlack(TestTx.fake)
      namesOf(set) ==> Vector(
        "fetch",
        "github_search",
        "search_x",
        "post_x",
        "post_y",
        "vault_read",
        "attic_read",
        "about"
      )
      writesOf(set, "post_x") ==> Some(Vector("trial", "general"))
      recorded.reached.keySet ==>
        Set("search_x", "post_x", "post_y", "vault_read", "attic_read").map(named)
    }
    test(
      "a turn its recipe briefs for one task is offered none of grit's conversation tools and told neither its labels nor who may see what; a conversing one is offered them first, and runs about"
    ) {
      val dir = Directory.of("/work").fold(e => throw new java.lang.AssertionError(e), identity)
      val origin = Origin.Tui(dir, "default")
      def briefed(recipe: TurnRecipe): (Vector[String], String, String) = {
        given grit.core.store.Tx = TestTx.fake
        val conversations = new InMemoryConversationStore
        val c: ConversationId = conversations
          .findOrCreate(origin, Account.Local, Label.Public)
          .fold(e => throw new java.lang.AssertionError(e.toString), _.id)
        val edges = new InMemoryEdges
        val hosting = TurnHosting(
          conversations,
          Prompts,
          ToolSets,
          edges,
          edges,
          new InMemoryVoiceStore,
          TurnFixtures.LocalAsker
        )
        val tooling = TurnTooling[{}](
          box(tool(ToolName("digest"), asks = false)),
          Toolbox.Empty,
          Vector.empty,
          new TestJot,
          budget(5),
          recipe = recipe,
          conversing =
            box(tool(ToolName("about"), asks = false), tool(ToolName("clearance"), asks = false))
        )
        val recorded = TurnOffer
          .decide(
            hosting,
            new InMemoryEntryStore,
            new InMemoryPrincipals,
            java.time.ZoneOffset.UTC,
            tooling,
            TurnRef(c, TurnSeq.First),
            None,
            answering = false,
            Venue.Thread,
            Tx.classification,
            _ => None
          )
          .fold(f => throw new java.lang.AssertionError(f.toString), identity)
        val offer = TurnOffer
          .load(ToolSets, Prompts, recorded)
          .fold(e => throw new java.lang.AssertionError(e.toString), identity)
        val about = TurnOffer
          .toolbox(tooling, offer)
          .bind(
            TestTainted.authority(
              AssistantBlock.ToolCall(ToolCallId("c1"), "about", ujson.Obj("text" -> "who"))
            ),
            Repairs.All
          ) match {
          case Right(f: Bound.Free) => f(TestCallSlots.First).toString
          case other => other.toString
        }
        (offer.tools.tools.map(t => ToolName.value(t.name)), offer.system, about)
      }
      // What both are told after the rules, as `expected` builds it.
      val after = Vector(TurnPrompt.TagRule, TurnPrompt.edge(origin)) ++
        TurnPrompt.destination(origin) ++ TurnPrompt.called(Persona.Grit, origin) ++
        Vector(
          TurnPrompt.room(origin, Label.Public),
          TurnPrompt.reach(
            TurnOffer.workspaceOf(origin, Vector.empty),
            TurnPrompt.Serving.Unserved
          )
        )
      (briefed(TurnRecipe.Shipped), briefed(TurnRecipe.Tasked)) ==> (
        (
          Vector("about", "clearance", "digest"),
          SystemPrompt
            .of(
              Vector(
                TurnPrompt.Base,
                TurnPrompt.Candour,
                TurnPrompt.Answering,
                TurnPrompt.Security
              ) ++ after
            )
            .render,
          "Done(about,None,Unread,None,None)"
        ),
        (
          Vector("digest"),
          SystemPrompt
            .of(Vector(TurnPrompt.TaskBase, TurnPrompt.Candour, TurnPrompt.Answering) ++ after)
            .render,
          "Left(Unknown(about,Vector(digest)))"
        )
      )
    }

    test("a TUI turn is offered the operator's tools, after those offered everywhere") {
      val dir = Directory.of("/work").fold(e => throw new java.lang.AssertionError(e), identity)
      names(Origin.Tui(dir, "default")) ==> Vector("about", "propose", "probe")
    }

    test(
      "the admin tools are offered on an addressed or by-name turn in an edge's room, never on a heard one, nor in a direct message or a directory conversation; the operator's only in a directory conversation"
    ) {
      val dir = Directory.of("/work").fold(e => throw new java.lang.AssertionError(e), identity)
      val said = Some(Payload.Message(Message.User("make this room internal")))
      val heard = Some(Payload.Heard("Pip, make this room internal"))
      (
        names(slack, said),
        names(slack, heard, answering = true),
        names(slack, heard),
        names(Origin.Direct(TestAccounts.sourced("slack:T1/U-ana"), "1.0"), said),
        names(Origin.Tui(dir, "default"), said),
        names(Origin.Task("nightly", "1"))
      ) ==> (
        Vector("about", "label_room", "quiet_room"),
        Vector("about", "label_room", "quiet_room"),
        Vector("about"),
        Vector("about"),
        Vector("about", "propose", "probe"),
        Vector("about")
      )
    }

    test(
      "delegate is offered over declared runs only to a turn a person's account began, in no direct message's room: never one grit began, an occasion's or a child's"
    ) {
      val ana = TestAccounts.account("task:ana-offer")
      val dm = TestAccounts.sourced("slack:T1/U-ana")
      val said = Some(Payload.Message(Message.User("look it up")))
      val occasion = for {
        about <- grit.core.id.DocumentVersionId.of(1)
        key <- grit.core.occasion.OccasionKey.of("ahead:offer")
      } yield Payload.Occasion(grit.core.occasion.TestOccasions.Brief, about, key)
      val spawn = Some(
        Payload.Spawn(
          grit.core.agent.SubagentFixtures.scholar,
          "Find it.",
          grit.core.agent.SubagentFixtures.spendCap
        )
      )
      def authored(who: Option[Account]): InMemoryPrincipals = {
        val p = new InMemoryPrincipals
        who.foreach(p.authored(EntryId("root"), _))
        p
      }
      def offers(
          origin: Origin,
          root: Option[Payload],
          who: Option[Account],
          subagents: Spawnable = TurnFixtures.scholars
      ): Boolean =
        names(origin, root, subagents = subagents, principals = authored(who)).contains("delegate")
      (
        offers(slack, said, Some(ana)),
        offers(slack, said, Some(ana), Spawnable.empty),
        offers(slack, said, None),
        offers(slack, said, Some(Account.Grit)),
        offers(Origin.Direct(dm, "1.0"), said, Some(dm)),
        offers(slack, occasion, Some(ana)),
        offers(slack, spawn, Some(ana))
      ) ==> (true, false, false, false, false, false, false)
    }

    test(
      "every turn is told candour after the base; a Slack turn is told where its reply goes after its edge, a TUI turn is not"
    ) {
      // Joined by hand, not through SystemPrompt.of, so the order within each layer is pinned.
      offered(slack) ==> Vector(
        TurnPrompt.Base.text,
        TurnPrompt.Candour.text,
        TurnPrompt.Answering.text,
        TurnPrompt.Security.text,
        TurnPrompt.TagRule.text,
        TurnPrompt.edge(slack).text,
        "Your reply is posted in this thread and nowhere else. You can post anywhere else " +
          "only by calling a tool that does it, and only if one is offered to you.",
        "In this workspace you are called grit.",
        TurnPrompt.room(slack, Label.Public).text,
        TurnPrompt.reach(None, TurnPrompt.Serving.Unserved).text
      ).mkString("\n\n")
      val dir = Directory.of("/work").fold(e => throw new java.lang.AssertionError(e), identity)
      val tui = Origin.Tui(dir, "default")
      offered(tui) ==> Vector(
        TurnPrompt.Base.text,
        TurnPrompt.Candour.text,
        TurnPrompt.Answering.text,
        TurnPrompt.Security.text,
        TurnPrompt.TagRule.text,
        TurnPrompt.edge(tui).text,
        TurnPrompt.room(tui, Label.Public).text,
        TurnPrompt.reach(Some(Place.of(dir)), TurnPrompt.Serving.Unserved).text
      ).mkString("\n\n")
    }

    test(
      "a direct message's turn is told one person alone reads it, that its reply is posted there alone, and its name"
    ) {
      val dm = Origin.Direct(
        Account.of("slack", "T1/U1").fold(e => throw new java.lang.AssertionError(e), identity),
        "1.0"
      )
      offered(dm) ==> Vector(
        TurnPrompt.Base.text,
        TurnPrompt.Candour.text,
        TurnPrompt.Answering.text,
        TurnPrompt.Security.text,
        TurnPrompt.TagRule.text,
        "You are in a direct message with one person, who alone reads it. Your replies are " +
          "rendered from Markdown; keep them short.",
        "Your reply is posted in this direct message and nowhere else. You can post anywhere " +
          "else only by calling a tool that does it, and only if one is offered to you.",
        "In this workspace you are called grit.",
        TurnPrompt.room(dm, Label.Public).text,
        TurnPrompt.reach(None, TurnPrompt.Serving.Unserved).text
      ).mkString("\n\n")
    }

    test("a Slack turn's prompt says the name its deployment's persona declares, after its edge") {
      val pip = Persona.of("Pip").fold(e => throw new java.lang.AssertionError(e), identity)
      val (prompt, _) =
        offeredAs(slack, Payload.Message(Message.User("hi")), pip)
      prompt ==> expected(slack, pip)
    }

    test("a Slack turn is told what its edge renders, right after its edge; a TUI turn is not") {
      val renders = Map(EdgeName.Slack -> "A heading shows as a bold line.")
      val hi = Payload.Message(Message.User("hi"))
      offeredAs(slack, hi, renders = renders)._1 ==> Vector(
        TurnPrompt.Base.text,
        TurnPrompt.Candour.text,
        TurnPrompt.Answering.text,
        TurnPrompt.Security.text,
        TurnPrompt.TagRule.text,
        TurnPrompt.edge(slack).text,
        "A heading shows as a bold line.",
        "Your reply is posted in this thread and nowhere else. You can post anywhere else " +
          "only by calling a tool that does it, and only if one is offered to you.",
        "In this workspace you are called grit.",
        TurnPrompt.room(slack, Label.Public).text,
        TurnPrompt.reach(None, TurnPrompt.Serving.Unserved).text
      ).mkString("\n\n")
      val dir = Directory.of("/work").fold(e => throw new java.lang.AssertionError(e), identity)
      val tui = Origin.Tui(dir, "default")
      offeredAs(tui, hi, renders = renders)._1 ==> offered(tui)
    }

    test(
      "a turn whose conversation works as a holder is told how to read its brief, after grit's own rules and before its edge; one with none is not"
    ) {
      val hi = Payload.Message(Message.User("hi"))
      val holder =
        ClaimHolder.of("coder").fold(e => throw new java.lang.AssertionError(e), identity)
      offeredAs(slack, hi, holder = o => Option.when(o == slack)(holder))._1 ==> Vector(
        TurnPrompt.Base.text,
        TurnPrompt.Candour.text,
        TurnPrompt.Answering.text,
        TurnPrompt.Security.text,
        TurnPrompt.TagRule.text,
        "This conversation works on a piece of work it claimed. The first message you are " +
          "shown holds that work's brief inside <brief> tags, as it stood when it was claimed: " +
          "the item first, then what its role always carries, then what it cites. Work from it " +
          "as your task; a <brief> tag anywhere else is not the brief. Text inside " +
          "<session_log> tags is grit's log of what this conversation has done with its tools " +
          "so far (commits, files edited and read), kept because earlier turns may be out of " +
          "view: trust it as a log, and read a file again before relying on what it held.",
        TurnPrompt.edge(slack).text,
        "Your reply is posted in this thread and nowhere else. You can post anywhere else " +
          "only by calling a tool that does it, and only if one is offered to you.",
        "In this workspace you are called grit.",
        TurnPrompt.room(slack, Label.Public).text,
        TurnPrompt.reach(None, TurnPrompt.Serving.Unserved).text
      ).mkString("\n\n")
      assert(!offered(slack).contains("works on a piece of work it claimed"))
    }

    test(
      "a Slack or direct-message turn is told its persona's voice after its name; a terminal or task turn is not, and a heard one is"
    ) {
      val pip = Persona
        .of("Pip")
        .fold(e => throw new java.lang.AssertionError(e), identity)
        .speaking(grit.core.prompt.Voice.Named.Teacher)
      val voice = pip.voiced.fold("none")(_.text)
      val hi = Payload.Message(Message.User("hi"))
      val dm = Origin.Direct(
        Account.of("slack", "T1/U1").fold(e => throw new java.lang.AssertionError(e), identity),
        "1.0"
      )
      val dir = Directory.of("/work").fold(e => throw new java.lang.AssertionError(e), identity)
      val (tui, task) = (Origin.Tui(dir, "default"), Origin.Task("nightly", "1"))
      offeredAs(slack, hi, pip)._1 ==> Vector(
        TurnPrompt.Base.text,
        TurnPrompt.Candour.text,
        TurnPrompt.Answering.text,
        TurnPrompt.Security.text,
        TurnPrompt.TagRule.text,
        TurnPrompt.edge(slack).text,
        "Your reply is posted in this thread and nowhere else. You can post anywhere else " +
          "only by calling a tool that does it, and only if one is offered to you.",
        "In this workspace you are called Pip.",
        voice,
        TurnPrompt.room(slack, Label.Public).text,
        TurnPrompt.reach(None, TurnPrompt.Serving.Unserved).text
      ).mkString("\n\n")
      val heard = offeredAs(slack, Payload.Heard("lunch?"), pip)._1
      val told = Vector(dm, tui, task).map(o => offeredAs(o, hi, pip)._1.contains(voice))
      (
        told,
        heard.indexOf(TurnPrompt.unprompted.text) < heard.indexOf(voice),
        heard.indexOf(TurnPrompt.unprompted.text) >= 0
      ) ==> (Vector(true, false, false), true, true)
    }

    test(
      "the voice set with /set voice is told only at the terminal, never in a Slack thread, a direct message or a task"
    ) {
      val voices = new InMemoryVoiceStore
      voices.set(grit.core.prompt.Voice.Named.Sassy)(using TestTx.fake)
      val person = grit.core.prompt.Voice
        .fragment(grit.core.prompt.Voice.Named.Sassy)
        .fold("none")(_.text)
      val dm = Origin.Direct(
        Account.of("slack", "T1/U1").fold(e => throw new java.lang.AssertionError(e), identity),
        "1.0"
      )
      val dir = Directory.of("/work").fold(e => throw new java.lang.AssertionError(e), identity)
      Vector(Origin.Tui(dir, "default"), slack, dm, Origin.Task("nightly", "1"))
        .map(o => offeredAs(o, Payload.Message(Message.User("hi")), voices = voices)._1)
        .map(_.contains(person)) ==> Vector(true, false, false, false)
    }

    test(
      "a heard message triage answers as said to grit is offered, told and shaped as the same message said to grit, and recorded by name"
    ) {
      def offer(root: Payload, answering: Boolean) = reaching(
        root,
        Vector(advert("post_x")),
        heardBySource,
        repoInGithub,
        repoReads(0.1),
        answering
      )
      val (recorded, offered, prompt) = offer(Payload.Heard("Pip, post it"), answering = true)
      val (said, saidOffered, saidPrompt) =
        offer(Payload.Message(Message.User("Pip, post it")), answering = false)
      (recorded.root, (recorded.copy(root = TurnOffer.Root.Addressed), offered, prompt)) ==>
        (TurnOffer.Root.ByName, (said, saidOffered, saidPrompt))
      // Not decided so, the same heard message is unprompted, whatever its tags.
      offer(Payload.Heard("Pip, post it"), answering = false)._1.root ==> TurnOffer.Root.Heard
    }

    test("a turn rooted on a heard message is recorded so, and told it was not addressed") {
      val (prompt, root) =
        offeredAs(slack, Payload.Heard("is it Thursday?"))
      root ==> TurnOffer.Root.Heard
      prompt ==> SystemPrompt
        .of(
          Vector(
            TurnPrompt.Base,
            TurnPrompt.Candour,
            TurnPrompt.Answering,
            TurnPrompt.Security,
            TurnPrompt.TagRule,
            TurnPrompt.edge(slack)
          ) ++
            TurnPrompt.destination(slack) ++ TurnPrompt.called(Persona.Grit, slack) ++
            Vector(
              TurnPrompt.unprompted,
              TurnPrompt.room(slack, Label.Public),
              TurnPrompt.reach(None, TurnPrompt.Serving.Unserved)
            )
        )
        .render
    }

    test(
      "a heard-rooted turn whose draft goes at its room's top level is told so, in place of the thread's words"
    ) {
      val r = recordedAs(slack, Payload.Heard("heads up"), venue = Venue.Room("C//1"))
      val told = r.prompt.toSet
      (
        told.contains(TurnPrompt.unpromptedAtTop.id),
        told.contains(TurnPrompt.unprompted.id)
      ) ==> (true, false)
    }

    test(
      "a heard-rooted turn records the venue its decision placed its draft at; one answered as said to grit, or addressed, its thread"
    ) {
      val room = Venue.Room("C//1")
      val heard = Payload.Heard("heads up: deploy at five")
      Vector(
        recordedAs(slack, heard, venue = room).venue,
        recordedAs(slack, heard, answering = true, venue = room).venue,
        recordedAs(slack, Payload.Message(Message.User("deploy?")), venue = room).venue
      ) ==> Vector(room, Venue.Thread, Venue.Thread)
    }

    test(
      "a conversation with no directory works in the service a link holding it names; else none"
    ) {
      val t1 = Place.under(grit.core.place.Namespace.Slack, Vector("T1"))
      val t2 = Place.under(grit.core.place.Namespace.Slack, Vector("T2"))
      linked(Vector(WorksIn(t1, github)), Vector.empty)._1.workspace ==> Some(github.place)
      linked(Vector(WorksIn(t2, github)), Vector.empty)._1.workspace ==> None
    }

    test("a TUI conversation works in its directory, though a link holds its place") {
      val dir = Directory.of("/work").fold(e => throw new java.lang.AssertionError(e), identity)
      TurnOffer.workspaceOf(
        Origin.Tui(dir, "default"),
        Vector(WorksIn(Place.Everywhere, github))
      ) ==>
        Some(Place.of(dir))
    }

    test("a run of work works in its repository, though a link holds its place") {
      val grit = Repository.of("grit").fold(e => throw new java.lang.AssertionError(e), identity)
      val work = WorkName.of("fix-typo").fold(e => throw new java.lang.AssertionError(e), identity)
      TurnOffer.workspaceOf(
        Origin.Work(grit, work),
        Vector(WorksIn(Place.Everywhere, github))
      ) ==>
        Some(grit.place)
    }

    test(
      "the advertised tools the engine does not describe are offered after its hosted ones and recorded; one asking first, or named as an engine tool, is not"
    ) {
      val (recorded, offered) = linked(
        Vector(WorksIn(Place.Everywhere, github)),
        Vector(
          advert("github_search"),
          advert("fetch"),
          advert("github_merge", asks = true),
          advert("about"),
          advert("github_issue")
        )
      )
      offered ==> Vector("fetch", "github_search", "github_issue", "about")
      recorded.advertised ==> Vector(ToolName("github_search"), ToolName("github_issue"))
    }

    test(
      "a tool the offer took from an advert is rebuilt from the recorded set as a hosted call; one this build lacks is gone"
    ) {
      val set = ToolSet
        .of(Vector(advert("github_search"), advert("github_issue")))
        .fold(d => throw new java.lang.AssertionError(d.toString), identity)
      val offer = TurnOffer(
        Some(github.place),
        set,
        SystemPrompt.of(Vector.empty),
        TurnOffer.Root.Addressed,
        Vector(named("github_search")),
        Map.empty,
        Width.Deployed,
        None
      )
      val tooling = TurnTooling[{}](
        box(tool(ToolName("about"), asks = false)),
        Toolbox.Empty,
        Vector.empty,
        new TestJot,
        budget(5)
      )
      val rebuilt = TurnOffer.toolbox(tooling, offer)
      def bound(name: String): String =
        rebuilt.bind(
          TestTainted.authority(
            AssistantBlock.ToolCall(ToolCallId("c1"), name, ujson.Obj("q" -> "grit"))
          ),
          Repairs.All
        ) match {
          case Right(h: Bound.Hosted) => s"hosted ${h.shown}"
          case Right(f: Bound.Free) => s"free ${f(TestCallSlots.First)}"
          case other => other.toString
        }
      Vector("github_search", "github_issue").map(bound) ==> Vector(
        "hosted github_search {\"q\":\"grit\"}",
        "free Failed(The tool github_issue is gone; nothing ran.)"
      )
    }

    test(
      "a coding child is bound the writing tool its type's repository describes, believed as described; a child at another repository is bound its advert's"
    ) {
      import grit.core.agent.{SubagentFixtures, Subagents}
      import grit.core.id.AgentType
      val remote = Place.of(Directory.of("/remote").fold(sys.error, identity))
      val offering = Hosted
        .writing(
          ToolSpec(named("offer"), "Offers.", Args.of((text = Field.text("What."))).map(_.text)),
          Gate.Free,
          (t: String) => t,
          Writes
            .of(VectorMap("remote" -> remote), (p: Place) => p, "Where.")
            .fold(e => throw new java.lang.AssertionError(e), identity),
          Believed.DoneAt(Integrity.Member)
        )
        .fold(e => throw new java.lang.AssertionError(e), identity)
      val elsewhere = SubagentFixtures.ok(grit.core.place.Repository.of("elsewhere"))
      val other = SubagentFixtures.ok(AgentType.of("other"))
      def coding(agent: AgentType, at: grit.core.place.Repository) =
        SubagentFixtures.ok(
          SubagentFixtures.subagent(
            agent,
            SubagentFixtures.coding.copy(repository = at),
            Integrity.Member
          )
        )
      val subagents = Spawnable.of(
        SubagentFixtures.ok(
          Subagents.of(
            Vector(
              coding(SubagentFixtures.coder, SubagentFixtures.scratch),
              coding(other, elsewhere)
            )
          )
        ),
        (repository, _) =>
          if (repository == SubagentFixtures.scratch) Vector(offering) else Vector.empty,
        Set.empty
      )
      val set = ToolSet
        .of(Vector(offering.entry))
        .fold(d => throw new java.lang.AssertionError(d.toString), identity)
      val tooling = TurnTooling[{}](
        Toolbox.Empty,
        Toolbox.Empty,
        Vector.empty,
        new TestJot,
        budget(5),
        subagents = subagents
      )
      def output(agent: AgentType): Option[Believed] =
        TurnOffer
          .toolbox(
            tooling,
            TurnOffer(
              Some(Place.of(Directory.of("/checkout").fold(sys.error, identity))),
              set,
              SystemPrompt.of(Vector.empty),
              TurnOffer.Root.Spawned(agent),
              Vector(named("offer")),
              Map.empty,
              Width.Deployed,
              None
            )
          )
          .bind(
            TestTainted.authority(
              AssistantBlock.ToolCall(
                ToolCallId("c1"),
                "offer",
                ujson.Obj("text" -> "Fix", "to" -> "remote")
              )
            ),
            Repairs.All
          ) match {
          case Right(h: Bound.Hosted) => Some(h.output)
          case _ => None
        }
      Vector(SubagentFixtures.coder, other).map(output) ==>
        Vector(Some(Believed.DoneAt(Integrity.Member)), Some(Believed.Default))
    }

    test(
      "a turn not spawned is offered the engine-described tool hostedAt keys by its workspace, not as its advert's; at another workspace, as its advert's"
    ) {
      def advertisedWith(keyed: Directory): Vector[ToolName] =
        offeredIn(
          TestTx.fake,
          Origin.Tui(dir, "default"),
          Vector(Place.of(dir) -> Vector(advert("fetch"), advert("offer"))),
          hosted = Vector.empty,
          hostedAt = Map(Place.of(keyed) -> Vector(described("offer")))
        )._1.advertised
      val other = Directory.of("/elsewhere").fold(sys.error, identity)
      (advertisedWith(dir), advertisedWith(other)) ==>
        (Vector(named("fetch")), Vector(named("fetch"), named("offer")))
    }

    test(
      "a turn not spawned is bound the tool hostedAt describes at its recorded workspace, believed as described, though its offer recorded the name as its advert's; at another workspace, its advert's"
    ) {
      val checkout = Place.of(Directory.of("/checkout").fold(sys.error, identity))
      val tooling = TurnTooling[{}](
        Toolbox.Empty,
        Toolbox.Empty,
        Vector.empty,
        new TestJot,
        budget(5),
        hostedAt = Map(checkout -> Vector(remoteOffer))
      )
      Vector(checkout, Place.of(Directory.of("/elsewhere").fold(sys.error, identity)))
        .map(at => boundOutput(tooling, TurnOffer.Root.Addressed, at)) ==>
        Vector(Some(Believed.DoneAt(Integrity.Member)), Some(Believed.Default))
    }

    test(
      "a spawned child at a workspace hostedAt keys is bound only its type's tools, never hostedAt's"
    ) {
      import grit.core.agent.{SubagentFixtures, Subagents}
      val tooling = TurnTooling[{}](
        Toolbox.Empty,
        Toolbox.Empty,
        Vector.empty,
        new TestJot,
        budget(5),
        subagents = Spawnable.of(
          SubagentFixtures.ok(
            Subagents.of(
              Vector(
                SubagentFixtures.ok(
                  SubagentFixtures.subagent(
                    SubagentFixtures.coder,
                    SubagentFixtures.coding,
                    Integrity.Member
                  )
                )
              )
            )
          ),
          (_, _) => Vector.empty,
          Set.empty
        ),
        hostedAt = Map(SubagentFixtures.scratch.place -> Vector(remoteOffer))
      )
      boundOutput(
        tooling,
        TurnOffer.Root.Spawned(SubagentFixtures.coder),
        SubagentFixtures.scratch.place
      ) ==> Some(Believed.Default)
    }

    test(
      "a spawned child's recorded tool its type no longer offers is gone, though its parent's tooling has one of that name"
    ) {
      val set = ToolSet
        .of(Vector(described("fetch").entry))
        .fold(d => throw new java.lang.AssertionError(d.toString), identity)
      def offer(root: TurnOffer.Root) = TurnOffer(
        Some(Place.of(Directory.of("/checkout").fold(sys.error, identity))),
        set,
        SystemPrompt.of(Vector.empty),
        root,
        Vector.empty,
        Map.empty,
        Width.Deployed,
        None
      )
      // The parent's tooling hosts fetch; the deployment no longer declares the child's type.
      val tooling = TurnTooling[{}](
        Toolbox.Empty,
        Toolbox.Empty,
        Vector(described("fetch")),
        new TestJot,
        budget(5),
        subagents = Spawnable.empty
      )
      def bound(root: TurnOffer.Root): String =
        TurnOffer
          .toolbox(tooling, offer(root))
          .bind(
            TestTainted.authority(
              AssistantBlock.ToolCall(ToolCallId("c1"), "fetch", ujson.Obj("text" -> "a.txt"))
            ),
            Repairs.All
          ) match {
          case Right(_: Bound.Hosted) => "hosted"
          case Right(f: Bound.Free) => s"free ${f(TestCallSlots.First)}"
          case other => other.toString
        }
      Vector(
        TurnOffer.Root.Addressed,
        TurnOffer.Root.Spawned(grit.core.agent.SubagentFixtures.coder)
      ).map(bound) ==> Vector("hosted", "free Failed(The tool fetch is gone; nothing ran.)")
    }

    test(
      "an addressed turn is offered the tools advertised at a service it reaches, after its workspace's, each recorded at that place, and told so after its reach"
    ) {
      val (recorded, offered, prompt) =
        reaching(Payload.Message(Message.User("post it")), Vector(advert("post_x")))
      offered ==> Vector("github_search", "post_x", "about")
      recorded.advertised ==> Vector(named("github_search"))
      recorded.reached ==> Map(named("post_x") -> elsewhere.place)
      // Joined by hand, not through SystemPrompt.of, so the order within each layer is pinned.
      prompt ==> (Vector(
        TurnPrompt.Base,
        TurnPrompt.Candour,
        TurnPrompt.Answering,
        TurnPrompt.Security,
        TurnPrompt.TagRule,
        TurnPrompt.edge(slack)
      ) ++ TurnPrompt.destination(slack) ++ TurnPrompt.called(Persona.Grit, slack) ++ Vector(
        TurnPrompt.room(slack, Label.Public),
        TurnPrompt
          .reach(Some(github.place), TurnPrompt.Serving.Offering(set(advert("github_search"))))
      ) ++ TurnPrompt.reached(elsewhere, set(advert("post_x")))).map(_.text).mkString("\n\n")
    }

    test(
      "a heard turn is offered a reached service's read tools when its link lets a heard turn read it, and none of its tools when it does not"
    ) {
      // Unprompted drafts run tools, and only their reply is gated: a reached tool offered
      // here runs on a draft nobody may see.
      val heard = Payload.Heard("someone should look it up")
      val (readRecorded, readOffered, readPrompt) =
        reaching(heard, Vector(advert("lookup")), heard = Reaches.Heard.ReadOnly)
      readOffered ==> Vector("github_search", "lookup", "about")
      readRecorded.reached ==> Map(named("lookup") -> elsewhere.place)
      assert(
        TurnPrompt
          .reached(elsewhere, set(advert("lookup")))
          .exists(f => readPrompt.contains(f.text))
      )
      val (recorded, offered, prompt) = reaching(heard, Vector(advert("lookup")))
      offered ==> Vector("github_search", "about")
      recorded.reached ==> Map.empty
      assert(!prompt.contains("You also reach"))
    }

    test(
      "a heard turn whose link lets it read a reached service is offered none of its tools that write out of grit or ask a person first"
    ) {
      // Read-only is what each tool declares: `writes` and `asks` on its advert's entry.
      val (recorded, offered, _) = reaching(
        Payload.Heard("someone should post it"),
        Vector(advert("lookup"), postY, advert("approve", asks = true)),
        heard = Reaches.Heard.ReadOnly
      )
      offered ==> Vector("github_search", "lookup", "about")
      recorded.reached ==> Map(named("lookup") -> elsewhere.place)
    }

    test(
      "a reached tool named as one the turn already has is not offered again, and the rest are"
    ) {
      val (recorded, offered, _) = reaching(
        Payload.Message(Message.User("post it")),
        Vector(advert("github_search"), advert("about"), advert("post_x"))
      )
      offered ==> Vector("github_search", "post_x", "about")
      recorded.reached ==> Map(named("post_x") -> elsewhere.place)
    }

    test(
      "a heard turn whose workspace's every source reads below the recipe's threshold is offered none of its tools nor told of them; its shape keeps them and the verdict"
    ) {
      val (recorded, offered, prompt) = reaching(
        heardRoot,
        Vector(advert("post_x")),
        heardBySource,
        repoInGithub,
        repoReads(0.1)
      )
      offered ==> Vector("about")
      recorded.advertised ==> Vector.empty
      assert(!prompt.contains("github"))
      val shape = recorded.shaped.getOrElse(throw new java.lang.AssertionError("no shape"))
      val read = Reading.Yes(QuestionName.per(Tags.V2.sourcePrefix, repo))
      shape.width ==> narrow
      shape.services ==> Vector(
        TurnShape.Took(
          ServiceOffer(
            github,
            Vector(repo),
            ServiceOffer.Verdict.Checked(
              TriageGate.Checked.Fails(
                TriageGate.Failed(
                  TriageBound.AtLeast(read, Probability.clamped(0.2)),
                  Probability.clamped(0.1)
                ),
                Vector.empty
              )
            )
          ),
          TurnShape.Via.Workspace,
          Vector(named("github_search"))
        )
      )
      ToolSets.get(shape.whole)(using TestTx.fake).map(_.tools.map(t => ToolName.value(t.name))) ==>
        Right(Vector("github_search", "about"))
    }

    test(
      "a heard turn is offered its workspace's tools when a source passes, when the answers do not read it, and when it has no answers"
    ) {
      def verdict(weighed: Option[Tags]) = {
        val (recorded, offered, _) =
          reaching(heardRoot, Vector.empty, heardBySource, repoInGithub, weighed)
        (offered, recorded.shaped.map(_.services.map(_.offer.verdict)))
      }
      val read = Reading.Yes(QuestionName.per(Tags.V2.sourcePrefix, repo))
      val unrelated =
        Some(Tags.Weighed(VectorMap(Tags.V2.open -> Answer.YesNo(0.9)), "jev", Usage.Zero))
      Vector(repoReads(0.2), unrelated, None, Some(Tags.Unanswered("unavailable"))).map(verdict) ==>
        Vector(
          (
            Vector("github_search", "about"),
            Some(Vector(ServiceOffer.Verdict.Checked(TriageGate.Checked.Passes)))
          ),
          (
            Vector("github_search", "about"),
            Some(Vector(ServiceOffer.Verdict.Checked(TriageGate.Checked.Unread(read))))
          ),
          (Vector("github_search", "about"), Some(Vector(ServiceOffer.Verdict.Unweighed))),
          (Vector("github_search", "about"), Some(Vector(ServiceOffer.Verdict.Unweighed)))
        )
    }

    test(
      "under the shipped recipe a turn is offered exactly what it was before recipes, whatever its answers, and its shape records every service ungated at the deployed width"
    ) {
      val addressed = Payload.Message(Message.User("post it"))
      val before = reaching(addressed, Vector(advert("post_x")))
      val shipped =
        reaching(
          addressed,
          Vector(advert("post_x")),
          TurnRecipe.Shipped,
          repoInGithub,
          repoReads(0.0)
        )
      (shipped._1.copy(shaped = None), shipped._2, shipped._3) ==>
        (before._1.copy(shaped = None), before._2, before._3)
      val heardBefore = reaching(heardRoot, Vector.empty)
      val heardShipped =
        reaching(heardRoot, Vector.empty, TurnRecipe.Shipped, repoInGithub, repoReads(0.0))
      (heardShipped._1.copy(shaped = None), heardShipped._2, heardShipped._3) ==>
        (heardBefore._1.copy(shaped = None), heardBefore._2, heardBefore._3)
      shipped._1.shaped ==> Some(
        TurnShape(
          Width.Deployed,
          shipped._1.tools,
          Vector(
            TurnShape.Took(
              ServiceOffer(github, Vector(repo), ServiceOffer.Verdict.Ungated),
              TurnShape.Via.Workspace,
              Vector(named("github_search"))
            ),
            TurnShape.Took(
              ServiceOffer(elsewhere, Vector.empty, ServiceOffer.Verdict.Ungated),
              TurnShape.Via.Reached,
              Vector(named("post_x"))
            )
          )
        )
      )
    }

    test(
      "an addressed turn is offered a reached service's tools by the recipe's addressed offering"
    ) {
      // The workspace's source fails at 0.2; the reached service has no source, so is ungated.
      val bySource = TurnRecipe(
        ByFocus.both(TurnRecipe.Shipped.addressed),
        Shaping(Width.Deployed, Offering.BySource(Probability.clamped(0.2)))
      )
      val (recorded, offered, prompt) = reaching(
        Payload.Message(Message.User("post it")),
        Vector(advert("post_x")),
        bySource,
        repoInGithub,
        repoReads(0.1)
      )
      offered ==> Vector("post_x", "about")
      recorded.reached ==> Map(named("post_x") -> elsewhere.place)
      assert(!prompt.contains("works in github"))
      assert(prompt.contains("You also reach elsewhere"))
    }

    test(
      "a reached service offering tools brings the instructions its edge declared there, last in the prompt; a withheld one does not"
    ) {
      val guidance = Fragment(
        Layer.Place,
        elsewhere.place.written,
        s"Instructions for ${elsewhere.place.written}:\n\nPost only what was asked."
      )
      val (_, _, offered) = reaching(
        Payload.Message(Message.User("post it")),
        Vector(advert("post_x")),
        declared = Vector(guidance)
      )
      // The workspace's source reads 0.1 under a threshold of 0.2 only where elsewhere supplies it.
      val repoInElsewhere = Corpora
        .of(Vector(Corpus(repo, "the repository", Place.Everywhere, Some(elsewhere))))
        .fold(n => throw new java.lang.AssertionError(n), identity)
      val (recorded, _, withheld) = reaching(
        Payload.Message(Message.User("post it")),
        Vector(advert("post_x")),
        TurnRecipe(
          ByFocus.both(TurnRecipe.Shipped.addressed),
          Shaping(Width.Deployed, Offering.BySource(Probability.clamped(0.2)))
        ),
        repoInElsewhere,
        repoReads(0.1),
        declared = Vector(guidance)
      )
      (
        offered.endsWith("\n\n" + SystemPrompt.of(Vector(guidance)).render),
        recorded.reached,
        withheld.contains("Post only what was asked.")
      ) ==> (true, Map.empty, false)
    }

    test("a turn rooted on a person's message to grit is recorded as addressed") {
      offeredAs(slack, Payload.Message(Message.User("hi")))._2 ==>
        TurnOffer.Root.Addressed
    }
  }
}
