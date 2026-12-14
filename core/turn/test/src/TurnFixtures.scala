package grit.turn

import java.time.{Instant, ZoneId, ZoneOffset}

import scala.concurrent.duration.FiniteDuration

import grit.assembly.estimate.CharEstimate
import grit.assembly.linear.LinearAssembler
import grit.core.classify.Classifier
import grit.core.classify.{Answer, Answers, ClassifierError, Question}
import grit.core.clock.{Clock, Fresh}
import grit.core.context.{
  AssemblyError,
  AssemblyNote,
  AssemblyRequest,
  ContextAssembler,
  JudgeText,
  Prepared,
  Projection,
  Results,
  Retrieved,
  Window
}
import grit.core.document.{DocumentStore, InMemoryDocuments}
import grit.core.durable.{Durable, InMemoryDurable}
import grit.core.edge.InMemoryDeliveries
import grit.core.edge.{InMemoryEdges, Registration, ToolRequest}
import grit.core.files.{InMemoryPieces, PieceStore}
import grit.core.host.{Clipped, HostError, Lines, RelPath, Workspace}
import grit.core.id.{
  AgentType,
  CallSlot,
  ConversationId,
  EntryId,
  PrincipalId,
  SourceId,
  ToolCallId,
  TurnRef,
  WorkflowId
}
import grit.core.id.{EntrySeq, PeriodSeq, SessionId, TurnSeq}
import grit.core.identity.{Account, Principal, TestAccounts}
import grit.core.inbox.{
  ForwardingSpawnInbox,
  InMemoryInbox,
  InboxError,
  NextTurn,
  SpawnInbox,
  TurnEnding
}
import grit.core.message.{AssistantBlock, Message, SpendCap, StopReason, Tokens, Usage}
import grit.core.model.{Assignment, Catalog, ModelId, ModelRef, Pinned, Policy}
import grit.core.period.{CloseReason, Probability, TestClosings}
import grit.core.persona.Persona
import grit.core.place.{Directory, Place, Reaches, WorksIn}
import grit.core.prompt.{Fragment, SystemPrompt, Voice}
import grit.core.provider.{Delta, ModelRequest, Models, Provider, ProviderError}
import grit.core.session.{Event, Session, Sessions}
import grit.core.speech.{Decision, Heard, InMemorySpeechStore, Limits, Reach, ReplyTo, Venue}
import grit.core.spend.DailyCap
import grit.core.stitch.{InMemoryStitchStore, Tuning}
import grit.core.store.{
  Askers,
  Db,
  Entry,
  EntryStore,
  InMemoryConversationStore,
  InMemoryEntryStore,
  InMemoryModelProfileStore,
  InMemoryPeriodStore,
  InMemoryPrincipals,
  InMemoryPromptStore,
  InMemoryToolSets,
  InMemoryUsageLedger,
  InMemoryVoiceStore,
  Jot,
  ModelProfileStore,
  Origin,
  Payload,
  PeriodStore,
  Principals,
  StoreError,
  TestJot,
  Tx,
  UsageLedger,
  VoiceStore,
  WentOn
}
import grit.core.tool.{
  Args,
  Believed,
  Field,
  Gate,
  Hosted,
  Outcome,
  Retry,
  Tool,
  ToolName,
  ToolSet,
  ToolSpec,
  Toolbox
}
import grit.core.triage.{Cues, Kind, Tags}
import grit.core.visibility.Integrity
import grit.core.visibility.{
  Cleared,
  Compartment,
  Compartments,
  Label,
  Labelled,
  Labeller,
  Room,
  Subject,
  TestLabels,
  Visibility
}
import grit.dbos.sql.TestTx
import grit.models.StubProvider

/** The turn's test world: the stub provider, the linear assembler, and core's in-memory
  * store and durability fakes. Shared by the turn tests, the replay gate and the recorder.
  */
object TurnFixtures {

  val conversation = ConversationId("c1")

  /** The directory the fixture conversation is a TUI session in. */
  val checkout: Directory =
    Directory.of("/checkout").fold(e => throw new java.lang.AssertionError(e), identity)

  /** The fixture conversation's origin: its id is `c1` in a fresh [[hosting]]. */
  val origin: Origin = Origin.Tui(checkout, "test")

  /** The compartments [[labelling]] declares. */
  val trial: Compartment = TestLabels.compartment("trial")
  val finance: Compartment = TestLabels.compartment("finance")

  /** A deployment's visibility declaring [[trial]] and [[finance]]: each of `places` labelled
    * as given, any other place unplaced, and each party cleared as `clearances` says.
    */
  def labelling(
      places: Vector[(Place, Label)],
      clearances: Vector[Cleared] = Vector.empty
  ): Visibility = {
    val rooms: Labeller[Room] = new Labeller[Room] {
      def label(item: Room): Labelled =
        places
          .collectFirst { case (p, l) if p == item.place => Labelled.Mapped(l) }
          .getOrElse(Labelled.Unmapped(Label.Public))
      def requires: Vector[Compartment] = Vector(trial, finance)
    }
    (for {
      compartments <- Compartments.of(Vector(trial, finance)).left.map(_.toString)
      v <- Visibility
        .of(compartments, rooms, Vector.empty, Vector.empty, clearances)
        .left
        .map(_.toString)
    } yield v).fold(e => throw new java.lang.AssertionError(e), identity)
  }

  /** What a fixture turn is offered when no edge serves its directory: its conversations,
    * the fixture one created first, at `at`, and in-memory prompts, tool sets, `edges` and
    * `voices` (none set: the default).
    */
  def hosting(
      edges: InMemoryEdges = new InMemoryEdges,
      voices: VoiceStore = new InMemoryVoiceStore,
      at: Origin = origin
  ): TurnHosting = {
    val conversations = new InMemoryConversationStore
    conversations.findOrCreate(at, Account.Local, Label.Public)(using TestTx.fake)
    TurnHosting(conversations, Prompts, ToolSets, edges, edges, voices, LocalAsker)
  }

  /** A fixture turn's env: [[TurnEnv]] with its moves' records drawn from `records`, `hosting`
    * and `routing`, so a move's ledger row lands in the turn's ledger and is admitted against
    * its routing's spend; no schedule or savepoint of theirs is ever read by the turn's moves.
    * A child's ring goes to `spawns`, by default an inbox that knows no conversation.
    */
  def turnEnv(
      records: TurnRecords,
      hosting: TurnHosting,
      assembler: ContextAssembler,
      classifier: grit.core.classify.ClearedClassifier^,
      models: Models^,
      db: Db^,
      clock: Clock^,
      fresh: Fresh^,
      speech: TurnSpeech,
      stitching: TurnStitching^,
      weighing: TurnWeighing^,
      routing: TurnRouting^,
      spawns: grit.core.inbox.SpawnInbox^ = grit.core.inbox.InMemoryInbox.fresh()
  ): TurnEnv^{classifier, models, db, clock, fresh, stitching, weighing, routing, spawns} =
    TurnEnv(
      records,
      hosting,
      grit.act.moves.MoveRecords(
        records.ledger,
        routing.spending,
        hosting.requests,
        hosting.edges,
        hosting.toolSets,
        new grit.core.job.InMemorySchedules(),
        hosting.askers,
        records.estimator,
        new InMemoryDocuments().savepoints
      ),
      assembler,
      classifier,
      models,
      db,
      clock,
      fresh,
      speech,
      stitching,
      weighing,
      routing,
      spawns
    )

  /** Askers that resolve every turn to `asker`. */
  def askedBy(asker: Option[Principal]): Askers = new Askers {
    def of(turn: TurnRef)(using Tx^): Either[StoreError, Option[Principal]] = Right(asker)
  }

  /** Askers answering each read with the next of `reads`, then failing every read after with
    * a database error, "down".
    */
  def readsAskers(reads: Vector[Either[StoreError, Option[Principal]]]): Askers = new Askers {
    // Replaced whole by `of`, which the turn under test calls on the test's one thread.
    @caps.unsafe.untrackedCaptures
    private var left = reads
    def of(turn: TurnRef)(using Tx^): Either[StoreError, Option[Principal]] = {
      val next = left.headOption.getOrElse(Left(StoreError.DatabaseError("down")))
      left = left.drop(1)
      next
    }
  }

  /** The fixture's asker for every turn: the local person, as a terminal session's turns are
    * asked.
    */
  val LocalAsker: Askers = askedBy(Some(Principal.Person(PrincipalId.Local, Set.empty)))

  /** A search that finds nothing: what a turn whose conversation is never stitched reads. */
  object NoSearch extends grit.core.store.EntrySearch {
    def search(
        conversation: ConversationId,
        from: TurnSeq,
        before: TurnSeq,
        query: String,
        limit: Int
    )(using Tx^): Either[StoreError, Vector[grit.core.store.EntrySearch.Hit]] = Right(Vector.empty)
    def nearby(open: Vector[grit.core.store.OpenPeriod], query: String, limit: Int)(using
        Tx^
    ): Either[StoreError, Vector[grit.core.store.EntrySearch.Hit]] = Right(Vector.empty)
    def closings(conversations: Vector[ConversationId], query: String, limit: Int)(using
        Tx^
    ): Either[StoreError, Vector[grit.core.store.EntrySearch.Hit]] = Right(Vector.empty)
    def room(
        room: grit.core.place.Place,
        from: Instant,
        until: Instant,
        query: String,
        limit: Int
    )(using Tx^): Either[StoreError, Vector[grit.core.store.EntrySearch.Hit]] = Right(Vector.empty)
  }

  /** Stitching over stores of its own: what a fixture turn at [[origin]], a TUI session, which
    * is never stitched, is given. Its placement wait reads stores of its own too, which hold no
    * opening.
    */
  def unstitched(): TurnStitching^ =
    TurnStitching(
      new grit.core.stitch.InMemoryStitchStore(new InMemoryEntryStore, _ => origin),
      NoSearch,
      grit.core.stitch.Tuning.Default,
      grit.act.phase.Placing
        .Env(
          new InMemoryEntryStore,
          new InMemoryConversationStore,
          FakeDb,
          new Unplaced,
          new NoWait
        )
    )

  /** No triage kept: every heard root is weighed as unanswered; a message said to grit, when
    * asked about, is not weighed.
    */
  def noTriage(): TurnWeighing^ =
    TurnWeighing(
      new grit.core.triage.InMemoryTriageStore(new InMemoryEntryStore, NoPeriods),
      new Weighs(Left(grit.core.triage.Weighing.Unweighed.Unavailable))
    )

  /** Routing that finds the task questions unanswered, under no cap: every turn at ample
    * headroom, and one whose pins span grades routed as if asked nothing; the deployment's
    * zone `zone`.
    */
  def noRouting(zone: ZoneId = ZoneOffset.UTC): TurnRouting^ =
    routing(new Tasks(Left(grit.core.triage.Weighing.Unweighed.Unavailable)), zone = zone)

  /** Routing asking `tasks`, its headroom read from `spending` under `cap`, the deployment's
    * zone `zone`.
    */
  def routing(
      tasks: grit.core.allot.Tasking^,
      spending: grit.core.spend.Spending = new InMemoryUsageLedger,
      cap: Option[grit.core.spend.DailyCap] = None,
      zone: ZoneId = ZoneOffset.UTC
  ): TurnRouting^ =
    TurnRouting(
      tasks,
      grit.core.spend.Budget(zone, cap),
      spending,
      grit.core.allot.EffortRouting.Routed
    )

  /** A [[grit.core.allot.Tasking]] that answers every root with `outcome`, as lifecycle's
    * `Mentions` answers one it asked or could not, counting each call in `calls`.
    */
  final class Tasks(
      outcome: Either[grit.core.triage.Weighing.Unweighed, grit.core.allot.Tasking.Asked],
      calls: Calls = new Calls
  ) extends grit.core.allot.Tasking {
    def task(
        turn: TurnRef
    ): Either[grit.core.triage.Weighing.Unweighed, grit.core.allot.Tasking.Asked] = {
      calls.n += 1
      outcome
    }
  }

  /** How many times a [[Weighs]] was asked. */
  final class Calls {
    // Read only by the test that owns it.
    @caps.unsafe.untrackedCaptures
    var n = 0
  }

  /** A [[grit.core.triage.Weighing]] that answers every message with `outcome`, as
    * lifecycle's `Mentions` answers one it asked about or could not, counting each call in
    * `calls`.
    */
  final class Weighs(
      outcome: Either[grit.core.triage.Weighing.Unweighed, grit.core.triage.Weighing.Weighed],
      calls: Calls = new Calls
  ) extends grit.core.triage.Weighing {
    def weigh(
        turn: TurnRef
    ): Either[grit.core.triage.Weighing.Unweighed, grit.core.triage.Weighing.Weighed] = {
      calls.n += 1
      outcome
    }
  }

  /** Placements whose every placement ends having asked nothing. */
  final class Unplaced extends grit.core.stitch.Placements {
    def awaited(opening: grit.core.stitch.Opening): Either[String, String] =
      Right("nothing asked")
    def awaitedWithin(
        opening: grit.core.stitch.Opening,
        within: FiniteDuration,
        clock: Clock^
    ): Either[grit.core.stitch.Placements.Unplaced, String] =
      awaited(opening).left.map(grit.core.stitch.Placements.Unplaced.Failed(_))
  }

  /** Every fixture turn's prompts and tool sets, kept by content id as the real stores keep
    * them, forever: shared, so a turn run again over another world reads back what its first
    * run kept.
    */
  val Prompts: InMemoryPromptStore = new InMemoryPromptStore

  val ToolSets: InMemoryToolSets = new InMemoryToolSets

  /** The system prompt a fixture turn is sent when no edge serves its directory, in the
    * default voice: grit's own words alone.
    */
  val prompt: String =
    SystemPrompt
      .of(
        Vector(
          TurnPrompt.Base,
          TurnPrompt.Candour,
          TurnPrompt.Answering,
          TurnPrompt.Security,
          TurnPrompt.TagRule,
          TurnPrompt.edge(origin),
          TurnPrompt.room(origin, grit.core.visibility.Label.Public),
          TurnPrompt.reach(Some(Place.of(checkout)), TurnPrompt.Serving.Unserved)
        ) ++
          Voice.fragment(Voice.Default)
      )
      .render

  /** The user message a fixture turn is sent just before its own: its message said at the epoch,
    * when every fixture entry is made, dated in the fixture deployment's zone, UTC, its account
    * placed by no source, outside a direct message.
    */
  lazy val dated: Message.User = Message.User(
    TurnShown.answering(Instant.EPOCH, Some(TurnOffer.Zoned(None, ZoneOffset.UTC)), direct = false)
  )

  /** The stub provider, keeping every request it was sent. */
  final class RecordingProvider(fail: Boolean = false) extends Provider {
    // Replaced whole by the fake's own calls, which the turn under test makes on the test's
    // one thread; read by the test's assertions after.
    @caps.unsafe.untrackedCaptures
    var requests = Vector.empty[ModelRequest]

    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = {
      requests = requests :+ request
      if (fail) Left(ProviderError.Unavailable("down")) else new StubProvider().complete(request)
    }
  }

  /** The system's time, with waits that return at once, each kept in `waited`. */
  final class NoWait extends Clock {
    // Replaced whole by `sleep`, which the turn under test calls on the test's one thread;
    // read by the test's assertions after.
    @caps.unsafe.untrackedCaptures
    var waited = Vector.empty[scala.concurrent.duration.FiniteDuration]

    def now(): Instant = Instant.now()
    def millis(): Long = System.nanoTime() / 1000000
    def sleep(duration: scala.concurrent.duration.FiniteDuration): Unit = waited =
      waited :+ duration
  }

  /** The stub, streaming; its first `failures` calls each tell a piece of text and then fail
    * with `error`, as an upstream that drops the stream does.
    */
  final class Flaky(failures: Int, error: ProviderError) extends Provider {
    // Counted by the fake's own calls, which the turn under test makes on the test's one
    // thread; read by those calls and the test's assertions alone.
    @caps.unsafe.untrackedCaptures
    var calls = 0

    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] =
      new StubProvider().complete(request)

    override def stream(
        request: ModelRequest,
        onDelta: Delta => Unit
    ): Either[ProviderError, Message.Assistant] = {
      calls += 1
      if (calls > failures) new StubProvider().stream(request, onDelta)
      else { onDelta(Delta.Text("half a rep")); Left(error) }
    }
  }

  /** A provider answering each call with `script(request, call)`, calls counted from 0,
    * keeping every request.
    */
  final class Scripted(script: (ModelRequest, Int) -> Either[ProviderError, Message.Assistant])
      extends Provider {
    // Replaced whole by the fake's own calls, which the turn under test makes on the test's
    // one thread; read by those calls and the test's assertions alone.
    @caps.unsafe.untrackedCaptures
    var requests = Vector.empty[ModelRequest]

    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = {
      val n = requests.size
      requests = requests :+ request
      script(request, n)
    }
  }

  /** A reply that ends its turn: `text` (no text block when empty), then `calls`; 10 tokens
    * in, 2 out, costing 0.001.
    */
  def said(text: String, calls: AssistantBlock*): Message.Assistant =
    Message.Assistant(
      Vector(AssistantBlock.Text(text)).filter(_ => text.nonEmpty) ++ calls,
      StopReason.EndTurn,
      Usage(Tokens(10), Tokens(2), Tokens.Zero, Some(BigDecimal("0.001"))),
      "m"
    )

  /** A call to the `topic` tool, saying the message is `about` that. */
  def verdictCall(about: String): AssistantBlock.ToolCall =
    AssistantBlock.ToolCall(
      ToolCallId("t1"),
      grit.core.tool.ToolName.value(TurnVerdict.Name),
      ujson.Obj("about" -> about)
    )

  /** Entries a crash is aimed at: the reply's insert. */
  val isReply: Entry -> Boolean = _.payload match {
    case Payload.Message(Message.Assistant(_, _, _, _, _)) => true
    case _ => false
  }

  /** The stub, noting as it is called whether `entries` already hold a window record. */
  final class Peeking(entries: EntryStore) extends Provider {
    // Replaced whole by the fake's own calls, which the turn under test makes on the test's
    // one thread; read by the test's assertions after.
    @caps.unsafe.untrackedCaptures
    var sawWindow: Vector[Boolean] = Vector.empty

    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = {
      sawWindow = sawWindow :+ windows(entries).nonEmpty
      new StubProvider().complete(request)
    }
  }

  /** The stub, streaming; its first call tells `before` pieces of its reply and then dies,
    * as a crashed process would, mid-stream.
    */
  final class DiesMidStream(before: Int) extends Provider {
    // Counted by the fake's own calls, which the turn under test makes on the test's one
    // thread; read by those calls and the test's assertions alone.
    @caps.unsafe.untrackedCaptures
    var calls = 0

    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] =
      new StubProvider().complete(request)

    override def stream(
        request: ModelRequest,
        onDelta: Delta => Unit
    ): Either[ProviderError, Message.Assistant] = {
      calls += 1
      var told = 0
      new StubProvider().stream(
        request,
        d => {
          if (calls == 1 && told == before) throw new InMemoryDurable.Crash
          told += 1
          onDelta(d)
        }
      )
    }
  }

  /** What a reader hears of `turn`'s reply stream in `durable`. */
  def heard(
      durable: InMemoryDurable,
      turn: TurnRef
  ): (Vector[TurnStream.Chunk], TurnStream.Heard) = {
    val chunks =
      durable.streamed(turn.workflowId, TurnStream.Key).flatMap(TurnStream.decode(_).toOption)
    (chunks, chunks.foldLeft(TurnStream.Heard.nothing)(_ + _))
  }

  /** Reads straight through to the in-memory store. */
  object FakeDb extends Db {
    def read[A](subject: Subject)(body: (Tx^) ?=> Either[StoreError, A]): Either[StoreError, A] =
      body(using TestTx.fake)
  }

  /** A spy, not a store: every recording made of it kept in order for a test to read, each
    * answered `answer`; `read` answers `held`, and `lately` answers `latest`, each `None` for
    * another session's id, as a store holding no such session answers, every id `lately` is
    * asked for kept in order. Given neither, it reads as a store that has recorded no session.
    */
  final class RecordedSessions(
      answer: Either[StoreError, Sessions.Recorded] = Right(Sessions.Recorded(1, full = false)),
      held: Either[StoreError, Option[Session]] = Right(None),
      latest: Either[StoreError, Option[Session.Lately]] = Right(None)
  ) extends Sessions {
    // Appended by `record`, which the turn calls on the test's one thread; read by the test's
    // assertions after.
    @caps.unsafe.untrackedCaptures
    var recorded: Vector[(Session.Header, Vector[Event])] = Vector.empty

    def record(header: Session.Header, events: Vector[Event])(using
        Tx^
    ): Either[StoreError, Sessions.Recorded] = {
      recorded = recorded :+ (header, events)
      answer
    }
    def read(id: SessionId)(using Tx^): Either[StoreError, Option[Session]] =
      held.map(_.filter(_.id == id))
    // Appended by `lately`, on the same thread; read by the test's assertions after.
    @caps.unsafe.untrackedCaptures
    var asked: Vector[SessionId] = Vector.empty

    def lately(id: SessionId)(using Tx^): Either[StoreError, Option[Session.Lately]] = {
      asked = asked :+ id
      latest.map(_.filter(_.session.id == id))
    }
  }

  /** A turn's sessions recorded into a fresh spy, working as no holder. */
  def unheld(): TurnSessions = TurnSessions(new RecordedSessions, _ => None)

  /** Where a fixture turn keeps its calls' results: in `entries` through `jot`, its session in
    * `sessions`, the conversation and its asker as `hosted` reads them.
    */
  def settlingIn(
      jot: Jot^,
      entries: EntryStore,
      sessions: TurnSessions = unheld(),
      hosted: TurnHosting = hosting()
  ): TurnTools.Settling^{jot} =
    new TurnTools.Settling(jot, entries, sessions, hosted.conversations, hosted.askers)

  /** A checkout with nothing in it: every read fails as not found. */
  object NoCheckout extends Workspace {
    def read(path: RelPath, lines: Lines): Either[HostError, Clipped] =
      Left(HostError.NotFound(path, None))
    def list(dir: RelPath, depth: Int): Either[HostError, Clipped] = Left(
      HostError.NotFound(dir, None)
    )
    def search(pattern: String, under: RelPath): Either[HostError, Clipped] =
      Left(HostError.NotFound(under, None))
  }

  /** A checkout of `files`, by path, counting the reads made of it. It lists and searches
    * nothing.
    */
  final class Files(files: Map[String, String]) extends Workspace {
    // Counted by `read`, which the turn's tools call on the test's one thread; read by the
    // test's assertions after.
    @caps.unsafe.untrackedCaptures
    var reads = 0

    def read(path: RelPath, lines: Lines): Either[HostError, Clipped] = {
      reads += 1
      files
        .get(RelPath.value(path))
        .map(Clipped.head(_, _ => None))
        .toRight(HostError.NotFound(path, None))
    }
    def list(dir: RelPath, depth: Int): Either[HostError, Clipped] =
      Left(HostError.Failed("no listing"))
    def search(pattern: String, under: RelPath): Either[HostError, Clipped] =
      Left(HostError.Failed("no search"))
  }

  private val path: Args[String] = Args.of((path = Field.text("The file."))).map(_.path)

  private def reading(ws: Workspace^, p: String): Outcome =
    RelPath.of(p) match {
      case Left(error) => Outcome.Failed(error.message)
      case Right(at) =>
        ws.read(at, Lines.All).fold(e => Outcome.Failed(e.message), c => Outcome.Done(c.show))
    }

  /** A free tool: `peek` reads a file of `ws`. */
  def peek(ws: Workspace^): Tool[String]^{ws} =
    Tool(
      ToolSpec(ToolName("peek"), "Reads a file.", path),
      Gate.Free,
      p => p,
      Believed.Default,
      reading(ws, _)
    )

  /** `peek` alone, free, reading every file as "text": a call of it succeeds. */
  def succeeding: Toolbox[caps.CapSet^{NoCheckout}] =
    Toolbox
      .of[caps.CapSet^{NoCheckout}](
        Tool(
          ToolSpec(ToolName("peek"), "Reads a file.", path),
          Gate.Free,
          p => p,
          Believed.Default,
          _ => Outcome.Done("text")
        )
      )
      .fold(d => throw new java.lang.AssertionError(d), identity)

  /** A gated tool, for the tests alone: `poke` reads a file of `ws` once a person approves,
    * waiting `within` for their answer.
    */
  def poke(
      ws: Workspace^,
      within: scala.concurrent.duration.FiniteDuration = Gate.AnswerWithin
  ): Tool[String]^{ws} =
    Tool(
      ToolSpec(ToolName("poke"), "Reads a file, asking first.", path),
      Gate.Ask(p => s"poke $p", within),
      p => p,
      Believed.Default,
      reading(ws, _)
    )

  /** `peek` and `poke` over `ws`. */
  def tools(ws: Workspace^): Toolbox[caps.CapSet^{ws}] =
    Toolbox
      .of[caps.CapSet^{ws}](peek(ws), poke(ws))
      .fold(d => throw new java.lang.AssertionError(d), identity)

  /** [[tools]] as a redeploy that made `peek` ask a person first would offer them. */
  def peekAsking(ws: Workspace^): Toolbox[caps.CapSet^{ws}] =
    Toolbox
      .of[caps.CapSet^{ws}](
        Tool(
          ToolSpec(ToolName("peek"), "Reads a file.", path),
          Gate.Ask(p => s"peek $p"),
          p => p,
          Believed.Default,
          reading(ws, _)
        ),
        poke(ws)
      )
      .fold(d => throw new java.lang.AssertionError(d), identity)

  /** `post`, which requires [[Integrity.Member]]. */
  val hostedPost: Hosted[String] = new Hosted(
    ToolSpec(ToolName("post"), "Posts a note.", path),
    Gate.Free,
    p => p,
    Believed.Default
  ).requiring(Integrity.Member)

  /** `peek` over `ws`, its results believed at nothing, then `post`, which requires
    * [[Integrity.Member]] and answers "posted".
    */
  def gatedTools(ws: Workspace^): Toolbox[caps.CapSet^{ws}] =
    Toolbox
      .of[caps.CapSet^{ws}](peek(ws), hostedPost.over(_ => Outcome.Done("posted")))
      .fold(d => throw new java.lang.AssertionError(d), identity)

  /** Three rounds over [[gatedTools]]: `peek` a.txt (`t1`), then `post` it (`t2`), then the
    * answer.
    */
  def gatedScript: Scripted = new Scripted((_, n) =>
    Right(n match {
      case 0 =>
        said("", AssistantBlock.ToolCall(ToolCallId("t1"), "peek", ujson.Obj("path" -> "a.txt")))
      case 1 =>
        said("", AssistantBlock.ToolCall(ToolCallId("t2"), "post", ujson.Obj("path" -> "a.txt")))
      case _ => said("done")
    })
  )

  /** Four rounds over [[gatedTools]]: `peek` a.txt (`t1`), whose result the next round hides
    * as `h1`; then read it through `read_hidden` (`t2`); then `post` it (`t3`); then the answer.
    */
  def hidingScript: Scripted = new Scripted((_, n) =>
    Right(n match {
      case 0 =>
        said("", AssistantBlock.ToolCall(ToolCallId("t1"), "peek", ujson.Obj("path" -> "a.txt")))
      case 1 =>
        said(
          "",
          AssistantBlock.ToolCall(ToolCallId("t2"), "read_hidden", ujson.Obj("name" -> "h1"))
        )
      case 2 =>
        said("", AssistantBlock.ToolCall(ToolCallId("t3"), "post", ujson.Obj("path" -> "a.txt")))
      case _ => said("done")
    })
  )

  /** Four rounds over [[gatedTools]]: `peek` a.txt (`t1`), whose result the next round hides
    * as `h1`; then ask it a yes-or-no question through `extract` (`t2`); then `post` it (`t3`);
    * then the answer.
    */
  def extractingScript: Scripted = new Scripted((_, n) =>
    Right(n match {
      case 0 =>
        said("", AssistantBlock.ToolCall(ToolCallId("t1"), "peek", ujson.Obj("path" -> "a.txt")))
      case 1 =>
        said(
          "",
          AssistantBlock.ToolCall(
            ToolCallId("t2"),
            "extract",
            ujson.Obj("name" -> "h1", "question" -> "Does it say alpha?", "shape" -> "yes_no")
          )
        )
      case 2 =>
        said("", AssistantBlock.ToolCall(ToolCallId("t3"), "post", ujson.Obj("path" -> "a.txt")))
      case _ => said("done")
    })
  )

  /** A summarizer that answers every request offering `reply` by calling it with `answer`, and
    * every other as the stub does.
    */
  def answering(answer: ujson.Value): Scripted = new Scripted((request, _) =>
    if (request.tools.exists(_.name == "reply"))
      Right(
        said("", AssistantBlock.ToolCall(ToolCallId("r1"), "reply", ujson.Obj("answer" -> answer)))
      )
    else new StubProvider().complete(request)
  )

  /** `fetch`, hosted: the engine offers it, an edge runs it. Free; reruns. */
  val hostedFetch: Hosted[String] =
    fetchBelieved(Believed.Default)

  /** `fetch`, hosted, free, its results believed at `output`. */
  def fetchBelieved(output: Believed): Hosted[String] =
    new Hosted(
      ToolSpec(ToolName("fetch"), "Fetches a file.", path, Retry.Rerun),
      Gate.Free,
      p => p,
      output
    )

  /** `prod`, hosted, asking first. */
  val hostedProd: Hosted[String] =
    new Hosted(
      ToolSpec(ToolName("prod"), "Prods a file, asking first.", path),
      Gate.Ask(p => s"prod $p"),
      p => p,
      Believed.Default
    )

  /** Both hosted tools. */
  val hostedTools: Vector[Tool.Offered] = Vector(hostedFetch, hostedProd)

  /** How [[Served]]'s edge treats a request it is sent. */
  enum Serve {

    /** Claimed and answered at once. */
    case Now(outcome: Outcome)

    /** Claimed; answered only when the turn next looks at the row (its `expire` step). */
    case Later(outcome: Outcome)

    /** Claimed, and never answered. */
    case Claimed

    /** Not claimed: no edge takes it. */
    case Never

    /** Claimed, and the turn rung without an answer. */
    case Rung

    /** Claimed, then deleted as a purge would, and the turn rung. */
    case Lost
  }

  /** The edge at `at`, the fixture directory unless given, over `edges`: live, it serves each
    * request the turn sends as `serve` says, keeping its answer and ringing the turn's
    * workflow in `durable` as a desk does. Every request it is sent is kept in [[sent]].
    */
  final class Served(
      val edges: InMemoryEdges,
      durable: InMemoryDurable,
      serve: ToolRequest -> Serve,
      val at: Place = Place.of(checkout)
  ) extends grit.core.edge.ToolRequests {

    val registration: Registration = edges.register(Set(at))

    // Replaced whole by `take` and `resume`, which the turn under test reaches through
    // dispatch and settle on the test's one thread; `sent` is read by the test's assertions.
    @caps.unsafe.untrackedCaptures
    var sent = Vector.empty[ToolRequest]

    @caps.unsafe.untrackedCaptures
    private var later = Map.empty[CallSlot, Outcome]

    /** Advertises `hosted` at its place, and `files` as the place's instruction files. */
    def advertise(hosted: Vector[Tool.Offered], files: Vector[Fragment] = Vector.empty): Unit = {
      val set = ToolSet.of(hosted.map(_.entry)).getOrElse(ToolSet.Empty)
      // Kept as a desk keeps them, before it advertises their ids.
      Prompts.keep(files)(using TestTx.fake)
      ToolSets.keep(set)(using TestTx.fake)
      edges.advertiseAs(registration, at, set, files)
    }

    private def tell(q: ToolRequest, outcome: Outcome): Unit =
      if (edges.answerAs(registration, q.slot, outcome)) ring(q)

    private def ring(q: ToolRequest): Unit =
      durable.send(q.slot.turn.workflowId, q.slot.key, grit.core.edge.Desk.Doorbell)

    def dispatch(requests: Vector[ToolRequest])(using Tx^): Either[StoreError, Unit] =
      edges.dispatch(requests).map(_ => requests.foreach(take))

    /** `q`, already dispatched, kept in [[sent]] and served as `serve` says. */
    def take(q: ToolRequest): Unit = {
      sent = sent :+ q
      serve(q) match {
        case Serve.Never => ()
        case Serve.Claimed => val _ = edges.claimAs(registration, q)
        case Serve.Later(o) =>
          if (edges.claimAs(registration, q)) later = later.updated(q.slot, o)
        case Serve.Now(o) => if (edges.claimAs(registration, q)) tell(q, o)
        case Serve.Rung => if (edges.claimAs(registration, q)) ring(q)
        case Serve.Lost =>
          if (edges.claimAs(registration, q)) {
            val t = q.slot.turn
            edges.forget(t.conversationId, t.turnSeq, t.turnSeq)
            ring(q)
          }
      }
    }

    def settle(slot: CallSlot)(using Tx^): Either[StoreError, grit.core.edge.RequestState] =
      edges.settle(slot).map { state =>
        resume(slot)
        state
      }

    /** The answer `serve` held back for `slot`, told now ([[Serve.Later]]). */
    def resume(slot: CallSlot): Unit =
      later.get(slot).foreach { o =>
        later = later - slot
        sent.find(_.slot == slot).foreach(tell(_, o))
      }

    def abandon(slot: CallSlot)(using Tx^): Either[StoreError, grit.core.edge.RequestState] =
      edges.abandon(slot)

    def answered(slot: CallSlot)(using Tx^): Either[StoreError, Option[Outcome]] =
      edges.answered(slot)
    def made(slot: CallSlot)(using Tx^): Either[StoreError, Boolean] = edges.made(slot)
  }

  /** The edges `first` and `rest`, over `first`'s [[InMemoryEdges]]: each request dispatched
    * is taken by the one whose place it is addressed to; one at no edge's place is taken by
    * none.
    */
  final class Desks(first: Served, rest: Vector[Served]) extends grit.core.edge.ToolRequests {
    private def all: Vector[Served] = first +: rest

    def dispatch(requests: Vector[ToolRequest])(using Tx^): Either[StoreError, Unit] =
      first.edges.dispatch(requests).map { _ =>
        requests.foreach(q => all.find(_.at == q.workspace).foreach(_.take(q)))
      }

    def settle(slot: CallSlot)(using Tx^): Either[StoreError, grit.core.edge.RequestState] =
      first.edges.settle(slot).map { state =>
        all.foreach(_.resume(slot))
        state
      }

    def abandon(slot: CallSlot)(using Tx^): Either[StoreError, grit.core.edge.RequestState] =
      first.edges.abandon(slot)

    def answered(slot: CallSlot)(using Tx^): Either[StoreError, Option[Outcome]] =
      first.edges.answered(slot)
    def made(slot: CallSlot)(using Tx^): Either[StoreError, Boolean] = first.edges.made(slot)
  }

  /** The turn's workflow body over `entries` and `provider`, its hosted calls sent through
    * `served`, its model offered `hosted` where the edge serves them, its tool sets kept in
    * `toolSets`, for at most `calls` model calls; its conversation is from `from`, the
    * fixture's TUI session unless given, linked to a service by `worksIn`, and to services it
    * reaches by `reaches`, whose edges, over `served`'s, are `reached` ([[Desks]]); its asker is
    * as `askers` resolves it; it reads through `db`, writes through `jot` and pins `catalog`; its
    * administering tools are `administering`.
    */
  def hostedBody(
      entries: EntryStore,
      provider: Provider^,
      served: Served,
      hosted: Vector[Tool.Offered] = hostedTools,
      toolSets: InMemoryToolSets = ToolSets,
      calls: Int = 5,
      from: Origin = origin,
      worksIn: Vector[WorksIn] = Vector.empty,
      reaches: Vector[Reaches] = Vector.empty,
      reached: Vector[Served] = Vector.empty,
      recipe: grit.core.recipe.TurnRecipe = grit.core.recipe.TurnRecipe.Shipped,
      knowledge: grit.core.triage.Corpora = grit.core.triage.Corpora.Empty,
      weighing: TurnWeighing^ = noTriage(),
      ledger: UsageLedger = new InMemoryUsageLedger,
      askers: Askers = LocalAsker,
      db: Db^ = FakeDb,
      catalog: Catalog = TestCatalog,
      jot: Jot^ = new TestJot,
      administering: Toolbox[{}] = Toolbox.Empty
  )(id: WorkflowId)(using Durable^): String = {
    val requests: grit.core.edge.ToolRequests =
      if (reached.isEmpty) served else new Desks(served, reached)
    val conversations = new InMemoryConversationStore
    conversations.findOrCreate(from, Account.Local, Label.Public)(using TestTx.fake)
    Turn.body(
      turnEnv(
        TurnRecords(
          entries,
          ledger,
          CharEstimate,
          profilesKept(),
          new InMemoryPrincipals,
          new InMemoryDocuments,
          new InMemoryPieces,
          unheld()
        ),
        TurnHosting(
          conversations,
          Prompts,
          toolSets,
          requests,
          served.edges,
          new InMemoryVoiceStore,
          askers
        ),
        new LinearAssembler(
          entries,
          NoPeriods,
          new InMemoryPrincipals,
          CharEstimate,
          LinearAssembler.DefaultBudget
        ),
        grit.core.classify.TestClassifiers.cleared(NoClassifier),
        new FixedModels(provider, new StubProvider(), catalog),
        db,
        new NoWait,
        Fresh.random(),
        quiet(),
        unstitched(),
        weighing,
        noRouting()
      ),
      TurnTooling[{}](
        Toolbox.of[{}]().fold(d => throw new java.lang.AssertionError(d), identity),
        Toolbox.Empty,
        hosted,
        jot,
        budget(calls),
        worksIn = worksIn,
        reaches = reaches,
        recipe = recipe,
        knowledge = knowledge,
        administering = administering
      )
    )(id)
  }

  /** The rows the `offer` step among `steps` names, from the fixture stores: its tool set
    * and prompt fragments, as a history keeps them ([[grit.core.durable.History.kept]]).
    */
  def keptBy(steps: Vector[InMemoryDurable.Step]): ujson.Obj = {
    val offered = steps.collectFirst {
      case InMemoryDurable.Step(Turn.Step.Offer, InMemoryDurable.Outcome.Output(out)) =>
        ujson.read(out)
    }
    val ok = offered.flatMap(_.objOpt).flatMap(_.get("ok")).flatMap(_.objOpt)
    val set = ok
      .flatMap(_.get("tools"))
      .flatMap(_.strOpt)
      .flatMap(id => ToolSets.sets.find(s => grit.core.tool.ToolSetId.value(s.id) == id))
    val ids = ok
      .flatMap(_.get("prompt"))
      .flatMap(_.arrOpt)
      .fold(Vector.empty[String])(_.toVector.flatMap(_.strOpt))
    val fragments =
      ids.flatMap(id => Prompts.fragments.find(f => grit.core.prompt.FragmentId.value(f.id) == id))
    if (offered.isEmpty) ujson.Obj()
    else
      ujson.Obj(
        "toolSets" -> ujson.Arr.from(set.toVector.map(ToolSet.write)),
        "fragments" -> ujson.Arr.from(fragments.map(Fragment.write))
      )
  }

  /** Keeps in the fixture stores the rows a history holds ([[keptBy]]'s form). */
  def keepAll(kept: ujson.Obj): Either[String, Unit] = {
    def all[A](key: String, read: ujson.Value => Either[String, A]): Either[String, Vector[A]] =
      kept.value
        .get(key)
        .flatMap(_.arrOpt)
        .fold(Vector.empty[ujson.Value])(_.toVector)
        .foldLeft[Either[String, Vector[A]]](Right(Vector.empty))((acc, v) =>
          acc.flatMap(d => read(v).map(d :+ _))
        )
    for {
      sets <- all("toolSets", ToolSet.read)
      fragments <- all("fragments", Fragment.read)
    } yield {
      sets.foreach(ToolSets.keep(_)(using TestTx.fake))
      Prompts.keep(fragments)(using TestTx.fake)
      ()
    }
  }

  /** A type answering from the docs service, its ladder of two grades so its task is asked. */
  val scholars: Spawnable = scholarsLimited(grit.core.agent.Subagent.CallLimit.Deployments)

  /** [[scholars]], each turn of a run of it making at most `calls` model calls. */
  def scholarsLimited(calls: grit.core.agent.Subagent.CallLimit): Spawnable = {
    def rung(g: grit.core.model.Grade, model: String) =
      grit.core.model.Rung(g, Assignment(pair(model, None), 100, None))
    val ladder = grit.core.model.Ladder
      .of(
        Vector(
          rung(grit.core.model.Grade.Standard, "test/child-standard"),
          rung(grit.core.model.Grade.Strong, "test/child-strong")
        )
      )
      .fold(why => throw new java.lang.AssertionError(why), identity)
    val scholar = grit.core.agent.Subagent
      .of(
        grit.core.agent.SubagentFixtures.scholar,
        grit.core.agent.SubagentFixtures.persona,
        ladder,
        grit.core.agent.SubagentFixtures.services,
        grit.core.agent.SubagentFixtures.spendCap,
        Integrity.Member,
        calls
      )
      .flatMap(s => grit.core.agent.Subagents.of(Vector(s)))
      .fold(why => throw new java.lang.AssertionError(why), identity)
    Spawnable.of(scholar, (_, _) => Vector.empty, Set.empty)
  }

  /** A coding type of [[grit.core.agent.SubagentFixtures]], its coding tools `fetch` alone. */
  val coders: Spawnable = Spawnable.of(
    grit.core.agent.Subagents
      .of(
        Vector(
          grit.core.agent.SubagentFixtures.ok(
            grit.core.agent.SubagentFixtures.subagent(
              grit.core.agent.SubagentFixtures.coder,
              grit.core.agent.SubagentFixtures.coding,
              Integrity.WritesOut
            )
          )
        )
      )
      .fold(why => throw new java.lang.AssertionError(why), identity),
    (_, _) => Vector(hostedFetch),
    Set.empty
  )

  /** The coding type of [[coders]] offered `tools`, its coding tool `fetch` requiring a member,
    * as every coding tool's calls are stamped at least at one: so a gate could hide what such a
    * child is shown.
    */
  def gatedCoders(tools: grit.core.agent.Subagent.Tools.Coding): Spawnable = Spawnable.of(
    grit.core.agent.Subagents
      .of(
        Vector(
          grit.core.agent.SubagentFixtures.ok(
            grit.core.agent.SubagentFixtures
              .subagent(grit.core.agent.SubagentFixtures.coder, tools, Integrity.WritesOut)
          )
        )
      )
      .fold(why => throw new java.lang.AssertionError(why), identity),
    (_, _) => Vector(hostedFetch.requiring(Integrity.Member)),
    Set.empty
  )

  /** A spawned child of `coder` within the room `within`, its parent the first turn of another
    * conversation.
    */
  def spawnedFrom(within: Place): Origin =
    Origin.Spawned(
      TurnRef(ConversationId("c-parent"), TurnSeq(0)),
      grit.core.place.WorkName.of("s1-0-0123456789abcdef").fold(sys.error, identity),
      within
    )

  /** A turn's workflow body as a deployment declaring `subagents` runs it, over `entries` and
    * `provider`, its conversation from `from`, its hosted calls sent through `served`: its
    * parent's own tools `peek` and `poke` over `ws`, its hosted tools [[hostedTools]] and its
    * reached service `reaches`; its calls made through `db`, under `catalog`, the pins they
    * were made under kept in `seen`, each recorded in `ledger`; its classifier `classifier`,
    * its root's task asked through `routing`, and its window drawn with a query written when
    * `queries` ([[QueryWriting]]); its conversation kept in `conversations`, its ring sent to
    * `spawns`, its pinned profiles kept in `profiles`, its messages' authors read from
    * `principals`.
    */
  def spawnedBody(
      entries: EntryStore,
      provider: Provider^,
      served: Served,
      ws: Files,
      subagents: Spawnable,
      from: Origin,
      reaches: Vector[Reaches] = Vector.empty,
      ledger: UsageLedger = new InMemoryUsageLedger,
      db: Db^ = FakeDb,
      catalog: Catalog = TestCatalog,
      seen: Pinnings = new Pinnings,
      summarizer: Provider^ = new StubProvider(),
      classifier: Classifier^ = NoClassifier,
      routing: TurnRouting^ = noRouting(),
      queries: Boolean = false,
      conversations: InMemoryConversationStore = new InMemoryConversationStore,
      spawns: grit.core.inbox.SpawnInbox^ = grit.core.inbox.InMemoryInbox.fresh(),
      profiles: ModelProfileStore = profilesKept(),
      principals: InMemoryPrincipals = new InMemoryPrincipals
  )(id: WorkflowId)(using Durable^): String = {
    conversations.findOrCreate(from, Account.Local, Label.Public)(using TestTx.fake)
    Turn.body(
      turnEnv(
        TurnRecords(
          entries,
          ledger,
          CharEstimate,
          profiles,
          principals,
          new InMemoryDocuments,
          new InMemoryPieces,
          unheld()
        ),
        TurnHosting(
          conversations,
          Prompts,
          ToolSets,
          served,
          served.edges,
          new InMemoryVoiceStore,
          LocalAsker
        ),
        if (queries) new QueryWriting(entries)
        else
          new LinearAssembler(
            entries,
            NoPeriods,
            new InMemoryPrincipals,
            CharEstimate,
            LinearAssembler.DefaultBudget
          ),
        grit.core.classify.TestClassifiers.cleared(classifier),
        new FixedModels(provider, summarizer, catalog, seen),
        db,
        new NoWait,
        Fresh.random(),
        quiet(),
        unstitched(),
        noTriage(),
        routing,
        spawns
      ),
      TurnTooling[caps.CapSet^{ws}](
        tools(ws),
        Toolbox.Empty,
        hostedTools,
        new TestJot,
        budget(5),
        reaches = reaches,
        subagents = subagents
      )
    )(id)
  }

  /** `calls` model calls as a turn's budget. */
  def budget(calls: Int): TurnLoop.Rounds =
    TurnLoop.Rounds.of(calls).fold(why => throw new java.lang.AssertionError(why), identity)

  /** An entry store that dies, once, on the first insert of an entry `when` picks. */
  final class CrashOnInsert(underlying: EntryStore, when: Entry -> Boolean) extends EntryStore {
    // A Boolean flipped once; one test's store, read and written only on the thread that
    // runs its turn (InMemoryDurable runs a workflow on its caller's thread).
    @caps.unsafe.untrackedCaptures
    var armed = true

    def insert(entry: Entry)(using Tx^): Either[StoreError, Unit] =
      if (armed && when(entry)) { armed = false; throw new InMemoryDurable.Crash }
      else underlying.insert(entry)
    def get(id: EntryId)(using Tx^): Either[StoreError, Option[Entry]] = underlying.get(id)
    def list(c: ConversationId)(using Tx^): Either[StoreError, Vector[Entry]] = underlying.list(c)
    def at(c: ConversationId, seqs: Vector[EntrySeq])(using
        Tx^
    ): Either[StoreError, Vector[Entry]] =
      underlying.at(c, seqs)
    def ofTurn(turn: TurnRef)(using Tx^): Either[StoreError, Vector[Entry]] =
      underlying.ofTurn(turn)
    def lockNext(c: ConversationId)(using Tx^): Either[StoreError, EntryStore.Next] =
      underlying.lockNext(c)
  }

  /** `underlying`, failing `list` from a turn's window being recorded until its reply or
    * draft is: while its model rounds build their requests and record their replies.
    * `windows` counts the windows recorded, so a test can tell the failing span was entered.
    */
  final class UnlistedWhileAnswering(underlying: EntryStore) extends EntryStore {
    // Both a value replaced; one test's store, read and written only on the thread that runs
    // its turn (InMemoryDurable runs a workflow on its caller's thread).
    @caps.unsafe.untrackedCaptures
    private var answering = false

    @caps.unsafe.untrackedCaptures
    var windows = 0

    def insert(entry: Entry)(using Tx^): Either[StoreError, Unit] = {
      val turn = TurnRef(entry.conversationId, entry.turnSeq)
      if (entry.id == turn.replyId || entry.id == turn.draftId) answering = false
      val inserted = underlying.insert(entry)
      entry.payload match {
        case _: Payload.Window => windows += 1; answering = true
        case _ => ()
      }
      inserted
    }
    def get(id: EntryId)(using Tx^): Either[StoreError, Option[Entry]] = underlying.get(id)
    def list(c: ConversationId)(using Tx^): Either[StoreError, Vector[Entry]] =
      if (answering) Left(StoreError.DatabaseError("the conversation is not listed mid-answer"))
      else underlying.list(c)
    def at(c: ConversationId, seqs: Vector[EntrySeq])(using
        Tx^
    ): Either[StoreError, Vector[Entry]] =
      underlying.at(c, seqs)
    def ofTurn(turn: TurnRef)(using Tx^): Either[StoreError, Vector[Entry]] =
      underlying.ofTurn(turn)
    def lockNext(c: ConversationId)(using Tx^): Either[StoreError, EntryStore.Next] =
      underlying.lockNext(c)
  }

  /** `underlying`, dying inside the step that records the turn's first ask. A turn run over
    * it has started, and is resumed at that ask, so a test can answer the ask in between:
    * [[InMemoryDurable.send]] refuses a turn that has not started, as DBOS does.
    */
  def crashingAtAsk(underlying: EntryStore): CrashOnInsert =
    new CrashOnInsert(
      underlying,
      e =>
        e.payload match {
          case _: Payload.Ask => true
          case _ => false
        }
    )

  /** Records `text` as the user message that starts the conversation's next turn, said `at`. */
  def say(
      entries: EntryStore,
      text: String,
      integrity: Integrity = Integrity.Member,
      at: Instant = Instant.EPOCH
  ): TurnRef = {
    given Tx = TestTx.fake
    val next = entries.lockNext(conversation).getOrElse(sys.error("in-memory store"))
    entries.insert(
      Entry(
        EntryId(s"in:$text"),
        conversation,
        next.turnSeq,
        None,
        next.seq,
        Payload.Message(Message.User(text)),
        at,
        integrity
      )
    )
    TurnRef(conversation, next.turnSeq)
  }

  /** Records grit's note that begins a spawned child's first turn ([[Payload.Spawn]]), of
    * type `agent` briefed `brief`, its check `check`, as the conversation's next turn.
    */
  def spawn(
      entries: EntryStore,
      agent: grit.core.id.AgentType,
      brief: String,
      integrity: Integrity = Integrity.Member,
      check: Option[grit.core.host.Argv] = None
  ): TurnRef = {
    given Tx = TestTx.fake
    val next = entries.lockNext(conversation).getOrElse(sys.error("in-memory store"))
    entries.insert(
      Entry(
        EntryId(s"spawn:${grit.core.id.AgentType.value(agent)}"),
        conversation,
        next.turnSeq,
        None,
        next.seq,
        Payload.Spawn(agent, brief, grit.core.agent.SubagentFixtures.spendCap, check),
        Instant.EPOCH,
        integrity
      )
    )
    TurnRef(conversation, next.turnSeq)
  }

  /** Records grit's note beginning turn `turn` of the task turn `task` began, gone on with for
    * `reason` with `checkout` read, the first entry of the conversation's next turn, as
    * [[grit.core.inbox.Inbox.continued]] records it.
    */
  def continuing(
      entries: EntryStore,
      task: TurnSeq,
      turn: Int,
      reason: grit.core.store.WentOn = grit.core.store.WentOn.AtLimit,
      checkout: grit.core.store.CheckoutState = grit.core.store.CheckoutState.Unread
  ): TurnRef = {
    given Tx = TestTx.fake
    val next = entries.lockNext(conversation).getOrElse(sys.error("in-memory store"))
    entries.insert(
      Entry(
        EntryId(s"continued:$turn"),
        conversation,
        next.turnSeq,
        None,
        next.seq,
        Payload.Continuation(task, turn, reason, checkout),
        Instant.EPOCH,
        Integrity.Member
      )
    )
    TurnRef(conversation, next.turnSeq)
  }

  /** Records `text` as a heard message, the first entry of the conversation's next turn:
    * what an unprompted turn is rooted on.
    */
  def hear(entries: EntryStore, text: String): TurnRef = {
    given Tx = TestTx.fake
    val next = entries.lockNext(conversation).getOrElse(sys.error("in-memory store"))
    entries.insert(
      Entry(
        EntryId(s"heard:$text"),
        conversation,
        next.turnSeq,
        None,
        next.seq,
        Payload.Heard(text),
        Instant.EPOCH,
        Integrity.Member
      )
    )
    TurnRef(conversation, next.turnSeq)
  }

  /** Whether each request after the first starts with every message of the one before it, then
    * a reply: what a thinking block's signature and the cache both need.
    */
  def grows(requests: Vector[ModelRequest]): Vector[Boolean] =
    requests.zip(requests.drop(1)).map { (before, after) =>
      after.messages.startsWith(before.messages) &&
      after.messages.lift(before.messages.size).exists(_.isInstanceOf[Message.Assistant])
    }

  /** The conversation as a transcript: every entry but the windows' records. */
  def texts(entries: EntryStore): Vector[String] =
    all(entries).flatMap {
      _.payload match {
        case Payload.Message(Message.User(text)) => Some(s"user: $text")
        case Payload.Message(Message.Assistant(blocks, _, _, _, _)) =>
          Some(blocks.collect { case AssistantBlock.Text(t) => s"assistant: $t" }.mkString)
        case Payload.Message(other) => Some(other.toString)
        case Payload.Heard(text) => Some(s"heard: $text")
        case Payload.Posted(text) => Some(s"posted: $text")
        case Payload.Continuation(task, turn, _, _, _) =>
          Some(s"continuation: turn $turn of ${TurnSeq.value(task)}")
        case Payload.Occasion(_, _, key) =>
          Some(s"occasion: ${grit.core.occasion.OccasionKey.value(key)}")
        case Payload.Spawn(agent, brief, _, _) =>
          Some(s"spawn: ${grit.core.id.AgentType.value(agent)}: $brief")
        case Payload.Summary(text) => Some(s"summary: $text")
        case Payload.Query(text) => Some(s"query: $text")
        case Payload.Exchange(Message.Assistant(blocks, _, _, _, _)) =>
          Some(blocks.collect {
            case AssistantBlock.Text(t) => s"called: $t"
            case AssistantBlock.ToolCall(_, name, args) => s"[$name ${args.render()}]"
          }.mkString)
        case Payload.Result(Message.ToolResult(_, content, isError), _) =>
          Some(s"${if (isError) "error" else "result"}: $content")
        case Payload.Attempt(call) => Some(s"attempt: ${grit.core.id.ToolCallId.value(call)}")
        case Payload.Declined(call, reason) =>
          Some(s"declined: ${grit.core.id.ToolCallId.value(call)}: $reason")
        case Payload.Ask(call, shown, _) =>
          Some(s"ask: ${grit.core.id.ToolCallId.value(call)}: $shown")
        case Payload.Closed(_, _, closing) => Some(s"closed: ${closing.flows.prose}")
        case Payload.Draft(Message.Assistant(blocks, _, _, _, _)) =>
          Some(blocks.collect { case AssistantBlock.Text(t) => s"draft: $t" }.mkString)
        case (_: Payload.Window) | (_: Payload.Prefix) | Payload.Agenda(_) => None
      }
    }

  /** The records of the turns' windows, with their ids. */
  def windows(entries: EntryStore): Vector[(EntryId, Payload.Window)] =
    all(entries).collect { case Entry(id, _, _, _, _, w: Payload.Window, _, _) => id -> w }

  private def all(entries: EntryStore): Vector[Entry] =
    entries.list(conversation)(using TestTx.fake).getOrElse(Vector.empty)

  /** An assembler that never searches: each turn's window is [[window]]'s. Every window is a
    * boundary, costing nothing, under the deployed default's limit.
    */
  abstract class Drawing extends ContextAssembler {
    def window(request: AssemblyRequest)(using Db^): Either[AssemblyError, Window]
    def limit: Tokens = LinearAssembler.DefaultBudget
    def prepare(request: AssemblyRequest)(using Db^): Either[AssemblyError, Prepared] =
      Right(Prepared.Drawn(grit.core.context.Querying.Drawn(Vector.empty)))
    def search(request: AssemblyRequest, written: grit.core.context.Querying.Written)(using
        Db^
    ): Either[AssemblyError, Results] = Right(Results.empty)
    def judgeText(request: AssemblyRequest, retrieved: Vector[Retrieved], chars: Int)(using
        Db^
    ): Either[AssemblyError, JudgeText] = Right(JudgeText("", Vector.empty))
    def assemble(request: AssemblyRequest, packing: grit.core.context.Packing)(using
        Db^
    ): Either[AssemblyError, Projection] = window(request).map(boundary)

    /** `w` as a boundary costing nothing. */
    protected final def boundary(w: Window): Projection = Projection.Boundary(w, Tokens.Zero)
  }

  /** The linear window [[LinearAssembler]] draws over `entries` for `request`, nothing carried:
    * a [[Drawing]]'s every window is a boundary.
    */
  private def linearOver(entries: EntryStore, request: AssemblyRequest)(using
      Db^
  ): Either[AssemblyError, Window] =
    ContextAssembler
      .draw(
        new LinearAssembler(
          entries,
          NoPeriods,
          new InMemoryPrincipals,
          CharEstimate,
          LinearAssembler.DefaultBudget
        ),
        request.copy(carried = grit.core.context.CarriedWindow.Empty)
      )(_ => Left("never asked"), found => Results(found.ranked, found.beyond))
      .map(_.window)

  /** An earlier turn of the conversation's own, `n`, as a search finds it. */
  def ownTurn(n: Int): Retrieved = Retrieved.Own(TurnSeq(n.toLong))

  /** An assembler whose every query is written: it finds `found` earlier turns of its own, best
    * first, each given the text `candidate n`, an even one `relevant candidate n`, then `padding`
    * dots, cut to the characters asked, and after them `also`, each scored 0.5; its window is the linear one, noted with the query's
    * note and the own turns it was handed to pack ([[AssemblyNote.Recalled]]).
    */
  final class Searching(
      entries: EntryStore,
      found: Int,
      padding: Int = 0,
      also: Vector[Retrieved] = Vector.empty
  ) extends Drawing {
    def window(request: AssemblyRequest)(using Db^): Either[AssemblyError, Window] =
      linearOver(entries, request)
    override def prepare(request: AssemblyRequest)(using Db^): Either[AssemblyError, Prepared] =
      Right(
        Prepared.Asking(
          ModelRequest("Write a search query.", Vector.empty),
          {
            case Left(why) =>
              grit.core.context.Querying.Drawn(Vector(AssemblyNote.FellBack(s"no query: $why")))
            case Right(_) => grit.core.context.Querying.Written("hello greeting", queried)
          }
        )
      )
    override def search(request: AssemblyRequest, written: grit.core.context.Querying.Written)(using
        Db^
    ): Either[AssemblyError, Results] =
      Right(
        Results(
          (0 until found).toVector.map(n => ownTurn(n) -> (found - n).toDouble) ++
            also.map(_ -> 0.5)
        )
      )
    override def judgeText(request: AssemblyRequest, retrieved: Vector[Retrieved], chars: Int)(using
        Db^
    ): Either[AssemblyError, JudgeText] =
      Right(
        JudgeText(
          "hello",
          retrieved.map(r => r -> (Searching.brief(r) + "." * padding).take(chars))
        )
      )
    override def assemble(request: AssemblyRequest, packing: grit.core.context.Packing)(using
        Db^
    ): Either[AssemblyError, Projection] =
      (packing match {
        case grit.core.context.Packing.Drawn(d) => window(request).map(_.copy(notes = d.notes))
        case grit.core.context.Packing.Searched(w, admitted) =>
          val own = admitted.ranked.collect { case (Retrieved.Own(t), _) => t }
          window(request).map(_.copy(notes = Vector(w.queried, AssemblyNote.Recalled(own))))
      }).map(boundary)
  }

  object Searching {

    /** How [[Searching]] writes the judge text for `found`. */
    def brief(found: Retrieved): String = found match {
      case Retrieved.Own(t) if TurnSeq.value(t) % 2 == 0 =>
        s"relevant candidate ${TurnSeq.value(t)}"
      case Retrieved.Own(t) => s"candidate ${TurnSeq.value(t)}"
      case other => other.toString
    }
  }

  /** A classifier judging relevance by a candidate's words: yes at `relevant` to each one saying
    * `relevant`, 0.1 to the rest; the needs gate's question ([[TurnNeeds.State]], a message and
    * a thread alone) yes at `needs`; any other question as the stub classifier answers it. Each
    * relevance call is counted, its candidates kept, and each gate call's state kept; the
    * relevance call numbered `crashAt` (from 1) dies, once, as a crashed process would.
    */
  final class Sifter(crashAt: Option[Int] = None, needs: Double = 0.9, relevant: Double = 0.9)
      extends Classifier {
    // Counted and kept by `answer`, which the turn under test calls on the test's one thread;
    // read by the test's assertions after.
    @caps.unsafe.untrackedCaptures
    var asked = Vector.empty[Vector[String]]
    @caps.unsafe.untrackedCaptures
    var gated = Vector.empty[ujson.Value]

    @caps.unsafe.untrackedCaptures
    private var crashed = false

    protected def answer(
        state: ujson.Value,
        questions: Vector[Question]
    ): Either[ClassifierError, Answers] =
      state.objOpt.flatMap(_.get("candidates")).flatMap(_.arrOpt) match {
        case None if state.objOpt.exists(_.keySet == Set("message", "thread")) =>
          gated = gated :+ state
          Right(
            Answers(
              Vector(Answer.YesNo(needs)),
              Usage(Tokens(20), Tokens(1), Tokens.Zero, None),
              "jev"
            )
          )
        case None => Right(grit.models.StubClassifier.answers(state, questions))
        case Some(candidates) =>
          val texts = candidates.toVector.flatMap(_.strOpt)
          asked = asked :+ texts
          if (crashAt.contains(asked.size) && !crashed) {
            crashed = true
            throw new InMemoryDurable.Crash
          }
          Right(
            Answers(
              texts.map(t => Answer.YesNo(if (t.contains("relevant")) relevant else 0.1)),
              Usage(Tokens(10), Tokens(1), Tokens.Zero, None),
              "jev"
            )
          )
      }
  }

  /** The linear window, with `note` added: an assembler that says it wrote a query. */
  final class Noting(entries: EntryStore, note: AssemblyNote) extends Drawing {
    def window(request: AssemblyRequest)(using Db^): Either[AssemblyError, Window] =
      linearOver(entries, request).map(_.copy(notes = Vector(note)))
  }

  /** A conversation that has never closed a period: an empty period store, over entries of
    * its own.
    */
  val NoPeriods: PeriodStore = new InMemoryPeriodStore(new InMemoryEntryStore)

  /** A query note, as retrieval would write it. */
  val queried: AssemblyNote.Queried =
    AssemblyNote.Queried(
      "hello greeting",
      "writer",
      Usage(Tokens(30), Tokens(4), Tokens.Zero, Some(BigDecimal("0.00001"))),
      Tokens(28)
    )

  /** The assignment of the model `test/<name>` at `budget` output tokens, no effort set. */
  private def testRole(name: String, budget: Int): Assignment =
    Assignment(
      ModelRef(
        ModelId.of(s"test/$name").getOrElse(throw new java.lang.AssertionError(name)),
        None
      ),
      budget,
      None
    )

  /** A catalog whose three roles differ only in their model: what every fixture turn pins. */
  val TestCatalog: Catalog =
    Catalog.of(
      Policy.one(
        testRole("turn", 4096),
        testRole("summary", 1024),
        testRole("query", 1024),
        testRole("summary", 1024)
      ),
      Vector.empty
    )

  /** [[TestCatalog]] with its summary on the turn's model at a budget of its own: a summary
    * asked on the turn's prefix ([[Turn.SummaryAsk.OnPrefix]]), which a [[FixedModels]] still
    * sends to its summary provider.
    */
  val SharedCatalog: Catalog =
    Catalog.of(
      Policy.one(
        testRole("turn", 4096),
        testRole("turn", 1024),
        testRole("query", 1024),
        testRole("turn", 1024)
      ),
      Vector.empty
    )

  /** A pair, `model` at `upstream` (`None`: OpenRouter picks, so no party). */
  def pair(model: String, upstream: Option[String]): ModelRef =
    ModelRef(
      ModelId.of(model).getOrElse(throw new java.lang.AssertionError(model)),
      upstream.map(u =>
        grit.core.model.Upstream.of(u).getOrElse(throw new java.lang.AssertionError(u))
      )
    )

  /** The turn's ladder of [[RoutedCatalog]]: a pair OpenRouter routes, then one at fireworks. */
  val RoutedOpen: ModelRef = pair("test/routed-open", None)
  val RoutedFlash: ModelRef = pair("test/routed-flash", Some("fireworks"))

  /** [[RoutedCatalog]]'s summary and query pairs, each at an upstream of its own. */
  val RoutedSummary: ModelRef = pair("test/routed-summary", Some("deepinfra"))
  val RoutedQuery: ModelRef = pair("test/routed-query", Some("together"))

  /** A catalog whose roles are pairs a deployment can clear: the turn's ladder
    * [[RoutedOpen]] then [[RoutedFlash]], the summary [[RoutedSummary]] and the query
    * [[RoutedQuery]]. What a fixture turn routed by its clearances pins.
    */
  val RoutedCatalog: Catalog = {
    def ladder(refs: ModelRef*) =
      grit.core.model.Ladder
        .of(
          refs.toVector.map(r =>
            grit.core.model.Rung(grit.core.model.Grade.Standard, Assignment(r, 100, None))
          )
        )
        .getOrElse(throw new java.lang.AssertionError())
    Catalog.of(
      Policy(
        ladder(RoutedOpen, RoutedFlash),
        ladder(RoutedSummary),
        ladder(RoutedQuery),
        ladder(RoutedSummary),
        ladder(RoutedSummary)
      ),
      Vector.empty
    )
  }

  /** [[RoutedCatalog]] with a turn ladder of two grades, each asking medium effort:
    * [[RoutedFlash]] standard, then [[RoutedQuery]] strong. What a fixture turn routed by its
    * task pins.
    */
  val GradedCatalog: Catalog = {
    def rung(g: grit.core.model.Grade, r: ModelRef) =
      grit.core.model.Rung(g, Assignment(r, 100, Some(grit.core.model.Effort.Medium)))
    def ladder(rungs: grit.core.model.Rung*) =
      grit.core.model.Ladder.of(rungs.toVector).getOrElse(throw new java.lang.AssertionError())
    Catalog.of(
      RoutedCatalog.policy.copy(turn =
        ladder(
          rung(grit.core.model.Grade.Standard, RoutedFlash),
          rung(grit.core.model.Grade.Strong, RoutedQuery)
        )
      ),
      Vector.empty
    )
  }

  /** The task questions answered of a root: an investigation, p(hard) 0.72, the strand
    * shown.
    */
  val HardInvestigation: grit.core.allot.Tasking.Asked =
    grit.core.allot.Tasking.Asked(
      grit.core.allot.Features
        .of(
          Map(
            grit.core.allot.TaskKind.Investigation -> grit.core.period.Probability.clamped(0.8),
            grit.core.allot.TaskKind.Lookup -> grit.core.period.Probability.clamped(0.2)
          ),
          grit.core.period.Probability.clamped(0.72)
        )
        .getOrElse(throw new java.lang.AssertionError()),
      strand = true,
      "jev-1.13.0",
      Usage(Tokens(600), Tokens(0), Tokens.Zero, Some(BigDecimal("0.0000252"))),
      Tokens(612)
    )

  /** Reads for the public through [[FakeDb]]: what a fixture's tools read through. */
  def PublicReads: grit.core.store.Reads^ = FakeDb.as(Subject.Public)

  /** Reads at [[grit.core.classify.TestClassifiers.Above]], every pair of [[RoutedCatalog]] a
    * deployment can clear cleared for them, and the fake classifiers' service not: a turn
    * routed there, its classifier uncleared.
    */
  def AboveTheClassifier: Db^ =
    grit.core.classify.TestClassifiers.above(
      clearing(grit.core.classify.TestClassifiers.Above, RoutedFlash, RoutedSummary, RoutedQuery)
    )

  /** A visibility clearing each of `pairs` for `label`, and no other. */
  def clearing(label: Label, pairs: ModelRef*): Visibility =
    labelling(
      Vector.empty,
      pairs.toVector.flatMap(r => grit.core.visibility.Party.of(r).map(Cleared(_, label)))
    )

  /** The window [[LinearAssembler]] draws, noted as a query writer would note it: a query
    * asked for each turn, noted as [[queried]], served at fireworks, when the writer answers;
    * when it does not (no pin, or a failed call), why not, and none written.
    */
  final class QueryWriting(entries: EntryStore) extends Drawing {
    def window(request: AssemblyRequest)(using Db^): Either[AssemblyError, Window] =
      linearOver(entries, request)
    override def prepare(request: AssemblyRequest)(using Db^): Either[AssemblyError, Prepared] =
      Right(
        Prepared.Asking(
          ModelRequest("Write a search query.", Vector.empty),
          {
            case Left(why) =>
              grit.core.context.Querying.Drawn(Vector(AssemblyNote.FellBack(s"no query: $why")))
            case Right(_) =>
              grit.core.context.Querying.Drawn(Vector(queried.copy(upstream = Some("Fireworks"))))
          }
        )
      )
    override def assemble(request: AssemblyRequest, packing: grit.core.context.Packing)(using
        Db^
    ): Either[AssemblyError, Projection] =
      (packing match {
        case grit.core.context.Packing.Drawn(d) => window(request).map(_.copy(notes = d.notes))
        case grit.core.context.Packing.Searched(w, _) =>
          window(request).map(_.copy(notes = Vector(w.queried)))
      }).map(boundary)
  }

  /** Models for a test: `inForce` is the catalog, and the calls under a pin of its summary's
    * ladder go to `summary`, every other to `turn`. It tells the roles apart by assignment
    * alone, so a catalog whose summary ladder shares an assignment with its turn or query
    * ladder is refused when made: their calls would land on one provider.
    */
  final class FixedModels(
      turn: Provider^,
      summary: Provider^,
      inForce: Catalog = TestCatalog,
      seen: Pinnings = new Pinnings
  ) extends Models {
    locally {
      val p = inForce.policy
      val shared = p.summary.rungs
        .map(_.assignment)
        .filter(a => (p.turn.rungs ++ p.query.rungs).exists(_.assignment == a))
      if (shared.nonEmpty)
        throw new java.lang.AssertionError(
          s"summary shares assignments with turn or query: $shared"
        )
    }
    def catalog(): Either[String, Catalog] = Right(inForce)
    def provider(pinned: Pinned): Provider^ = {
      seen.pins = seen.pins :+ pinned
      if (inForce.policy.summary.rungs.exists(_.assignment == pinned.assignment)) summary
      else turn
    }
  }

  /** Each pin a [[FixedModels]] was asked a provider for, in order. */
  final class Pinnings {
    // Read only by the test that owns it.
    @caps.unsafe.untrackedCaptures
    var pins = Vector.empty[Pinned]
  }

  /** The turn's workflow body over `entries`, reading through `db` and writing through `jot`,
    * under `catalog`, the summary's calls made by `summarizer` and every other by `provider`,
    * windowed by `assembler`; offered `tools`.
    */
  def routedBody(
      entries: EntryStore,
      provider: Provider^,
      summarizer: Provider^,
      assembler: ContextAssembler,
      db: Db^,
      catalog: Catalog,
      speech: TurnSpeech = quiet(),
      tools: Toolbox[caps.CapSet^{NoCheckout}] = noTools,
      ledger: UsageLedger = new InMemoryUsageLedger,
      routing: TurnRouting^ = noRouting(),
      seen: Pinnings = new Pinnings,
      jot: Jot^ = new TestJot
  )(id: WorkflowId)(using Durable^): String =
    Turn.body(
      turnEnv(
        TurnRecords(
          entries,
          ledger,
          CharEstimate,
          profilesKept(),
          new InMemoryPrincipals,
          new InMemoryDocuments,
          new InMemoryPieces,
          unheld()
        ),
        hosting(),
        assembler,
        grit.core.classify.TestClassifiers.cleared(NoClassifier),
        new FixedModels(provider, summarizer, catalog, seen),
        db,
        new NoWait,
        Fresh.random(),
        speech,
        unstitched(),
        noTriage(),
        routing
      ),
      TurnTooling[caps.CapSet^{NoCheckout}](
        tools,
        Toolbox.Empty,
        Vector.empty,
        jot,
        budget(5)
      )
    )(id)

  /** The turn's workflow body over `entries` and `provider`, windowed by `assembler`, showing
    * and counting `documents` and `pieces`, dated by `clock`, the model offered `tools` and
    * what `reaches` links it to; when `aboveTheClassifier`, routed under [[RoutedCatalog]] at
    * reads its classifier is not cleared for ([[AboveTheClassifier]]).
    */
  def turnBodyWith(
      entries: EntryStore,
      provider: Provider^,
      assembler: ContextAssembler,
      ledger: UsageLedger,
      classifier: Classifier^ = NoClassifier,
      speech: TurnSpeech = quiet(),
      stitching: TurnStitching^ = unstitched(),
      hosted: TurnHosting = hosting(),
      recipe: grit.core.recipe.TurnRecipe = grit.core.recipe.TurnRecipe.Shipped,
      weighing: TurnWeighing^ = noTriage(),
      documents: DocumentStore = new InMemoryDocuments,
      clock: Clock^ = new NoWait,
      aboveTheClassifier: Boolean = false,
      pieces: PieceStore = new InMemoryPieces,
      tools: Toolbox[caps.CapSet^{NoCheckout}] = noTools,
      sessions: TurnSessions = unheld(),
      reaches: Vector[Reaches] = Vector.empty
  )(
      id: WorkflowId
  )(using Durable^): String =
    Turn.body(
      turnEnv(
        TurnRecords(
          entries,
          ledger,
          CharEstimate,
          profilesKept(),
          new InMemoryPrincipals,
          documents,
          pieces,
          sessions
        ),
        hosted,
        assembler,
        grit.core.classify.TestClassifiers.cleared(classifier),
        new FixedModels(
          provider,
          new StubProvider(),
          if (aboveTheClassifier) RoutedCatalog else TestCatalog
        ),
        if (aboveTheClassifier) AboveTheClassifier else FakeDb,
        clock,
        Fresh.random(),
        speech,
        stitching,
        weighing,
        noRouting()
      ),
      TurnTooling[caps.CapSet^{NoCheckout}](
        tools,
        Toolbox.Empty,
        Vector.empty,
        new TestJot,
        budget(5),
        reaches = reaches,
        recipe = recipe
      )
    )(id)

  /** The turn's workflow body over `entries`, its calls to `turn`'s model and its summary to
    * `summary`'s, in the voice `voices` holds, the deployment's zone `zone`; its conversation at
    * `at`, its deployment's persona `persona`.
    */
  def voicedBody(
      entries: EntryStore,
      turn: Provider^,
      summary: Provider^,
      voices: VoiceStore,
      principals: Principals = new InMemoryPrincipals,
      zone: ZoneId = ZoneOffset.UTC,
      at: Origin = origin,
      persona: Persona = Persona.Grit,
      catalog: Catalog = TestCatalog
  )(
      id: WorkflowId
  )(using Durable^): String =
    Turn.body(
      turnEnv(
        TurnRecords(
          entries,
          new InMemoryUsageLedger,
          CharEstimate,
          profilesKept(),
          principals,
          new InMemoryDocuments,
          new InMemoryPieces,
          unheld()
        ),
        hosting(voices = voices, at = at),
        new LinearAssembler(
          entries,
          NoPeriods,
          new InMemoryPrincipals,
          CharEstimate,
          LinearAssembler.DefaultBudget
        ),
        grit.core.classify.TestClassifiers.cleared(NoClassifier),
        new FixedModels(turn, summary, catalog),
        FakeDb,
        new NoWait,
        Fresh.random(),
        quiet(),
        unstitched(),
        noTriage(),
        noRouting(zone)
      ),
      TurnTooling[caps.CapSet^{NoCheckout}](
        noTools,
        Toolbox.Empty,
        Vector.empty,
        new TestJot,
        budget(5),
        persona = persona
      )
    )(id)

  /** The stub classifier, counting the questions it was asked, call by call. */
  final class CountingClassifier(fail: Boolean = false) extends Classifier {
    // Counted and replaced whole by `answer`, which the turn under test calls on the test's
    // one thread; read by the test's assertions after.
    @caps.unsafe.untrackedCaptures
    var calls = 0

    /** Every state it was asked about, as sent. */
    @caps.unsafe.untrackedCaptures
    var states = Vector.empty[ujson.Value]

    protected def answer(
        state: ujson.Value,
        questions: Vector[grit.core.classify.Question]
    ): Either[grit.core.classify.ClassifierError, grit.core.classify.Answers] = {
      calls += 1
      states = states :+ state
      if (fail) Left(grit.core.classify.ClassifierError.Unavailable("HTTP 529: overloaded"))
      else Right(grit.models.StubClassifier.answers(state, questions))
    }
  }

  /** The conversation's agenda as its entries leave it. */
  def agenda(entries: EntryStore): grit.core.agenda.Agenda =
    grit.core.agenda.Agenda
      .fold(Vector.empty, all(entries).flatMap(e => grit.core.store.EntryAgenda.events(e.payload)))

  /** No classifier: every message after a conversation's first is unclassified. */
  def NoClassifier: Classifier^ = Classifier.none("no classifier")

  /** The turn's workflow body over `entries` and `provider`, summarised by `summarizer`,
    * its messages placed by `classifier`.
    */
  def turnBody(
      entries: EntryStore,
      provider: Provider^,
      ledger: UsageLedger = new InMemoryUsageLedger,
      summarizer: Provider^ = new StubProvider(),
      classifier: Classifier^ = NoClassifier,
      clock: Clock^ = new NoWait,
      speech: TurnSpeech = quiet(),
      stitching: TurnStitching^ = unstitched()
  )(id: WorkflowId)(using Durable^): String =
    tooledBody(
      entries,
      provider,
      ledger,
      summarizer,
      classifier,
      NoCheckout,
      noTools,
      5,
      clock,
      speech = speech,
      stitching = stitching
    )(id)

  /** The limits a speech fixture speaks within: [[grit.core.speech.Limits.suggested]], $0.25,
    * by v1's gate.
    */
  val speechLimits: Limits =
    Limits.suggested(
      DailyCap.of("0.25").getOrElse(throw new java.lang.AssertionError("a cap")),
      grit.core.triage.Tags.V1.gate
    )

  /** Answers the judge's two yes/no questions, in the order asked ([[TurnJudge]] asks
    * grounded, then worth), with `answers`' first and second, counting its calls; unavailable
    * when `answers` is `None`, unreadable when asked any other number of questions.
    */
  final class Judge(answers: Option[(Double, Double)]) extends Classifier {
    // Counted by `answer`, which the turn under test calls on the test's one thread; read by
    // the test's assertions after.
    @caps.unsafe.untrackedCaptures
    var calls = 0
    // Each state asked about, and each yes/no question's instructions, in order; written and
    // read as `calls` is.
    @caps.unsafe.untrackedCaptures
    var states = Vector.empty[ujson.Value]
    @caps.unsafe.untrackedCaptures
    var asked = Vector.empty[String]

    protected def answer(
        state: ujson.Value,
        questions: Vector[Question]
    ): Either[ClassifierError, Answers] = {
      calls += 1
      states :+= state
      asked ++= questions.collect { case q: Question.YesNo => q.instructions }
      answers match {
        case None => Left(ClassifierError.Unavailable("down"))
        case Some(_) if questions.size != 2 =>
          Left(ClassifierError.Unreadable(s"asked ${questions.size} questions, not 2"))
        case Some((first, second)) =>
          Right(
            Answers(
              Vector(Answer.YesNo(first), Answer.YesNo(second)),
              Usage(Tokens(40), Tokens.Zero, Tokens.Zero, Some(BigDecimal("0.0000017"))),
              "jev"
            )
          )
      }
    }
  }

  /** Answers every yes/no question `yes`, at the judge's usage, keeping the questions asked. */
  final class AnswersYes(yes: Double) extends Classifier {
    // Replaced whole by `answer`, which the turn under test calls on the test's one thread;
    // read by the test's assertions after.
    @caps.unsafe.untrackedCaptures
    var asked = Vector.empty[Question]

    protected def answer(
        state: ujson.Value,
        questions: Vector[Question]
    ): Either[ClassifierError, Answers] = {
      asked = asked ++ questions
      Right(
        Answers(
          questions.map(_ => Answer.YesNo(yes)),
          Usage(Tokens(40), Tokens.Zero, Tokens.Zero, Some(BigDecimal("0.0000017"))),
          "jev"
        )
      )
    }
  }

  /** What triage kept for `w`'s heard message: a question put to grit by name
    * ([[grit.core.triage.Tags.V3.directed]]), so its turn is rooted `Named`.
    */
  def directed(w: SpeechWorld): grit.core.triage.InMemoryTriageStore = {
    import grit.core.triage.Tags
    val store = new grit.core.triage.InMemoryTriageStore(w.entries, NoPeriods)
    val kept = store.record(
      EntryId("heard:is the freeze still on?"),
      Tags.Weighed(
        scala.collection.immutable.VectorMap(
          Tags.V2.gap -> Answer.Choice("asks", Vector(Answer.Weight("asks", 1.0)), 1.0),
          Tags.V2.open -> Answer.YesNo(0.9),
          Tags.V2.to -> Answer.YesNo(0.9),
          Tags.V3.toGrit -> Answer.YesNo(0.9)
        ),
        "jev",
        Usage.Zero
      ),
      Instant.EPOCH
    )(using TestTx.fake)
    if (kept != Right(true)) throw new java.lang.AssertionError(s"triage not kept: $kept")
    store
  }

  /** A window of the conversation's entries before the turn, the closing among them. */
  final class Before(entries: InMemoryEntryStore) extends Drawing {
    def window(request: AssemblyRequest)(using Db^): Either[AssemblyError, Window] =
      Right(
        Window(
          entries
            .list(conversation)(using TestTx.fake)
            .getOrElse(Vector.empty)
            .filter(e => TurnSeq.value(e.turnSeq) < TurnSeq.value(request.turn.turnSeq))
            .map(_.seq)
        )
      )
  }

  final case class SpeechWorld(
      entries: InMemoryEntryStore,
      ledger: InMemoryUsageLedger,
      store: InMemorySpeechStore,
      deliveries: InMemoryDeliveries,
      turn: TurnRef
  )

  /** A conversation that begins with a record of its closed period (turn 0) when
    * `recalled`, else with a person's message, then a heard message (the turn), heard with the
    * reply address `replyTo` and decided on: drafting at `venue`, or, when `answering`, answered
    * as said to grit at that address; its room address `room`, beside `replyTo`.
    */
  def speechWorld(
      recalled: Boolean = true,
      replyTo: Option[String] = Some("C/1"),
      answering: Boolean = false,
      room: Option[String] = None,
      venue: Venue = Venue.Thread
  ): SpeechWorld = {
    given grit.core.store.Tx = TestTx.fake
    val entries = new InMemoryEntryStore
    val ledger = new InMemoryUsageLedger
    val next = entries.lockNext(conversation).getOrElse(sys.error("store"))
    val first =
      if (recalled)
        Payload.Closed(
          PeriodSeq.First,
          CloseReason.Lapsed,
          TestClosings.prose("The freeze moved to Thursday.")
        )
      else Payload.Heard("morning all")
    entries.insert(
      Entry(
        EntryId("first"),
        conversation,
        next.turnSeq,
        None,
        next.seq,
        first,
        Instant.EPOCH,
        Integrity.Member
      )
    )
    val turn = hear(entries, "is the freeze still on?")
    val store = new InMemorySpeechStore(entries, ledger)
    store.heard(turn, Reach(replyTo.map(ReplyTo(_, room)), Set.empty))
    val p = Probability.clamped(0.9)
    store.decided(
      Heard(
        turn,
        EntrySeq(1),
        Place.Everywhere,
        Instant.EPOCH,
        Reach(replyTo.map(ReplyTo(_, room)), Set.empty),
        Tags.Weighed(Tags.V1.answers(Kind.Question, p, p, p, p), "jev", Usage.Zero),
        Integrity.Member,
        Cues.Empty
      ),
      replyTo
        .filter(_ => answering)
        .fold(Decision.Drafting(turn, venue))(Decision.Answering(turn, _)),
      // Decided as the turn under test tells the time (NoWait), so a re-check when it posts
      // reads this decision within its rate's window.
      Instant.now()
    )
    SpeechWorld(entries, ledger, store, new InMemoryDeliveries, turn)
  }

  /** A [[SpeechWorld]] for an occasion's turn, with the documents it reads. */
  final case class OccasionWorld(speech: SpeechWorld, documents: InMemoryDocuments) {
    def turn: TurnRef = speech.turn
  }

  /** The text of the document an [[occasionWorld]]'s occasion is about. */
  val OccasionText: String = "Planning call, Thursday 10:00, Ana and Ben: the Q3 roadmap."

  /** A room's top-level conversation in which someone said "the freeze moved to Thursday"
    * (turn 0), then a job's occasion (the turn), worded `TestOccasions.Brief`, keyed `ahead:planning`, about a
    * topic document holding [[OccasionText]] (none, the occasion naming a version never
    * written, unless `document`), believed at Member, decided drafting at `Venue.Room("C//1")`.
    */
  def occasionWorld(document: Boolean = true): OccasionWorld = {
    given grit.core.store.Tx = TestTx.fake
    val entries = new InMemoryEntryStore
    val ledger = new InMemoryUsageLedger
    val documents = new InMemoryDocuments
    val first = entries.lockNext(conversation).getOrElse(sys.error("store"))
    entries.insert(
      Entry(
        EntryId("heard:freeze"),
        conversation,
        first.turnSeq,
        None,
        first.seq,
        Payload.Heard("the freeze moved to Thursday"),
        Instant.EPOCH,
        Integrity.Member
      )
    )
    val topics = grit.core.id.PluginName.of("topics").getOrElse(sys.error("a name"))
    val about =
      if (!document) grit.core.id.DocumentVersionId.of(99).getOrElse(sys.error("a version"))
      else
        (for {
          label <- grit.core.document.DocLabel.of("topic")
          terms <- grit.core.document.DocumentTerms
            .of(label, grit.core.document.DocWeight.Unscaled, FiniteDuration(30, "days"), 10)
          key <- grit.core.id.DocKey.of("planning")
          text <- grit.core.document.DocText.of(OccasionText)
          written <- documents
            .keeper(topics, terms)
            .write(
              key,
              grit.core.visibility.Label.Public,
              Integrity.Member,
              Place.Everywhere,
              text,
              ujson.Obj(),
              None,
              Instant.EPOCH
            )
            .left
            .map(_.toString)
          v <- written match {
            case grit.core.document.Written.Versioned(v, _, _) => Right(v)
            case other => Left(s"not written: $other")
          }
        } yield v).fold(sys.error, identity)
    val key = grit.core.occasion.OccasionKey.of("ahead:planning").getOrElse(sys.error("a key"))
    val next = entries.lockNext(conversation).getOrElse(sys.error("store"))
    entries.insert(
      Entry(
        EntryId("occasion:topics:ahead:planning"),
        conversation,
        next.turnSeq,
        None,
        next.seq,
        Payload.Occasion(grit.core.occasion.TestOccasions.Brief, about, key),
        Instant.EPOCH,
        Integrity.Member
      )
    )
    val turn = TurnRef(conversation, next.turnSeq)
    val store = new InMemorySpeechStore(entries, ledger)
    // Decided as the turn under test tells the time (NoWait), within any rate's window.
    val occasion = grit.core.occasion.Occasion(
      Place.Everywhere,
      key,
      grit.core.occasion.TestOccasions.Brief,
      about,
      Instant.MAX
    )
    store.decided(
      grit.core.speech.OccasionRoot(turn, occasion, "C//1", Integrity.Member),
      Decision.Drafting(turn, Venue.Room("C//1")),
      Instant.now()
    )
    OccasionWorld(SpeechWorld(entries, ledger, store, new InMemoryDeliveries, turn), documents)
  }

  /** The service a heard turn reaches in [[heardReachingBody]]. */
  val lookingUp: grit.core.place.Service =
    grit.core.place.Service
      .of("elsewhere")
      .fold(e => throw new java.lang.AssertionError(e), identity)

  /** The body of `w`'s heard turn under `speaking`, its draft judged by `judge`, reaching
    * [[lookingUp]] by a link that lets a heard turn read it; the edge there, over `durable`,
    * advertises `lookup` and serves each call as `serve` says. Its model calls `lookup`, then
    * drafts "It moved to Thursday.".
    */
  def heardReachingBody(
      w: SpeechWorld,
      durable: InMemoryDurable,
      serve: ToolRequest -> Serve,
      judge: Classifier^,
      speaking: grit.core.speech.Speaking
  )(id: WorkflowId)(using Durable^): String = {
    val there = new Served(new InMemoryEdges, durable, serve, lookingUp.place)
    there.advertise(
      Hosted
        .advertised(
          ToolSet.Entry(
            ToolName("lookup"),
            "Looks it up.",
            ujson.Obj("type" -> "object"),
            false,
            grit.core.tool.Retry.Rerun
          )
        )
        .toVector
    )
    def said(blocks: Vector[AssistantBlock], stop: StopReason): Message.Assistant =
      Message.Assistant(blocks, stop, Usage(Tokens(10), Tokens(2), Tokens.Zero, None), "m")
    val provider = new Scripted((_, n) =>
      Right(
        if (n == 0)
          said(
            Vector(AssistantBlock.ToolCall(ToolCallId("r1"), "lookup", ujson.Obj("q" -> "freeze"))),
            StopReason.ToolUse
          )
        else said(Vector(AssistantBlock.Text("It moved to Thursday.")), StopReason.EndTurn)
      )
    )
    val conversations = new InMemoryConversationStore
    conversations.findOrCreate(origin, Account.Local, Label.Public)(using TestTx.fake)
    turnBodyWith(
      w.entries,
      provider,
      new Before(w.entries),
      w.ledger,
      judge,
      TurnSpeech(speaking, w.store, w.deliveries),
      hosted = TurnHosting(
        conversations,
        Prompts,
        ToolSets,
        there,
        there.edges,
        new InMemoryVoiceStore,
        LocalAsker
      ),
      reaches = Vector(Reaches(Place.Everywhere, lookingUp, Reaches.Heard.ReadOnly))
    )(id)
  }

  /** Speaking off, over stores of its own: what a turn not rooted on a heard message never
    * reads.
    */
  def quiet(): TurnSpeech =
    TurnSpeech(
      grit.core.speech.Speaking.Off,
      new grit.core.speech.InMemorySpeechStore(new InMemoryEntryStore, new InMemoryUsageLedger),
      new grit.core.edge.InMemoryDeliveries
    )

  /** No tools offered: the loop's first call is the plain request, and answers. */
  def noTools: Toolbox[caps.CapSet^{NoCheckout}] =
    Toolbox
      .of[caps.CapSet^{NoCheckout}]()
      .fold(d => throw new java.lang.AssertionError(d), identity)

  /** As [[turnBody]], the model offered `tools`, which read `ws`, for at most `calls` model
    * calls, its requests' input bounded by `limit` when given ([[TurnLoop.Rounds.within]]).
    */
  def tooledBody(
      entries: EntryStore,
      provider: Provider^,
      ledger: UsageLedger,
      summarizer: Provider^,
      classifier: Classifier^,
      ws: Workspace^,
      tools: Toolbox[caps.CapSet^{ws}],
      calls: Int,
      clock: Clock^ = new NoWait,
      hosted: Vector[Tool.Offered] = Vector.empty,
      speech: TurnSpeech = quiet(),
      stitching: TurnStitching^ = unstitched(),
      limit: Option[Tokens] = None,
      catalog: Catalog = TestCatalog,
      window: Tokens = LinearAssembler.DefaultBudget,
      recipe: grit.core.recipe.TurnRecipe = grit.core.recipe.TurnRecipe.Shipped
  )(id: WorkflowId)(using Durable^): String =
    toolsBody(
      entries,
      provider,
      ledger,
      summarizer,
      classifier,
      tools,
      calls,
      clock,
      hosted,
      limit,
      catalog,
      window,
      recipe
    )(
      speech,
      stitching,
      new TestJot
    )(id)

  /** As [[tooledBody]], over tools acting through any capabilities `C`, writing through `jot`. */
  def toolsBody[C^](
      entries: EntryStore,
      provider: Provider^,
      ledger: UsageLedger,
      summarizer: Provider^,
      classifier: Classifier^,
      tools: Toolbox[C],
      calls: Int,
      clock: Clock^,
      hosted: Vector[Tool.Offered],
      limit: Option[Tokens] = None,
      catalog: Catalog = TestCatalog,
      window: Tokens = LinearAssembler.DefaultBudget,
      recipe: grit.core.recipe.TurnRecipe = grit.core.recipe.TurnRecipe.Shipped
  )(speech: TurnSpeech, stitching: TurnStitching^, jot: Jot^)(id: WorkflowId)(using
      Durable^
  ): String =
    Turn.body(
      turnEnv(
        TurnRecords(
          entries,
          ledger,
          CharEstimate,
          profilesKept(),
          new InMemoryPrincipals,
          new InMemoryDocuments,
          new InMemoryPieces,
          unheld()
        ),
        hosting(),
        new LinearAssembler(
          entries,
          NoPeriods,
          new InMemoryPrincipals,
          CharEstimate,
          window
        ),
        grit.core.classify.TestClassifiers.cleared(classifier),
        new FixedModels(provider, summarizer, catalog),
        FakeDb,
        clock,
        Fresh.random(),
        speech,
        stitching,
        noTriage(),
        noRouting()
      ),
      TurnTooling[C](
        tools,
        Toolbox.Empty,
        hosted,
        jot,
        limit.fold(budget(calls))(g =>
          budget(calls).within(g).fold(why => throw new java.lang.AssertionError(why), identity)
        ),
        recipe = recipe
      )
    )(id)

  /** [[TestCatalog]], its first model told a note after a tool result in that result
    * ([[grit.core.model.AfterToolResult.InLastResult]]).
    */
  val ToldCatalog: Catalog = TestCatalog.overlaid(
    Vector(
      grit.core.model.Profile(
        TestCatalog.policy.turn.first.assignment.ref,
        afterResult = grit.core.model.Known.Of(
          grit.core.model.AfterToolResult.InLastResult,
          grit.core.model.Source.Declared("test", java.time.LocalDate.of(2026, 9, 25))
        )
      )
    )
  )

  /** A profile store already holding [[TestCatalog]]'s, [[SharedCatalog]]'s, [[RoutedCatalog]]'s, [[GradedCatalog]]'s and [[ToldCatalog]]'s profiles, as the database holds it
    * across a turn's restarts: a body built afresh for a resumed turn reads its recorded pin
    * back by id.
    */
  def profilesKept(): InMemoryModelProfileStore = {
    val kept = new InMemoryModelProfileStore
    val _ = kept.pin(WorkflowId("kept"), TestCatalog.pin)(using TestTx.fake)
    val _ = kept.pin(WorkflowId("told"), ToldCatalog.pin)(using TestTx.fake)
    val _ = kept.pin(WorkflowId("routed"), RoutedCatalog.pin)(using TestTx.fake)
    val _ = kept.pin(WorkflowId("graded"), GradedCatalog.pin)(using TestTx.fake)
    val _ = kept.pin(WorkflowId("shared"), SharedCatalog.pin)(using TestTx.fake)
    kept
  }

  /** The turn's workflow body over `entries`, its models `models` and its profile kept in
    * `profiles`, the loop offered `tools` over `ws` for at most `calls` model calls.
    */
  def modelsBody(
      entries: EntryStore,
      models: Models^,
      profiles: ModelProfileStore,
      ws: Workspace^,
      tools: Toolbox[caps.CapSet^{ws}],
      calls: Int = 5
  )(id: WorkflowId)(using Durable^): String =
    Turn.body(
      turnEnv(
        TurnRecords(
          entries,
          new InMemoryUsageLedger,
          CharEstimate,
          profiles,
          new InMemoryPrincipals,
          new InMemoryDocuments,
          new InMemoryPieces,
          unheld()
        ),
        hosting(),
        new LinearAssembler(
          entries,
          NoPeriods,
          new InMemoryPrincipals,
          CharEstimate,
          LinearAssembler.DefaultBudget
        ),
        grit.core.classify.TestClassifiers.cleared(NoClassifier),
        models,
        FakeDb,
        new NoWait,
        Fresh.random(),
        quiet(),
        unstitched(),
        noTriage(),
        noRouting()
      ),
      TurnTooling[caps.CapSet^{ws}](tools, Toolbox.Empty, Vector.empty, new TestJot, budget(calls))
    )(id)

  def runTurn(
      durable: InMemoryDurable,
      entries: EntryStore,
      provider: Provider^,
      turn: TurnRef,
      ledger: UsageLedger = new InMemoryUsageLedger,
      summarizer: Provider^ = new StubProvider(),
      classifier: Classifier^ = NoClassifier
  ): String =
    durable.run(turn.workflowId)(turnBody(entries, provider, ledger, summarizer, classifier))

  /** Answers every choice with its first option at 0.9, counting its calls. */
  final class FirstOption extends Classifier {
    // Counted by `answer`, which the turn under test calls on the test's one thread; read by
    // the test's assertions after.
    @caps.unsafe.untrackedCaptures
    var calls = 0

    protected def answer(
        state: ujson.Value,
        questions: Vector[Question]
    ): Either[ClassifierError, Answers] = {
      calls += 1
      val answers = questions.map {
        case q: Question.Choice =>
          val keys = q.keys.map(_.name)
          Answer.Choice(
            keys.headOption.getOrElse(""),
            keys.zipWithIndex.map((k, i) => Answer.Weight(k, if (i == 0) 0.9 else 0.1)),
            0.8
          )
        case Question.YesNo(_, _, _) => Answer.YesNo(0.9)
        case s: Question.Score =>
          Answer.Score(0.0, s.levels.indices.toVector.map(i => if (i == 0) 0.9 else 0.1), 0.8)
      }
      Right(Answers(answers, Usage(Tokens(900), Tokens.Zero, Tokens.Zero, None), "jev"))
    }
  }

  val StitchedAt = Instant.parse("2026-09-30T22:31:57Z")

  /** Slack channel C's first thread, holding a heard question, and a second, whose first message is
    * `first`; the second thread's turn.
    */
  final class StitchChannel(first: Payload) {
    val entries = new InMemoryEntryStore
    val conversations = new InMemoryConversationStore
    private def originOf(c: ConversationId): Origin =
      conversations.get(c)(using TestTx.fake).toOption.flatten.fold(origin)(_.origin)
    val stitches = new InMemoryStitchStore(entries, originOf)
    val a: ConversationId =
      conversations
        .findOrCreate(Origin.Slack("T", "C", "1.0"), Account.Local, Label.Public)(using
          TestTx.fake
        )
        .fold(e => sys.error(e.toString), _.id)
    val b: ConversationId =
      conversations
        .findOrCreate(Origin.Slack("T", "C", "2.0"), Account.Local, Label.Public)(using
          TestTx.fake
        )
        .fold(e => sys.error(e.toString), _.id)
    private def put(c: ConversationId, id: String, payload: Payload, at: Instant): Entry = {
      given grit.core.store.Tx = TestTx.fake
      val next = entries.lockNext(c).getOrElse(sys.error("store"))
      val e = Entry(EntryId(id), c, next.turnSeq, None, next.seq, payload, at, Integrity.Member)
      entries.insert(e)
      e
    }
    val asked =
      put(a, "a:asked", Payload.Heard("where did we land on the Engine contract term?"), StitchedAt)
    val root = put(b, "b:first", first, StitchedAt.plusSeconds(29))
    val turn = TurnRef(b, root.turnSeq)

    val lifecycle = new grit.core.store.InMemoryLifecycleStore
    val principals = new grit.core.store.InMemoryPrincipals

    /** The openings whose placements the last [[run]] waited for. */
    // Replaced whole by `run`, which the test calls on its one thread; read by its assertions.
    @caps.unsafe.untrackedCaptures
    var waited: Vector[grit.core.stitch.Opening] = Vector.empty

    /** The turn run, asking `classifier`, its placements made at once as its own workflow
      * would make them.
      */
    def run(classifier: Classifier^): (InMemoryDurable, String) = {
      val durable = new InMemoryDurable
      val placements = new grit.core.stitch.InMemoryPlacements(
        classifier,
        grit.core.stitch
          .StitchReads(entries, conversations, stitches, NoSearch, principals),
        FakeDb,
        Tuning.Default,
        StitchedAt.plusSeconds(60)
      )
      val hosted = TurnHosting(
        conversations,
        Prompts,
        ToolSets,
        new grit.core.edge.InMemoryEdges,
        new grit.core.edge.InMemoryEdges,
        new grit.core.store.InMemoryVoiceStore,
        LocalAsker
      )
      val done = durable.run(turn.workflowId)(
        turnBodyWith(
          entries,
          new Scripted((_, _) =>
            Right(
              Message.Assistant(
                Vector(AssistantBlock.Text("It is a real question.")),
                StopReason.EndTurn,
                Usage(Tokens(10), Tokens(2), Tokens.Zero, None),
                "m"
              )
            )
          ),
          new Before(entries),
          new InMemoryUsageLedger,
          classifier,
          stitching = TurnStitching(
            stitches,
            NoSearch,
            Tuning.Default,
            grit.act.phase.Placing.Env(entries, conversations, FakeDb, placements, new NoWait)
          ),
          hosted = hosted
        )
      )
      waited = placements.waited
      (durable, done)
    }
  }

  /** A Slack thread working in `github`, whose turns a recipe shapes by the `repo` source
    * that `github` supplies: what the `weigh` step and its histories run over.
    */
  object Sourced {
    import scala.collection.immutable.VectorMap

    import grit.core.context.Width
    import grit.core.id.{CorpusName, QuestionName}
    import grit.core.place.Service
    import grit.core.recipe.{ByFocus, Offering, Shaping, TurnRecipe}
    import grit.core.triage.{Corpora, Corpus, InMemoryTriageStore, TriageStore}

    val github: Service =
      Service.of("github").fold(e => throw new java.lang.AssertionError(e), identity)

    val repo: CorpusName =
      CorpusName.of("repo").fold(e => throw new java.lang.AssertionError(e), identity)

    val knowledge: Corpora = Corpora
      .of(Vector(Corpus(repo, "the repository", Place.Everywhere, Some(github))))
      .fold(n => throw new java.lang.AssertionError(n), identity)

    /** A heard turn offered `github`'s tools only when `repo` reads at least 0.2. */
    val recipe = TurnRecipe(
      ByFocus.both(Shaping(Width.Deployed, Offering.BySource(Probability.clamped(0.2)))),
      TurnRecipe.Shipped.addressed
    )

    /** Triage's tags for a root whose `repo` source reads `p`. */
    def repoReads(p: Double): Tags.Weighed =
      Tags.Weighed(
        VectorMap(QuestionName.per(Tags.V2.sourcePrefix, repo) -> Answer.YesNo(p)),
        "jev",
        Usage.Zero
      )

    /** A Slack thread working in `github`, whose edge advertises `github_search`; its turn
      * rooted on a message `heard` or said to grit, triage having kept `kept` for it when heard,
      * and a message said to grit weighed as `asked` says, offered by `addressed`, with the
      * sources of `sources`.
      */
    final class Thread(
        heard: Boolean,
        kept: Option[Tags],
        addressed: Offering = TurnRecipe.Shipped.addressed.offering,
        asked: Either[grit.core.triage.Weighing.Unweighed, grit.core.triage.Weighing.Weighed] =
          Right(
            grit.core.triage.Weighing.Weighed(repoReads(0.1), grit.core.message.Tokens(321))
          ),
        sources: Corpora = knowledge
    ) {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn: TurnRef =
        if (heard) hear(entries, "someone should look at the repo") else say(entries, "look at it")
      val root =
        EntryId(if (heard) "heard:someone should look at the repo" else "in:look at it")
      val triage = new InMemoryTriageStore(entries, NoPeriods)
      val asks = new Calls
      val ledger = new InMemoryUsageLedger
      kept.foreach(t => triage.record(root, t, Instant.EPOCH)(using TestTx.fake))
      val edge = new Served(new InMemoryEdges, durable, _ => Serve.Never, github.place)
      edge.advertise(
        Hosted
          .advertised(
            ToolSet.Entry(
              ToolName("github_search"),
              "Searches GitHub.",
              ujson.Obj("type" -> "object"),
              false,
              Retry.Rerun
            )
          )
          .toVector
      )

      def body(store: TriageStore)(id: WorkflowId)(using grit.core.durable.Durable^): String =
        hostedBody(
          entries,
          new RecordingProvider,
          edge,
          hosted = Vector.empty,
          from = Origin.Slack("T1", "C1", "1.0"),
          worksIn = Vector(WorksIn(Place.Everywhere, github)),
          recipe = recipe.copy(addressed = Shaping(Width.Deployed, addressed)),
          knowledge = sources,
          weighing = TurnWeighing(store, new Weighs(asked, asks)),
          ledger = ledger
        )(id)

      def run(store: TriageStore = triage): String = durable.run(turn.workflowId)(body(store))

      /** The tools its `offer` step recorded the turn was offered, by name. */
      def offered: Vector[String] =
        durable
          .history(turn.workflowId)
          .collectFirst {
            case InMemoryDurable.Step("offer", InMemoryDurable.Outcome.Output(text)) =>
              text
          }
          .flatMap(TurnJournal.recordedOffer.decode(_).toOption)
          .flatMap(_.toOption)
          .flatMap(r => ToolSets.get(r.tools)(using TestTx.fake).toOption)
          .toVector
          .flatMap(_.tools.map(t => ToolName.value(t.name)))

      /** The `weigh` step's recorded output, when it ran. */
      def weighed: Option[String] = durable.history(turn.workflowId).collectFirst {
        case InMemoryDurable.Step("weigh", InMemoryDurable.Outcome.Output(text)) => text
      }
    }
  }

  private val ana = TestAccounts.account("task:ana-delegating")

  /** A reply calling `delegate` with each of `args`, then, on every later call, answering
    * `done`.
    */
  def delegating(args: ujson.Value*): Scripted =
    new Scripted((_, n) =>
      Right(
        if (n == 0)
          Message.Assistant(
            args.zipWithIndex
              .map((a, i) => AssistantBlock.ToolCall(ToolCallId(s"d$i"), "delegate", a))
              .toVector,
            StopReason.ToolUse,
            Usage(Tokens(10), Tokens(2), Tokens.Zero, Some(BigDecimal("0.001"))),
            "m"
          )
        else said("done")
      )
    )

  /** A model answering its calls with `replies` in turn, then with the last. */
  def replying(replies: String*): Scripted =
    new Scripted((_, n) => Right(said(replies.lift(n).orElse(replies.lastOption).getOrElse(""))))

  /** [[scholars]]' type requiring `requires` of its brief. */
  def scholarsAt(requires: Integrity): Spawnable =
    scholars.declared.byType.values.headOption
      .flatMap(s =>
        grit.core.agent.Subagent
          .of(s.agent, s.persona, s.ladder, s.tools, s.spendCap, requires)
          .flatMap(r => grit.core.agent.Subagents.of(Vector(r)))
          .toOption
      )
      .fold(scholars)(Spawnable.of(_, (_, _) => Vector.empty, Set.empty))

  /** A parent's conversation of `origin` in an in-memory inbox under `budget`, begun by a
    * message of `by`'s, run in `durable`, offered `subagents`: each child it spawns, and each
    * next turn findings begin, is run at once by `child`, unless `children` is false, and rings
    * its parent or its waiter; the first read of a child's end dies when `crashing`, and the
    * first read of its reply when `crashingAtReply`, and the first next turn begun once it is
    * when `crashingAtNext`.
    */
  private[turn] final class Parenting(
      val durable: InMemoryDurable,
      child: Scripted,
      val origin: Origin = Origin.Task("delegating", "parent"),
      children: Boolean = true,
      crashing: Boolean = false,
      crashingAtReply: Boolean = false,
      crashingAtNext: Boolean = false,
      subagents: Spawnable = scholarsAt(Integrity.Outside),
      budget: grit.core.spend.Budget = grit.core.spend.Budget(java.time.ZoneOffset.UTC, None),
      by: Account = ana,
      workspace: Place = Place.Everywhere,
      visibility: grit.core.visibility.Visibility = grit.core.visibility.Visibility.Shipped
  ) extends caps.SharedCapability {
    val inbox: InMemoryInbox = InMemoryInbox.fresh(budget = budget, visibility = visibility)

    /** The edge serving `workspace`, advertising [[hostedTools]], answering each call at once. */
    val edge: Served = {
      val served = new Served(
        new grit.core.edge.InMemoryEdges,
        durable,
        _ => Serve.Now(grit.core.tool.Outcome.Done("read")),
        workspace
      )
      served.advertise(hostedTools)
      served
    }
    val parent: TurnRef = inbox
      .ingest(origin, SourceId("p"), Message.User("look it up"), by, None)
      .fold(e => throw new java.lang.AssertionError(e), identity)
    // The parent runs, so a child's ring reaches it.
    inbox.started = Vector(parent)

    // Written only by the turn's steps, which run on the test's one thread.
    @caps.unsafe.untrackedCaptures
    var made: Vector[TurnRef] = Vector.empty
    @caps.unsafe.untrackedCaptures
    private var dying: Boolean = crashing
    @caps.unsafe.untrackedCaptures
    private var dyingAtReply: Boolean = crashingAtReply
    @caps.unsafe.untrackedCaptures
    private var dyingAtNext: Boolean = crashingAtNext

    /** The types the deployment declares now: `subagents`, until a test redeploys it. */
    @caps.unsafe.untrackedCaptures
    var deployed: Spawnable = subagents

    private def originOf(turn: TurnRef): Option[Origin] =
      inbox.conversations.all.find(_.id == turn.conversationId).map(_.origin)

    val spawns: SpawnInbox^{this} = new ForwardingSpawnInbox(inbox) {
      override def spawned(
          o: Origin.Spawned,
          agent: AgentType,
          brief: String,
          spendCap: SpendCap,
          believed: Integrity,
          classification: Label
      ): Either[InboxError, TurnRef] =
        inbox.spawned(o, agent, brief, spendCap, believed, classification).map { c =>
          if (children && !made.contains(c)) {
            made = made :+ c
            runs(c, o)
          }
          c
        }
      override def sentBack(
          run: TurnRef,
          findings: WentOn.Findings,
          by: Account,
          believed: Integrity,
          classification: Label,
          waiter: Option[TurnRef]
      ): Either[InboxError, NextTurn] =
        inbox.sentBack(run, findings, by, believed, classification, waiter).map {
          case next @ NextTurn.Started(t) =>
            if (children && !made.contains(t)) {
              made = made :+ t
              originOf(t).foreach(runs(t, _))
            }
            if (dyingAtNext) { dyingAtNext = false; throw new InMemoryDurable.Crash }
            next
          case other => other
        }
      override def ended(c: TurnRef): Either[InboxError, Option[TurnEnding]] =
        if (dying) { dying = false; throw new InMemoryDurable.Crash }
        else inbox.ended(c)
      override def reply(c: TurnRef)(using Tx^) =
        if (dyingAtReply) { dyingAtReply = false; throw new InMemoryDurable.Crash }
        else inbox.reply(c)
      override def returned(c: TurnRef, ending: TurnEnding): Either[InboxError, Unit] =
        inbox.returned(c, ending).map { _ =>
          // The turn the inbox rang: the child's parent, or the waiter its note names.
          inbox.returns.find(_._2 == c).foreach { (to, _, _) =>
            durable.send(to.workflowId, SpawnInbox.topic(c), TurnEnding.word(ending))
          }
        }
    }

    /** `turn` of the run of `from` run by `child`, and kept as ended as its workflow returned. */
    private def runs(turn: TurnRef, from: Origin): Unit =
      inbox.finish(turn, None, durable.run(turn.workflowId)(body(child, from)))

    /** A turn's body over the inbox's stores, its model `provider`, its conversation `from`. */
    def body(provider: Scripted, from: Origin)(id: grit.core.id.WorkflowId)(using
        grit.core.durable.Durable^
    ): String =
      spawnedBody(
        inbox.entries,
        provider,
        edge,
        new Files(Map.empty),
        deployed,
        from,
        ledger = inbox.ledger,
        conversations = inbox.conversations,
        spawns = spawns,
        principals = inbox.principals
      )(id)

    /** The parent's turn run with `provider` as its model. */
    def run(provider: Scripted): String = durable.run(parent.workflowId)(body(provider, origin))

    /** A turn of `in`'s conversation, begun by `by`'s message `source`, run with `provider` as
      * its model.
      */
    def turn(provider: Scripted, source: String, in: Origin = origin): TurnRef = {
      val turn = inbox
        .ingest(in, SourceId(source), Message.User("and now"), by, None)
        .fold(e => throw new java.lang.AssertionError(e), identity)
      inbox.started = inbox.started :+ turn
      val _ = durable.run(turn.workflowId)(body(provider, in))
      turn
    }

    /** The name of the run `turn` spawned first, as its origin keeps it. */
    def named(turn: TurnRef): String =
      inbox.conversations.all
        .collectFirst {
          case c @ grit.core.store.Conversation(_, Origin.Spawned(p, name, _), _, _, _)
              if p == turn =>
            grit.core.place.WorkName.value(name)
        }
        .getOrElse("none")

    /** The turns of the conversation of the run `turn` spawned first. */
    def runTurns(turn: TurnRef): Vector[TurnRef] =
      inbox.conversations.all
        .collectFirst {
          case grit.core.store.Conversation(id, Origin.Spawned(p, _, _), _, _, _) if p == turn =>
            id
        }
        .toVector
        .flatMap(id => made.filter(_.conversationId == id))

    /** What each call the parent's conversation kept came to, as its model was shown it. */
    def results: Vector[String] = resultsOf(parent)

    /** What each call `turn`'s conversation kept came to, as its model was shown it. */
    def resultsOf(turn: TurnRef): Vector[String] = {
      given Tx = TestTx.fake
      inbox.entries.list(turn.conversationId).toOption.toVector.flatten.collect {
        case Entry(_, _, _, _, _, Payload.Result(result, _), _, _) => result.content
      }
    }

    /** The parent's steps of its first call, as a watcher is shown them. */
    def steps: Vector[String] = stepsOf(parent)

    /** `turn`'s steps of its first call, as a watcher is shown them. */
    def stepsOf(turn: TurnRef): Vector[String] =
      Turn.Step
        .named(durable.recordedSteps(turn.workflowId))
        .filter(_.startsWith("call:0:0"))

    /** What each call the parent's conversation kept is believed at, in order. */
    def believed: Vector[Integrity] = {
      given Tx = TestTx.fake
      inbox.entries.list(parent.conversationId).toOption.toVector.flatten.collect {
        case e @ Entry(_, _, _, _, _, Payload.Result(_, _), _, _) => e.integrity
      }
    }

    /** What the parent's first entry is believed at. */
    def rooted: Option[Integrity] = {
      given Tx = TestTx.fake
      inbox.entries.ofTurn(parent).toOption.flatMap(_.headOption).map(_.integrity)
    }

    /** The children the inbox keeps. */
    def kept: Int =
      inbox.conversations.all.count(_.origin.isInstanceOf[Origin.Spawned])
  }

}
