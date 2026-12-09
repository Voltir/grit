package grit.act.moves

import java.io.{ByteArrayInputStream, InputStream}
import java.time.{Instant, ZoneOffset}

import grit.act.phase.SpawnEnv
import grit.core.act.MovesFixtures.{
  Answering,
  Dream,
  FakeDb,
  Judged as Spent,
  Judging,
  PerChar,
  Summary
}
import grit.core.act.{
  Acting,
  ActsFor,
  Allowance,
  Dreaming,
  Gates,
  Keeping,
  MoveError,
  MoveLimits,
  Moves
}
import grit.core.classify.{Answer as Judged, Answers, Classifier, ClassifierError, Question}
import grit.core.clock.SetClock
import grit.core.document.{
  DocLabel,
  DocWeight,
  Document,
  DocumentKeeper,
  DocumentSearch,
  DocumentTerms,
  InMemoryDocuments
}
import grit.core.durable.{Flow, Flows, InMemoryDurable}
import grit.core.edge.Advert
import grit.core.edge.{
  EdgeDirectory,
  InMemoryEdges,
  Registration,
  RequestState,
  ToolRequest,
  ToolRequests
}
import grit.core.files.{
  FileArea,
  FileItem,
  FileOrigin,
  Files,
  Formats,
  InMemoryFileCatalog,
  InMemoryPieces,
  Incoming,
  KeptPiece,
  NoFiles,
  PagedText,
  PieceKeeper,
  PieceSearch,
  PutKey
}
import grit.core.host.TempBlobs
import grit.core.id.{
  CallSlot,
  ConversationId,
  EdgeName,
  FileHandle,
  JobName,
  PluginName,
  PrincipalId,
  ScheduleId,
  TurnRef,
  TurnSeq
}
import grit.core.identity.Principal
import grit.core.inbox.InMemoryInbox
import grit.core.job.{InMemorySchedules, Schedule, ScheduleStore}
import grit.core.message.{Message, SpendCap, StopReason}
import grit.core.need.Needs
import grit.core.place.Place
import grit.core.provider.{ModelRequest, Models}
import grit.core.speech.{Speaking, Unprompted}
import grit.core.spend.{Budget, DailyCap, Day, Spend, Spending, TurnSpend}
import grit.core.stitch.StrandWorld
import grit.core.store.{Askers, InMemoryToolSets, InMemoryUsageLedger, Jot, StoreError, TestJot, Tx}
import grit.core.tool.{Outcome, Retry, ToolSet}
import grit.core.visibility.{
  Cap,
  Clearance,
  Cleared,
  Compartments,
  Integrity,
  Label,
  Party,
  Provenance,
  Readers,
  Recorded,
  RoomLabels,
  Visibility
}
import grit.dbos.sql.TestTx

/** [[MovesContract]] against [[DurableMoves]], over [[InMemoryDurable]] and core's in-memory
  * stores, with a live edge at [[MovesContract.Probe]] that answers each request as it is sent.
  */
object DurableMovesTests extends MovesContract {

  def within[A <: caps.Pure](
      limits: MoveLimits,
      broken: Boolean,
      shapes: Vector[ujson.Value],
      judgment: Either[ClassifierError, Judged],
      integrity: Integrity
  )(use: Moves^ -> A): A = {
    val w = new MovesWorld(broken, MovesContract.Floor, integrity)
    w.run(limits, shapes, new Each(judgment))(use)
  }

  /** A classifier answering `judgment` to every question it is asked, at [[Spent]]'s cost, or
    * failing with its `Left`.
    */
  private final class Each(judgment: Either[ClassifierError, Judged]) extends Classifier {
    protected def answer(
        state: ujson.Value,
        questions: Vector[Question]
    ): Either[ClassifierError, Answers] =
      judgment.map(j => Answers(questions.map(_ => j), Spent, "test/judge"))
  }

  def keeping[A <: caps.Pure](limits: MoveLimits)(use: Keeping^ -> A): (A, Vector[Document]) = {
    val w = new MovesWorld(broken = false, MovesContract.Floor)
    val got = w.keeping(limits)(use)
    val docs = w.keeper
      .newest(Int.MaxValue)(using TestTx.fake(Clearance.of(MovesContract.Floor)))
      .fold(e => throw new java.lang.AssertionError(s"$e"), identity)
    (got, docs)
  }

  def booking(limits: MoveLimits, owns: JobName -> Boolean)(
      use: Keeping^ -> Vector[Either[MoveError, ScheduleId]]
  ): (Vector[Either[MoveError, ScheduleId]], Vector[Option[Schedule]]) = {
    val w = new MovesWorld(broken = false, MovesContract.Floor)
    val got = w.keeping(limits, owns = owns)(use)
    val read = got.collect { case Right(id) =>
      w.schedules
        .read(id)(using TestTx.fake(Clearance.of(MovesContract.Floor)))
        .fold(e => throw new java.lang.AssertionError(s"$e"), identity)
    }
    (got, read)
  }

  def delegating[A <: caps.Pure](
      limits: MoveLimits,
      inbox: InMemoryInbox,
      principal: PrincipalId
  )(use: Moves^ -> A): A = {
    val w = new MovesWorld(broken = false, inbox = inbox, principal = Some(principal))
    w.run(limits, Vector(), new Judging())(use)
  }

  def piecing[A <: caps.Pure](limits: MoveLimits, formats: Formats)(
      use: (Keeping^, FileHandle) -> A
  ): (A, Vector[KeptPiece]) = {
    val w = new MovesWorld(broken = false, MovesContract.Floor)
    TempBlobs.around { blobs =>
      val area = new FileArea(new InMemoryFileCatalog, blobs, w.jot, w.clock, formats)
      val file = area
        .put(
          PutKey.read("tool:test:0:1"),
          MovesContract.Policy,
          Some("application/pdf"),
          FileOrigin(EdgeName("drive"), "policy", Some("7"), MovesWorld.Start),
          FileItem(Provenance(MovesContract.Here, Integrity.Member), Readers.AtPlace),
          new Given(PagedText.bytes(MovesContract.Pages*))
        )(_ => ())
        .fold(e => throw new java.lang.AssertionError(e.message), _._1.handle)
      val got = w.keeping(limits, w.keeper, area)(m => use(m, file))
      (
        got,
        w.pieces.current(MovesWorld.Notes)(using TestTx.fake(Clearance.of(MovesContract.Floor)))
      )
    }
  }

  def occasioning[A <: caps.Pure](
      limits: MoveLimits,
      inbox: InMemoryInbox,
      documents: InMemoryDocuments,
      rooms: Recorded,
      speaking: Speaking,
      refusing: Option[String]
  )(use: Keeping^ -> A): A =
    new MovesWorld(
      broken = false,
      MovesContract.Floor,
      documents = documents,
      recorded = rooms,
      inbox = inbox,
      speaking = speaking,
      refusing = refusing
    ).keeping(limits)(use)

  /** `bytes`, as a source gives them. */
  private final class Given(bytes: Vector[Byte]) extends Incoming {
    // Each byte as the one character ISO-8859-1 encodes back to it.
    private val latin = bytes.map(b => (b & 0xff).toChar).mkString
    def declared: Option[Long] = Some(bytes.size.toLong)
    def read[A](body: InputStream^ => A): Either[String, A] =
      Right(body(new ByteArrayInputStream(latin.getBytes("ISO-8859-1"))))
  }

  def dreaming[A <: caps.Pure](
      limits: MoveLimits,
      world: StrandWorld,
      integrity: Integrity,
      shelves: MovesContract.Shelves
  )(
      use: Dreaming^ -> A
  ): (A, Vector[(String, Vector[String])]) = {
    val w =
      new MovesWorld(broken = false, MovesContract.Floor, integrity, documents = shelves.documents)
    val (got, requests) = w.dreaming(limits, world, shelves.needs)(use)
    (got, requests.map(r => (r.system, r.messages.collect { case Message.User(t) => t })))
  }

  def sorting[A <: caps.Pure](
      limits: MoveLimits,
      world: StrandWorld,
      integrity: Integrity,
      shelves: MovesContract.Shelves
  )(
      use: Dreaming^ -> A
  ): (A, Vector[(ujson.Value, Vector[Question])]) = {
    val w =
      new MovesWorld(broken = false, MovesContract.Floor, integrity, documents = shelves.documents)
    val judging = new Judging()
    val (got, _) = w.answering(
      limits,
      world,
      shelves.needs,
      MovesContract.Answer,
      judging,
      DurableMoves.Within
    )(use)
    (got, judging.states.zip(judging.asked))
  }

  def declassifying[A <: caps.Pure](
      limits: MoveLimits,
      shelves: MovesContract.Shelves,
      rewrite: String,
      leaks: Vector[Vector[Double]],
      stop: StopReason,
      retry: Option[String]
  )(use: Dreaming^ -> A): (A, Vector[ModelRequest]) = {
    val w = new MovesWorld(
      broken = false,
      MovesContract.Declassing,
      Integrity.Authority,
      documents = shelves.documents,
      compartments = MovesContract.Declared,
      pieces = shelves.pieces
    )
    val judging = new Judging(
      leaks.map(ls => Right(Answers(ls.map(Judged.YesNo(_)), Spent, "test/judge")))
    )
    w.answering(
      limits,
      new StrandWorld,
      shelves.needs,
      rewrite,
      judging,
      DurableMoves.Within,
      stop,
      retry.toVector
    )(use)
  }
}

/** A world for [[DurableMoves]]: a turn whose asker is grit, a model answering
  * [[MovesContract.Answer]], a classifier answering each question of its kind
  * (`grit.core.act.MovesFixtures.Judging`), an edge at [[MovesContract.Probe]] advertising
  * [[MovesContract.Tool]] that claims, answers `answer` (done, [[MovesContract.Read]]) and rings
  * each request as it is written, and the documents of [[MovesWorld.Notes]]. Its every
  * transaction and read is opened at `floor`, and [[MovesContract.Probe]], its summary model and
  * its classifier are cleared for `floor` (the classifier for `judgedAt`, when given); what is
  * said at its places is capped by `capped`
  * ([[MovesContract.Probe]]'s at [[MovesContract.ProbeOutput]]). When `broken`, the day's spend
  * cannot be read, and the acting's allowance is daily, so every ask's admission fails. Its run
  * starts believed at `integrity`, and its places are labelled by `rooms`, beside what
  * `recorded` holds of them; its pieces, kept by its piece moves and read by its declassifies,
  * are in `pieces`; its keeping runs' occasions are recorded in `inbox`, decided under
  * `speaking` with no cap, and each turn drafted started there unless the start refuses with
  * `refusing` ([[occasioning]]).
  */
final class MovesWorld(
    broken: Boolean,
    floor: Label = Label.Public,
    integrity: Integrity = Integrity.Authority,
    capped: Vector[Cap] = Vector(Cap(MovesContract.Probe.place, MovesContract.ProbeOutput)),
    answer: Outcome = Outcome.Done(MovesContract.Read),
    rooms: RoomLabels = RoomLabels.Public,
    val documents: InMemoryDocuments = new InMemoryDocuments,
    compartments: Compartments = Compartments.Shipped,
    val pieces: InMemoryPieces = new InMemoryPieces,
    judgedAt: Option[Label] = None,
    recorded: Recorded = Recorded.Empty,
    inbox: InMemoryInbox = InMemoryInbox.fresh(),
    speaking: Speaking = Speaking.Off,
    refusing: Option[String] = None,
    spendCap: Option[SpendCap] = None,
    principal: Option[PrincipalId] = None
) extends caps.SharedCapability {
  import MovesContract.*
  import MovesWorld.*

  private val visibility: Visibility =
    Visibility
      .of(
        compartments,
        rooms,
        Vector.empty,
        Vector.empty,
        Vector(
          Cleared(Party.Service(Probe), floor),
          // The world's summary model is cleared for what it knows.
          Cleared(Party.of(Summary).getOrElse(sys.error("no upstream")), floor),
          Cleared(Party.of(Dream).getOrElse(sys.error("no upstream")), floor),
          // The world's classifier is cleared for what it knows, unless `judgedAt` says less.
          Cleared(
            Party.Service(grit.core.classify.TestClassifiers.Service),
            judgedAt.getOrElse(floor)
          )
        ),
        caps = capped
      )
      .fold(r => throw new java.lang.AssertionError(r.toString), identity)
  val durable: InMemoryDurable =
    new InMemoryDurable(resolve = _ => Clearance.of(floor), visibility = visibility)
  val edges: InMemoryEdges = new InMemoryEdges
  val ledger: InMemoryUsageLedger = new InMemoryUsageLedger
  val toolSets: InMemoryToolSets = new InMemoryToolSets
  val clock: SetClock = new SetClock(Start)
  private val edge: Registration = edges.register(Set(Probe.place))

  {
    val set = ToolSet
      .of(Vector(ToolSet.Entry(Tool, "Reads a path.", Schema, asks = false, Retry.Rerun)))
      .fold(d => throw new java.lang.AssertionError(d.toString), identity)
    val _ = toolSets.keep(set)(using TestTx.fake)
    edges.advertiseAs(edge, Probe.place, set, Vector.empty)
  }

  /** `edges`, but each request is claimed, answered [[MovesContract.Read]] and its workflow
    * rung as it is written.
    */
  private object answering extends ToolRequests, EdgeDirectory {
    def dispatch(requests: Vector[ToolRequest])(using Tx^): Either[StoreError, Unit] = {
      val sent = edges.dispatch(requests)
      requests.foreach { q =>
        if (edges.claimAs(edge, q) && edges.answerAs(edge, q.slot, answer))
          durable.send(q.slot.turn.workflowId, q.slot.key, "rang")
      }
      sent
    }
    def settle(slot: CallSlot)(using Tx^): Either[StoreError, RequestState] = edges.settle(slot)
    def abandon(slot: CallSlot)(using Tx^): Either[StoreError, RequestState] = edges.abandon(slot)
    def answered(slot: CallSlot)(using Tx^): Either[StoreError, Option[Outcome]] =
      edges.answered(slot)
    def made(slot: CallSlot)(using Tx^): Either[StoreError, Boolean] = edges.made(slot)
    def serving(place: Place)(using Tx^): Either[StoreError, Option[Advert]] = edges.serving(place)
  }

  private val spending: Spending = if (broken) Unreadable else ledger

  /** The schedules its moves book. */
  val schedules: InMemorySchedules = new InMemorySchedules()

  def env(models: Models^, classifier: Classifier^ = new Judging()): MovesEnv^ =
    MovesEnv(
      MoveRecords(
        ledger,
        spending,
        answering,
        answering,
        toolSets,
        principal.fold[ScheduleStore](schedules)(new OneSchedule(_)),
        GritAsks,
        PerChar,
        documents.savepoints
      ),
      models,
      grit.core.classify.TestClassifiers.cleared(classifier),
      new FakeDb(Clearance.of(floor), visibility, recorded),
      clock
    )

  /** The acting of [[Turn]]: its asker's, closed, admitted, or daily under a cap when
    * `broken`, or held to `spendCap` when given, starting at `integrity`.
    */
  val acting: Acting = Acting(
    Turn,
    principal.fold(ActsFor.Asker)(_ => ActsFor.Scheduled(Delegating)),
    spendCap.fold(
      if (broken) Allowance.Daily(Budget(ZoneOffset.UTC, DailyCap.of("1").toOption))
      else Allowance.Admitted
    )(Allowance.Capped(_)),
    Gates.Closed,
    integrity
  )

  /** What `use` returns over [[Turn]]'s moves within `limits`, its workflow run once, a JSON
    * ask's model replying each of `shapes` in turn (`Answering`'s), a judgment asked of
    * `classifier`, and its program declaring `declared`.
    */
  def run[A <: caps.Pure](
      limits: MoveLimits,
      shapes: Vector[ujson.Value] = Vector(),
      classifier: Classifier^ = new Judging(),
      declared: Vector[Flow.Node] = DurableMoves.Within
  )(use: Moves^ -> A): A = {
    val models = new Answering(Answer, shapes = shapes)
    val moving = MovesWorld.moves(acting, limits, declared)(use)
    var out: Option[A] = None
    durable.run(Turn.workflowId) { _ =>
      out = Some(Flows.run(moving, kept(models, classifier = classifier), ()).merge)
      "done"
    }
    out.getOrElse(throw new java.lang.AssertionError("the workflow did not run"))
  }

  /** [[Notes]]' documents as it writes them. */
  val keeper: DocumentKeeper = documents.keeper(Notes, NotesTerms)

  /** Short write transactions, each opened at `floor`. */
  val jot: Jot = TestJot(() => Clearance.of(floor), visibility)

  /** What its keeping runs' occasions are made with, as its doc says. */
  def occasioning: Occasioning^{this} =
    Occasioning(
      inbox,
      inbox.speech,
      Unprompted(
        speaking,
        Budget(ZoneOffset.UTC, None),
        turn => refusing.toLeft(()).flatMap(_ => inbox.startTurn(turn).left.map(_.toString))
      )
    )

  /** [[env]], and a keeping job's: piece moves reading `files` and writing through [[jot]]. */
  /** Where its runs of work are started and read: [[MovesContract.Coders]]' runs, in `inbox`,
    * [[MovesContract.Scratch]] served.
    */
  def spawning: SpawnEnv^{this} =
    SpawnEnv(inbox, Coders, inbox.conversations, Set(Scratch), edges)

  /** [[env]], and a job's: piece moves reading `files` and writing through [[jot]], judgments
    * asked of `classifier`.
    */
  def kept(
      models: Models^,
      files: Files^ = MovesWorld.Fileless,
      classifier: Classifier^ = new Judging()
  ): KeepingEnv^ =
    KeepingEnv(env(models, classifier), files, jot, occasioning, spawning)

  /** What `use` returns over [[Turn]]'s moves within `limits`, keeping [[Notes]]' documents
    * through `keeper` and its pieces in [[pieces]], read from `files`, its workflow run once.
    */
  def keeping[A <: caps.Pure](
      limits: MoveLimits,
      keeper: DocumentKeeper = keeper,
      files: Files^ = MovesWorld.Fileless,
      owns: JobName -> Boolean = (_: JobName) => true
  )(
      use: Keeping^ -> A
  ): A = {
    val models = new Answering(Answer)
    val keeps =
      MovesWorld.keeps(acting, limits, keeper, pieces.keeper(Notes, PieceKeeper.Bound), owns)(use)
    var out: Option[A] = None
    durable.run(Turn.workflowId) { _ =>
      out = Some(Flows.run(keeps, kept(models, files), ()).merge)
      "done"
    }
    out.getOrElse(throw new java.lang.AssertionError("the workflow did not run"))
  }

  /** As [[keeping]], its moves also scanning `world`'s strands and `needs` and summarising
    * what they said; and every request its model was sent, in order.
    */
  def dreaming[A <: caps.Pure](
      limits: MoveLimits,
      world: StrandWorld,
      needs: Needs = Needs.over(MovesWorld.Notes, Vector.empty)
  )(
      use: Dreaming^ -> A
  ): (A, Vector[ModelRequest]) =
    answering(limits, world, needs, Answer, new Judging(), DurableMoves.Within)(use)

  /** As [[dreaming]], its text asks answered `answer`, from the second the next of `later` (the
    * last again), stopping as `stop` says, its judgments by `classifier`, and its program
    * declaring `declared`.
    */
  def answering[A <: caps.Pure](
      limits: MoveLimits,
      world: StrandWorld,
      needs: Needs,
      answer: String,
      classifier: Classifier^,
      declared: Vector[Flow.Node],
      stop: StopReason = StopReason.EndTurn,
      later: Vector[String] = Vector()
  )(
      use: Dreaming^ -> A
  ): (A, Vector[ModelRequest]) = {
    val models = new Answering(answer, stop = stop, later = later)
    val dreams =
      MovesWorld.dreams(acting, limits, keeper, world, needs, documents, declared, pieces)(use)
    var out: Option[A] = None
    durable.run(Turn.workflowId) { _ =>
      out = Some(
        Flows
          .run(
            dreams,
            KeepingEnv(env(models, classifier), MovesWorld.Fileless, jot, occasioning, spawning),
            ()
          )
          .merge
      )
      "done"
    }
    (out.getOrElse(throw new java.lang.AssertionError("the workflow did not run")), models.requests)
  }
}

object MovesWorld {

  /** As [[keeps]], keeping its pieces in a keeper of its own that `pieces` does not read; its
    * moves also scanning `world`'s strands and `needs`, reading `pieces`, and summarising what
    * they said.
    */
  def dreams[A <: caps.Pure](
      acting: Acting,
      limits: MoveLimits,
      keeper: DocumentKeeper,
      world: StrandWorld,
      needs: Needs = Needs.over(Notes, Vector.empty),
      documents: DocumentSearch = new InMemoryDocuments,
      declared: Vector[Flow.Node] = DurableMoves.Within,
      pieces: PieceSearch = new InMemoryPieces
  )(use: Dreaming^ -> A): Flow[KeepingEnv, Unit, Nothing, A] =
    Flow.program[KeepingEnv, Unit, A]("moves", declared)(steps =>
      _ =>
        DurableMoves.dreaming(
          acting,
          limits,
          Notes,
          keeper,
          new InMemoryPieces().keeper(Notes, PieceKeeper.Bound),
          (_: JobName) => true,
          Dreaming.Reads(world.shelf, _ => needs, world.excerpts, documents, pieces)
        )(use)(using steps)
    )

  /** What `use` returns over the moves of `acting` within `limits`, as a job's program makes
    * them, declaring `declared`.
    */
  def moves[A <: caps.Pure](
      acting: Acting,
      limits: MoveLimits,
      declared: Vector[Flow.Node] = DurableMoves.Within
  )(use: Moves^ -> A): Flow[KeepingEnv, Unit, Nothing, A] =
    Flow.program[KeepingEnv, Unit, A]("moves", declared)(steps =>
      _ => DurableMoves.plain[A](acting, limits)(use)(using steps)
    )

  /** An area that keeps no file. */
  object Fileless extends NoFiles

  /** As [[moves]], its moves also keeping `keeper`'s documents and `pieces`' pieces. */
  def keeps[A <: caps.Pure](
      acting: Acting,
      limits: MoveLimits,
      keeper: DocumentKeeper,
      pieces: PieceKeeper = new InMemoryPieces().keeper(Notes, PieceKeeper.Bound),
      owns: JobName -> Boolean = (_: JobName) => true
  )(
      use: Keeping^ -> A
  ): Flow[KeepingEnv, Unit, Nothing, A] =
    Flow.program[KeepingEnv, Unit, A]("moves", DurableMoves.Within)(steps =>
      _ => DurableMoves.keeping(acting, limits, Notes, keeper, pieces, owns)(use)(using steps)
    )

  val Start: Instant = Instant.parse("2026-10-08T12:00:00Z")

  val Turn: TurnRef = TurnRef(ConversationId("c"), TurnSeq.First)

  /** The plugin whose documents a keep writes. */
  val Notes: PluginName =
    PluginName.of("notes").fold(e => throw new java.lang.AssertionError(e), identity)

  val NotesTerms: DocumentTerms =
    DocLabel
      .of("notes")
      .flatMap(
        DocumentTerms.of(_, DocWeight.Unscaled, scala.concurrent.duration.Duration(1, "day"), 10)
      )
      .fold(e => throw new java.lang.AssertionError(e), identity)

  val Schema: ujson.Value =
    ujson.Obj(
      "type" -> "object",
      "properties" -> ujson.Obj("path" -> ujson.Obj("type" -> "string"))
    )

  /** Every turn's asker is grit. */
  object GritAsks extends Askers {
    def of(turn: TurnRef)(using Tx^): Either[StoreError, Option[Principal]] =
      Right(Some(Principal.Grit))
  }

  object Unreadable extends Spending {
    def on(day: Day)(using Tx^): Either[StoreError, Spend] = Left(StoreError.DatabaseError("down"))
    def conversation(id: ConversationId)(using Tx^): Either[StoreError, Spend] =
      Left(StoreError.DatabaseError("down"))
    def turn(turn: TurnRef)(using Tx^): Either[StoreError, TurnSpend] =
      Left(StoreError.DatabaseError("down"))
  }
}
