package grit.act.moves

import java.time.{Instant, ZoneOffset}

import grit.act.phase.Spawning
import grit.core.act.ScriptedMoves.Replied
import grit.core.act.{
  Called,
  Delegated,
  Delegation,
  Dreaming,
  Keeping,
  MoveError,
  MoveLimits,
  Moves,
  MovesFixtures,
  ScriptedDreaming,
  ScriptedKeeping,
  ScriptedMoves
}
import grit.core.agent.WorkBrief
import grit.core.classify.{Answer as Judged, ClassifierError, Question, Request}
import grit.core.document.{Document, InMemoryDocuments}
import grit.core.files.{FileError, Files, Formats, InMemoryPieces, KeptPiece, Understood}
import grit.core.flow.TestTainted
import grit.core.id.{FileHandle, JobName, PrincipalId, ScheduleId, TurnRef}
import grit.core.identity.Account
import grit.core.inbox.{InMemoryInbox, SpawnInbox}
import grit.core.job.{InMemorySchedules, Schedule}
import grit.core.message.{AssistantBlock, Message, SpendCap, StopReason, Usage}
import grit.core.place.Service
import grit.core.provider.ModelRequest
import grit.core.speech.Speaking
import grit.core.spend.Budget
import grit.core.stitch.StrandWorld
import grit.core.tool.{Outcome, ToolName}
import grit.core.visibility.{Clearance, Integrity, Label, Recorded, Visibility}
import grit.dbos.sql.TestTx

/** [[MovesContract]] against `ScriptedMoves` and its keeping `ScriptedKeeping`, scripted with
  * the contract's world.
  */
object ScriptedMovesTests extends MovesContract {
  import MovesContract.*

  def within[A <: caps.Pure](
      limits: MoveLimits,
      broken: Boolean,
      shapes: Vector[ujson.Value],
      judgment: Either[ClassifierError, Judged],
      integrity: Integrity
  )(use: Moves^ -> A): A = use(scripted(limits, broken, shapes, judgment, integrity))

  def keeping[A <: caps.Pure](limits: MoveLimits)(use: Keeping^ -> A): (A, Vector[Document]) = {
    val moves =
      scripted(limits, broken = false, Vector(), Right(Judged.YesNo(Yes)), Integrity.Authority)
    (use(moves), moves.kept)
  }

  def booking(limits: MoveLimits, owns: JobName -> Boolean)(
      use: Keeping^ -> Vector[Either[MoveError, ScheduleId]]
  ): (Vector[Either[MoveError, ScheduleId]], Vector[Option[Schedule]]) = {
    val schedules = new InMemorySchedules()
    val asks: ModelRequest -> Either[MoveError, Replied[Message.Assistant]] =
      _ => Left(MoveError.Model("no ask"))
    val calls: (Service, ToolName, ujson.Obj) -> Either[MoveError, Called] =
      (_, _, _) => Left(MoveError.Model("no call"))
    val jsons: (String, Vector[Message]) -> Either[MoveError, Replied[ujson.Value]] =
      (_, _) => Left(MoveError.Model("no JSON"))
    val judgments: Request -> Either[MoveError, Replied[Vector[Judged]]] =
      _ => Left(MoveError.Model("no judgment"))
    val files: FileHandle -> Either[String, (String, Understood)] =
      h => Left(FileError.Gone(h, Files.Expiry).message)
    // Positional: a named argument would bind the defaults to untyped temporaries.
    val moves = new ScriptedKeeping(
      limits,
      Floor,
      MovesWorld.Notes,
      MovesWorld.NotesTerms,
      asks,
      calls,
      jsons,
      judgments,
      new InMemoryDocuments,
      Instant.EPOCH,
      Believed,
      Recorded.Empty,
      new InMemoryPieces,
      files,
      None,
      Visibility.Shipped,
      ScriptedKeeping.Occasions.Unscripted,
      schedules,
      owns
    )
    val got = use(moves)
    val read = got.collect { case Right(id) =>
      schedules
        .read(id)(using TestTx.fake(Clearance.of(Floor)))
        .fold(e => throw new java.lang.AssertionError(s"$e"), identity)
    }
    (got, read)
  }

  def delegating[A <: caps.Pure](
      limits: MoveLimits,
      inbox: InMemoryInbox,
      principal: PrincipalId
  )(use: Moves^ -> A): A = {
    val runs = new ScriptedMoves.Delegating {
      def delegate(asked: WorkBrief, believed: Integrity): Delegated =
        Delegation
          .forGrit(Some(principal))
          .flatMap(_ =>
            SpawnInbox
              .runOf(Coders, Set(Scratch), believed, asked)
              .flatMap(SpawnInbox.started(inbox, _, Account.Grit, FromPublic))
          )
          .fold(identity, s => standing(inbox, s.turn, s.as.spendCap))
    }
    val asks: ModelRequest -> Either[MoveError, Replied[Message.Assistant]] =
      _ => Left(MoveError.Model("no ask"))
    val calls: (Service, ToolName, ujson.Obj) -> Either[MoveError, Called] =
      (_, _, _) => Left(MoveError.Model("no call"))
    val jsons: (String, Vector[Message]) -> Either[MoveError, Replied[ujson.Value]] =
      (_, _) => Left(MoveError.Model("no JSON"))
    val judgments: Request -> Either[MoveError, Replied[Vector[Judged]]] =
      _ => Left(MoveError.Model("no judgment"))
    // Positional: a named argument would bind the defaults to untyped temporaries.
    use(new ScriptedMoves(limits, asks, calls, jsons, judgments, Integrity.Authority, runs))
  }

  /** How `child`, capped at `cap`, stands now in `inbox`, read at Public, as a delegate reads it. */
  private def standing(inbox: InMemoryInbox, child: TurnRef, cap: SpendCap): Delegated = {
    val tx = TestTx.fake(Clearance.of(Label.Public))
    inbox.ended(child) match {
      case Left(_) => Delegated.Failed(child, None)
      case Right(None) => Delegated.Unanswered(child)
      case Right(Some(ending)) =>
        (for {
          reply <- inbox.reply(child)(using tx)
          spent <- inbox.spent(child)(using tx)
        } yield Spawning.delegated(child, cap, ending, reply, spent, None))
          .fold(_ => Delegated.Failed(child, None), identity)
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
    use(
      new ScriptedKeeping(
        limits,
        Floor,
        MovesWorld.Notes,
        MovesWorld.NotesTerms,
        _ => Left(MoveError.Model("no ask scripted")),
        (_, _, _) => Right(Called.Failed("unadvertised")),
        (_, _) => Left(MoveError.Model("no ask scripted")),
        _ => Left(MoveError.Model("no judgment scripted")),
        documents,
        OccasionAt,
        Integrity.Authority,
        rooms,
        new InMemoryPieces,
        h => Left(FileError.Gone(h, Files.Expiry).message),
        None,
        Visibility.Shipped,
        ScriptedKeeping.Occasions(inbox, speaking, Budget(ZoneOffset.UTC, None), refusing)
      )
    )

  def piecing[A <: caps.Pure](limits: MoveLimits, formats: Formats)(
      use: (Keeping^, FileHandle) -> A
  ): (A, Vector[KeptPiece]) = {
    val file = FileHandle.read("f1").getOrElse(throw new java.lang.AssertionError("f1"))
    val moves = new ScriptedKeeping(
      limits,
      Floor,
      MovesWorld.Notes,
      MovesWorld.NotesTerms,
      _ => Left(MoveError.Model("no ask scripted")),
      (_, _, _) => Right(Called.Failed("unadvertised")),
      (_, _) => Left(MoveError.Model("no ask scripted")),
      _ => Left(MoveError.Model("no judgment scripted")),
      new InMemoryDocuments,
      Instant.EPOCH,
      Integrity.Authority,
      Recorded.Empty,
      new InMemoryPieces,
      h => if (h == file) Right((Policy, Paged)) else Left(FileError.Gone(h, Files.Expiry).message),
      Some(formats)
    )
    (use(moves, file), moves.pieced)
  }

  def dreaming[A <: caps.Pure](
      limits: MoveLimits,
      world: StrandWorld,
      integrity: Integrity,
      shelves: MovesContract.Shelves
  )(
      use: Dreaming^ -> A
  ): (A, Vector[(String, Vector[String])]) = {
    val shown = new Shown
    val moves = new ScriptedDreaming(
      limits,
      Floor,
      MovesWorld.Notes,
      MovesWorld.NotesTerms,
      Dreaming.Reads(
        world.shelf,
        _ => shelves.needs,
        world.excerpts,
        shelves.documents,
        shelves.pieces
      ),
      (system, messages) => {
        shown.add(system, messages.collect { case Message.User(t) => t })
        Right(Replied(Answered, Floor))
      },
      // Positional: a named argument lifts the capturing script into a val it cannot flow into.
      shelves.documents,
      Instant.EPOCH,
      integrity
    )
    (use(moves), shown.all)
  }

  def sorting[A <: caps.Pure](
      limits: MoveLimits,
      world: StrandWorld,
      integrity: Integrity,
      shelves: MovesContract.Shelves
  )(
      use: Dreaming^ -> A
  ): (A, Vector[(ujson.Value, Vector[Question])]) = {
    val sent = new Sent
    val moves = new ScriptedDreaming(
      limits,
      Floor,
      MovesWorld.Notes,
      MovesWorld.NotesTerms,
      Dreaming.Reads(
        world.shelf,
        _ => shelves.needs,
        world.excerpts,
        shelves.documents,
        shelves.pieces
      ),
      (_, _) => Right(Replied(Answered, Floor)),
      // Positional, as dreaming's.
      shelves.documents,
      Instant.EPOCH,
      integrity,
      Recorded.Empty,
      (_: ModelRequest) => Left(MoveError.Model("no text reply scripted")),
      (r: Request) => {
        sent.add(r.state, r.questions)
        Right(Replied(r.questions.map(MovesFixtures.fitting), Floor))
      }
    )
    (use(moves), sent.all)
  }

  /** Keeping within `limits` whose keeps keep [[MovesWorld.Notes]]' documents at
    * [[MovesContract.Floor]], scripted as [[within]] describes its world, its run believed at
    * `integrity`.
    */
  private def scripted(
      limits: MoveLimits,
      broken: Boolean,
      shapes: Vector[ujson.Value],
      judgment: Either[ClassifierError, Judged],
      integrity: Integrity
  ): ScriptedKeeping = {
    val replies = new Replies(shapes)
    val answer: Message.Assistant =
      Message.Assistant(Vector(AssistantBlock.Text(Answer)), StopReason.EndTurn, Usage.Zero, "m")
    new ScriptedKeeping(
      limits,
      Floor,
      MovesWorld.Notes,
      MovesWorld.NotesTerms,
      _ =>
        if (broken) Left(MoveError.Store("down"))
        else Right(Replied(answer, Floor)),
      (service, tool, _) =>
        if (service == Probe && tool == Tool)
          Right(
            Called.Done(
              TestTainted.at(grit.core.act.Answer(Read, Outcome.Stated.None), ProbeOutput),
              ProbeAt
            )
          )
        else Right(Called.Failed("unadvertised")),
      (_, _) =>
        if (broken) Left(MoveError.Store("down"))
        else Right(Replied(replies.next(), Floor)),
      request =>
        if (broken) Left(MoveError.Store("down"))
        else
          judgment.fold(
            e => Left(MoveError.Model(ScriptedMoves.unanswered(e))),
            j => Right(Replied(request.questions.map(_ => j), Floor))
          ),
      // Positional: a named argument here would bind the lambdas above to untyped temporaries.
      new InMemoryDocuments,
      Instant.EPOCH,
      integrity
    )
  }

  /** Each of `shapes` in turn, the last again once they run out; [[MovesContract.Answered]]
    * when there are none.
    */
  /** Each JSON ask's system text and user messages, in order. */
  private final class Shown {
    // Appended to by the fake's JSON script; one test's, read on its one thread.
    @caps.unsafe.untrackedCaptures
    var all: Vector[(String, Vector[String])] = Vector.empty

    def add(system: String, users: Vector[String]): Unit = all = all :+ (system, users)
  }

  /** Each judgment's state and questions, in order. */
  private final class Sent {
    // As `Shown`'s.
    @caps.unsafe.untrackedCaptures
    var all: Vector[(ujson.Value, Vector[Question])] = Vector.empty

    def add(state: ujson.Value, questions: Vector[Question]): Unit =
      all = all :+ (state, questions)
  }

  private final class Requests {
    // As `Shown`'s.
    @caps.unsafe.untrackedCaptures
    var all: Vector[ModelRequest] = Vector.empty

    def add(request: ModelRequest): Unit = all = all :+ request
  }

  private final class Replies(shapes: Vector[ujson.Value]) {
    // Counts the replies given; one test's, read on its one thread, so no other reader sees
    // it change.
    @caps.unsafe.untrackedCaptures
    private var told = 0

    def next(): ujson.Value = {
      val shape = shapes.lift(told).orElse(shapes.lastOption).getOrElse(Answered)
      told += 1
      shape
    }
  }

  /** The answers to each judgment in turn, each of `leaks` (the last again once they run out). */
  private final class Leaks(leaks: Vector[Vector[Double]]) {
    // As `Replies`' count.
    @caps.unsafe.untrackedCaptures
    private var judged = 0

    def next(): Vector[Judged] = {
      val these = leaks.lift(judged).orElse(leaks.lastOption).getOrElse(Vector())
      judged += 1
      these.map(Judged.YesNo(_))
    }
  }

  def declassifying[A <: caps.Pure](
      limits: MoveLimits,
      shelves: MovesContract.Shelves,
      rewrite: String,
      leaks: Vector[Vector[Double]],
      stop: StopReason,
      retry: Option[String]
  )(use: Dreaming^ -> A): (A, Vector[ModelRequest]) = {
    val asked = new Requests
    val answers = new Leaks(leaks)
    def reply(n: Int): Message.Assistant = {
      val text = if (n == 0) rewrite else retry.getOrElse(rewrite)
      Message.Assistant(Vector(AssistantBlock.Text(text)), stop, Usage.Zero, Served)
    }
    val world = new StrandWorld
    val moves = new ScriptedDreaming(
      limits,
      Declassing,
      MovesWorld.Notes,
      MovesWorld.NotesTerms,
      Dreaming.Reads(
        world.shelf,
        _ => shelves.needs,
        world.excerpts,
        shelves.documents,
        shelves.pieces
      ),
      (_, _) => Left(MoveError.Model("no JSON reply scripted")),
      // Positional, as `dreaming`'s scripts are.
      shelves.documents,
      Instant.EPOCH,
      Integrity.Authority,
      Recorded.Empty,
      request => {
        val n = asked.all.size
        asked.add(request)
        Right(Replied(reply(n), Declassing))
      },
      _ => Right(Replied(answers.next(), Declassing))
    )
    (use(moves), asked.all)
  }
}
