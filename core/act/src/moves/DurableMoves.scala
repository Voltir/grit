package grit.act.moves

import java.time.Instant

import grit.core.act.{
  Acting,
  Asked,
  Booked,
  Called,
  Declassifying,
  Delegated,
  Delegation,
  Dreaming,
  Extraction,
  Keeping,
  MoveError,
  MoveKind,
  MoveLimits,
  MoveName,
  Moves,
  Occasioned,
  Pieced,
  Piecing,
  Posed,
  Sorting
}
import grit.core.agent.WorkBrief
import grit.core.classify.{Answer, AnswersJson, Ask, ClassifierError, Request}
import grit.core.document.{Declassified, DocText, DocumentKeeper, PolicyApplication}
import grit.core.durable.{Flow, Journaled, Steps}
import grit.core.files.PieceKeeper
import grit.core.flow.{Extracted, Mint, Shape, Tainted, Trusted}
import grit.core.id.{CallSlot, DocumentVersionId, JobName, PluginName, ScheduleId}
import grit.core.job.{Grace, JobRun}
import grit.core.message.Message
import grit.core.need.Needs
import grit.core.occasion.Occasion
import grit.core.place.{Place, Service}
import grit.core.provider.ModelRequest
import grit.core.sanitise.IntegrityTree
import grit.core.schema.Typed
import grit.core.screen.{Screen, Screened}
import grit.core.stitch.{Strand, StrandShelf}
import grit.core.store.{StoreError, Tx}
import grit.core.tool.ToolName
import grit.core.visibility.{DeclassificationPolicy, Integrity}
import grit.std.either.Traversal.sequence

/** A planner's moves as durable steps ([[Act]]'s), over `grit.act.phase`'s `Asking` and
  * `Calling`.
  */
object DurableMoves {

  /** The downgrades a run's moves make, for its program to declare ([[Flow.program]]'s
    * `within`): an extraction's ([[Extraction.Node]]), the integrity tree's
    * ([[IntegrityTree.Node]], without which a vet is [[MoveError.Undeclared]]) and the
    * declassification ([[Declassifying.Node]], without which a declassify is).
    */
  val Within: Vector[Flow.Node] =
    Vector(Extraction.Node, IntegrityTree.Node, Declassifying.Node)

  /** What `body` returns, given the moves of `acting` within `limits`, made through `steps`,
    * after which none of them may be made: each recorded as `ask:{name}`, `call:{name}`,
    * `keep:{name}` or `delegate:{name}`, and its phases as an ask's `ask:{name}:record`, a call's
    * `call:{name}:expire`, `:abandon` and `:answer` ([[ActName]]), and a delegate's
    * `delegate:{name}:ended` and `:read`. A run's call `i` (from 0) is its turn's call slot
    * `(0, i)`. An ask's cost is recorded under `move:{workflow}:{name}`, and a JSON ask's repair's
    * under `move:{workflow}:{name}:repair`.
    */
  def plain[A <: caps.Pure](
      acting: Acting,
      limits: MoveLimits
  )(body: Moves^ => A)(using steps: Steps[KeepingEnv]^): A =
    body(new Run(acting, limits))

  /** `run`, believed at what `acting`'s run starts at ([[Acting.integrity]]). */
  def started[P <: caps.Pure](run: JobRun[P], acting: Acting): Trusted[JobRun[P]] =
    Mint.trusted(run, acting.integrity)

  /** As [[plain]], `plugin`'s, its moves also keeping `keeper`'s documents and `pieces`' pieces
    * of files, naming its occasions, and booking runs of the jobs `owns` holds to be `plugin`'s.
    */
  def keeping[A <: caps.Pure](
      acting: Acting,
      limits: MoveLimits,
      plugin: PluginName,
      keeper: DocumentKeeper,
      pieces: PieceKeeper,
      owns: JobName -> Boolean
  )(body: Keeping^ => A)(using steps: Steps[KeepingEnv]^): A =
    body(new Kept(acting, limits, plugin, keeper, pieces, owns))

  /** As [[keeping]], `plugin`'s, its moves also reading `reads` ([[Dreaming]]), its scans
    * `plugin`'s needs; a summary reading the documents of `plugin` and its needs alone, in its
    * own step: recorded as an `ask:{name}` in a JSON ask's form, under its own digest
    * ([[MovesJournal.strands]]); a declassify's rewrite and check reading them so too, each in
    * its own step, recorded as `ask:{name}`, beside what it read of its source
    * ([[MovesJournal.rewrote]]), and `ask:{name}-check` under theirs ([[MovesJournal.rewrite]],
    * [[MovesJournal.check]]).
    */
  def dreaming[A <: caps.Pure](
      acting: Acting,
      limits: MoveLimits,
      plugin: PluginName,
      keeper: DocumentKeeper,
      pieces: PieceKeeper,
      owns: JobName -> Boolean,
      reads: Dreaming.Reads
  )(body: Dreaming^ => A)(using steps: Steps[KeepingEnv]^): A =
    body(new Dreamt(acting, limits, plugin, keeper, pieces, owns, reads))

  /** One run's moves, its keeps over `keeper`, the rest over `reads` as [[dreaming]] says. */
  private final class Dreamt(
      acting: Acting,
      limits: MoveLimits,
      plugin: PluginName,
      keeper: DocumentKeeper,
      pieces: PieceKeeper,
      owns: JobName -> Boolean,
      reads: Dreaming.Reads
  )(using steps: Steps[KeepingEnv]^)
      extends Kept(acting, limits, plugin, keeper, pieces, owns),
        Dreaming {

    private val needs = reads.needs(plugin)

    def scan[I, A <: caps.Pure: Journaled](name: MoveName, from: Tainted[I])(
        body: (I, DocumentKeeper, StrandShelf, Needs, Instant) -> Tx^ ?-> Either[StoreError, A]
    ): Either[MoveError, A] =
      keep(name, from)((i, kept, at) => body(i, kept, reads.strands, needs, at))

    def summarise[T](
        name: MoveName,
        seen: Vector[Strand.Digested],
        shown: Vector[DocumentVersionId],
        summary: Tainted[Dreaming.Summary[T]]
    ): Either[MoveError, Option[Dreaming.Summarised[T]]] =
      refused(name, MoveKind.Ask).toLeft(()).flatMap { _ =>
        val Dreaming.Summary(system, chars, documents, reply, datedIn) =
          Trusted.asIs(summary).extract
        val digest =
          MovesJournal.strands(seen, shown, system, chars, documents, reply.schema, datedIn)
        val asked = made(
          Act.ask(Act.summary[T]),
          Act.Summary(
            name,
            acting,
            seen,
            shown,
            system,
            chars,
            documents,
            reply,
            datedIn,
            reads.excerpts,
            reads.documents,
            readable,
            digest
          )
        )
        val same = MovesJournal.sameStrands(
          asked.made.digest,
          seen,
          shown,
          system,
          chars,
          documents,
          reply.schema,
          datedIn
        )
        asked.made match {
          case AskMade.Refused(AskMade.Kind.StrandChanged, _, _, _) if same => Right(None)
          case _ =>
            settled(name, asked, same) {
              case AskMade.Shaped(_, written, at, level, _, _) =>
                Some(
                  readBack(reply, written)
                    .map(r => Asked(Mint.tainted(r, summary.integrity.meet(level)), at))
                )
              case _ => None
            }.map(a =>
              Some(
                Dreaming.Summarised(
                  a,
                  asked.made match {
                    case AskMade.Shaped(_, _, _, _, _, versions) => versions
                    case _ => Vector.empty
                  }
                )
              )
            )
        }
      }

    def sort[C <: caps.Pure, R](
        name: MoveName,
        item: Dreaming.Item,
        among: Sorting.Among[C],
        sorting: Tainted[Sorting[C, R]]
    ): Either[MoveError, Option[Dreaming.Sorted[R]]] =
      refused(name, MoveKind.Judge).toLeft(()).flatMap { _ =>
        val sorts = Trusted.asIs(sorting).extract
        val digest = MovesJournal.sorting(item, among, sorts)
        val asked = made(
          Act.ask(Act.sort[C, R]),
          Act.Sort(
            name,
            acting,
            item,
            among,
            sorts,
            reads.excerpts,
            reads.documents,
            readable,
            digest
          )
        )
        val same = MovesJournal.sameSorting(asked.made.digest, item, among, sorts)
        asked.made match {
          case AskMade.Refused(AskMade.Kind.StrandChanged | AskMade.Kind.Unsorted, _, _, _)
              if same =>
            Right(None)
          case AskMade.Judged(_, _, _, _, Some(AskMade.Sorted(_, shown))) =>
            settled(name, asked, same) {
              case AskMade.Judged(_, written, at, _, Some(AskMade.Sorted(level, _))) =>
                // A version the record names that `among` does not hold diverges.
                sequence(shown.map(v => among.of(v).toRight(()))).toOption
                  .flatMap(cs => Sorting.reading(sorts, cs))
                  .map(qs =>
                    judgedBack(qs, written)
                      .map(r => Asked(Mint.tainted(r, sorting.integrity.meet(level)), at))
                  )
              case _ => None
            }.map(a => Some(Dreaming.Sorted(a, shown)))
          case _ =>
            settled[R](name, asked, same)(_ => None).map(_ => Option.empty[Dreaming.Sorted[R]])
        }
      }

    protected def declassifier: Option[Declassifying.Raising^] = Declassifying.raise

    protected def rewrite(
        name: MoveName,
        source: DocumentVersionId,
        revision: String,
        applied: PolicyApplication,
        again: Option[Declassifying.Again]
    ): Either[MoveError, Tainted[Declassifying.Rewritten]] =
      refused(name, MoveKind.Ask).toLeft(()).flatMap { _ =>
        val digest = again.fold(MovesJournal.rewrite(source, revision, applied))(
          MovesJournal.retry(source, revision, applied, _)
        )
        val (asked, sourced) =
          made(
            Act.askBeside(Act.rewrite),
            Act.Rewriting(name, acting, reading(source, revision, applied), again, digest)
          )
        val same = MovesJournal.sameRewrite(asked.made.digest, source, revision, applied, again)
        unread(asked.made) match {
          case Some(why) if same =>
            Right(Mint.tainted(Declassifying.Rewritten.Unapplied(why), acting.integrity))
          case _ =>
            settled(name, asked, same) {
              case AskMade.Made(_, message, at, _) =>
                sourced.map { s =>
                  Declassifying.written(message).left.map(MoveError.Model(_)).map { text =>
                    val rewritten = text.fold(Declassifying.Rewritten.Withheld)(
                      Declassifying.Rewritten.Made(_, s.source, message.model)
                    )
                    Asked(Mint.tainted(rewritten, s.level), at)
                  }
                }
              case _ => None
            }.map(_.reply)
        }
      }

    protected def screen(
        name: MoveName,
        source: DocumentVersionId,
        revision: String,
        applied: PolicyApplication,
        rewrite: DocText,
        attempt: Declassified.Attempt
    ): Either[MoveError, Either[Declassifying.Unread, Screened]] =
      Declassifying.checked(name, attempt).left.map(MoveError.Model(_)).flatMap { checking =>
        screened(
          checking,
          Declassifying.Of.Rewrite(reading(source, revision, applied), rewrite, attempt),
          MovesJournal.check(source, revision, applied, rewrite, attempt),
          MovesJournal.sameCheck(_, source, revision, applied, rewrite, attempt)
        )(Screen.read)
      }

    protected def baseline(
        name: MoveName,
        source: DocumentVersionId,
        revision: String,
        applied: PolicyApplication
    ): Either[MoveError, Either[Declassifying.Unread, Screen.Baseline]] =
      Declassifying.sourced(name).left.map(MoveError.Model(_)).flatMap { sourcing =>
        screened(
          sourcing,
          Declassifying.Of.Source(reading(source, revision, applied)),
          MovesJournal.baseline(source, revision, applied),
          MovesJournal.sameBaseline(_, source, revision, applied)
        ) { (shape, answers) =>
          if (shape.musts.nonEmpty)
            Left(ClassifierError.Unreadable("its record asked signals of a source"))
          else Screen.readBaseline(shape.floor, answers)
        }
      }

    /** The screening `name` of `of`, under `digest`, a recorded one standing when `same` holds of
      * it: its answers as recorded, read by `read` in the shape they were asked in; why not, when
      * it read nothing and asked nothing.
      */
    private def screened[S](
        name: MoveName,
        of: Declassifying.Of,
        digest: String,
        same: String -> Boolean
    )(
        read: (Screen.Shape, Vector[Answer]) -> Either[ClassifierError, S]
    ): Either[MoveError, Either[Declassifying.Unread, S]] =
      refused(name, MoveKind.Judge).toLeft(()).flatMap { _ =>
        val (asked, beside) =
          made(Act.askBeside(Act.screening), Act.Screening(name, acting, of, digest))
        val stands = same(asked.made.digest)
        unread(asked.made) match {
          case Some(why) if stands => Right(Left(why))
          case _ =>
            settled(name, asked, stands) {
              case AskMade.Judged(_, written, at, _, _) =>
                beside
                  .collect { case Act.Beside.Shaped(shape) => shape }
                  .map(s =>
                    answersBack(written)
                      .flatMap(read(s, _).left.map(e => MoveError.Model(Act.unanswered(e))))
                      .map(r => Asked(Mint.tainted(r, acting.integrity), at))
                  )
              case _ => None
            }.map(a => Right(Trusted.asIs(a.reply).extract))
        }
      }

    protected def example(
        name: MoveName,
        policy: DeclassificationPolicy,
        at: Int
    ): Either[MoveError, Either[Declassifying.Unbenched, Tainted[Declassifying.Examined]]] =
      refused(name, MoveKind.Judge).toLeft(()).flatMap { _ =>
        val digest = MovesJournal.example(policy, at)
        val (asked, beside) = made(
          Act.askBeside(Act.screening),
          Act.Screening(name, acting, Declassifying.Of.Example(keeper, policy, at), digest)
        )
        val same = MovesJournal.sameScreening(asked.made.digest, digest)
        def mint(e: Declassifying.Examined) = Mint.tainted(e, acting.integrity)
        (beside, asked.made) match {
          case (Some(Act.Beside.Unreadable(why)), _) if same =>
            Right(Left(Declassifying.Unbenched.Unreadable(why)))
          case (Some(Act.Beside.Ended(screening)), _) if same =>
            Right(Right(mint(Declassifying.Examined(screening, None))))
          case (
                None,
                AskMade.Refused(AskMade.Kind.Unread(Declassifying.Unread.Unchecked), _, _, _)
              ) if same =>
            Right(Left(Declassifying.Unbenched.NotRead))
          case _ =>
            settled(name, asked, same) {
              case AskMade.Judged(_, written, at, _, _) =>
                beside.collect { case Act.Beside.Example(kind, shape, screening) =>
                  answersBack(written)
                    .flatMap(
                      Screen.read(shape, _).left.map(e => MoveError.Model(Act.unanswered(e)))
                    )
                    .map(s =>
                      Asked(
                        mint(Declassifying.Examined(screening, Some((kind = kind, screened = s)))),
                        at
                      )
                    )
                }
              case _ => None
            }.map(a => Right(a.reply))
        }
      }

    /** What a rewrite of `source`, its file at `revision`, under `applied` reads, as this run. */
    private def reading(
        source: DocumentVersionId,
        revision: String,
        applied: PolicyApplication
    ): Declassifying.Reading =
      Declassifying.Reading(
        source,
        revision,
        applied,
        reads.documents,
        reads.pieces,
        keeper,
        readable
      )

    /** Why a rewrite's or check's step read nothing, as its refusal's kind says; `None` for any
      * other record.
      */
    private def unread(made: AskMade): Option[Declassifying.Unread] = made match {
      case AskMade.Refused(AskMade.Kind.Unread(why), _, _, _) => Some(why)
      case _ => None
    }

    /** The plugins whose documents its summaries and rewrites read: its own and its needs'. */
    private def readable: Vector[PluginName] = plugin +: needs.plugins
  }

  /** One run's moves, `plugin`'s, its keeps and occasions over `keeper`, its piece moves over
    * `pieces`, and its bookings of the jobs `owns` holds.
    */
  private class Kept(
      acting: Acting,
      limits: MoveLimits,
      plugin: PluginName,
      keeper: DocumentKeeper,
      pieces: PieceKeeper,
      owns: JobName -> Boolean
  )(using
      steps: Steps[KeepingEnv]^
  ) extends Run(acting, limits),
        Keeping {

    def piece(name: MoveName, from: Tainted[Piecing]): Either[MoveError, Pieced] =
      refused(name, MoveKind.Keep).toLeft(()).flatMap { _ =>
        if (from.integrity.belowOutside) Left(MoveError.Below(from.integrity))
        else {
          val piecing = Trusted.asIs(from).extract
          steps
            .run(Flow.step(Act.piece), Act.Piece(name, acting, piecing, pieces, from.integrity))
            .merge
            .left
            .map(MoveError.Store(_))
        }
      }

    def keep[I, A <: caps.Pure: Journaled](name: MoveName, from: Tainted[I])(
        body: (I, DocumentKeeper, Instant) -> Tx^ ?-> Either[StoreError, A]
    ): Either[MoveError, A] =
      refused(name, MoveKind.Keep).toLeft(()).flatMap { _ =>
        if (from.integrity.belowOutside) Left(MoveError.Below(from.integrity))
        else {
          val kept = DocumentKeeper.believedAtMost(keeper, from.integrity)
          val value = Trusted.asIs(from).extract
          made(Act.keep[I, A](body), Act.Keep(name, acting, value, kept)).left
            .map(MoveError.Store(_))
        }
      }

    def later[P <: caps.Pure](
        name: MoveName,
        from: Tainted[Booked[P]]
    ): Either[MoveError, ScheduleId] = {
      val booked = Trusted.asIs(from).extract
      val job = booked.job.name
      refused(name, MoveKind.Later, foreign = Option.unless(owns(job))(job)).toLeft(()).flatMap {
        _ =>
          if (from.integrity.belowOutside) Left(MoveError.Below(from.integrity))
          else {
            made(
              Act.later,
              Act.Later(
                name,
                acting,
                job,
                booked.job.write(booked.params),
                booked.at,
                Grace.between(booked.at, booked.until),
                from.integrity
              )
            ).left
              .map(MoveError.Store(_))
          }
      }
    }

    def occasion(name: MoveName, from: Tainted[Occasion]): Either[MoveError, Occasioned] = {
      val occasion = Trusted.asIs(from).extract
      refused(name, MoveKind.Occasion, Some(occasion.room)).toLeft(()).flatMap { _ =>
        steps
          .run(
            OccasionMove.flow,
            OccasionMove.Move(name, acting, plugin, occasion, from.integrity, keeper)
          )
          .merge
          .left
          .map(MoveError.Store(_))
      }
    }
  }

  /** One run's moves. The run state below is read and written only by this object's own
    * methods, between steps.
    */
  private class Run(acting: Acting, limits: MoveLimits)(using
      steps: Steps[KeepingEnv]^
  ) extends Moves {

    // caps.unsafe: each holds an immutable value. The object is made inside `plain`,
    // `keeping` or `dreaming`, per run, and never leaves its `body` (whose result is pure, so it cannot carry
    // it out); every update is on the run's one thread, between steps; only this class's own
    // methods read them. A read of the run's history runs the same code over the same step
    // results, so it makes the same updates.
    @caps.unsafe.untrackedCaptures
    private var used: Set[MoveName] = Set.empty
    @caps.unsafe.untrackedCaptures
    private var asks: Int = 0
    @caps.unsafe.untrackedCaptures
    private var judgments: Int = 0
    @caps.unsafe.untrackedCaptures
    private var calls: Int = 0
    @caps.unsafe.untrackedCaptures
    private var rooms: Set[Place] = Set.empty
    @caps.unsafe.untrackedCaptures
    private var laters: Int = 0
    @caps.unsafe.untrackedCaptures
    private var delegates: Int = 0
    @caps.unsafe.untrackedCaptures
    private var diverged: Option[MoveName] = None

    private val turn = acting.turn

    protected def tree: Option[IntegrityTree.Raising^] = IntegrityTree.Node.raise

    /** What `flow`, a move's steps, passed from `in`, made next through the run's steps. */
    protected def made[I, O](flow: Flow[MovesEnv, I, Nothing, O], in: I): O =
      steps.run(flow.over[KeepingEnv](KeepingEnv.moves), in).merge

    /** Why a move `name` of `kind` (an occasion's, in `room`) may not be made now; when it may,
      * its name is spent and its kind counted.
      */
    protected def refused(
        name: MoveName,
        kind: MoveKind,
        room: Option[Place] = None,
        foreign: Option[JobName] = None
    ): Option[MoveError] =
      diverged
        .map(MoveError.Diverged(_))
        .orElse(Option.when(used.contains(name))(MoveError.Repeated(name)))
        .orElse(room.filter(rooms.contains).map(MoveError.RoomTaken(_)))
        .orElse(foreign.map(MoveError.NotOwn(_)))
        .orElse(kind match {
          case MoveKind.Ask if asks >= limits.asks => Some(MoveError.OverLimit(kind, limits.asks))
          case MoveKind.Judge if judgments >= limits.judgments =>
            Some(MoveError.OverLimit(kind, limits.judgments))
          case MoveKind.Call if calls >= limits.calls =>
            Some(MoveError.OverLimit(kind, limits.calls))
          case MoveKind.Occasion if rooms.size >= limits.occasions =>
            Some(MoveError.OverLimit(kind, limits.occasions))
          case MoveKind.Later if laters >= limits.laters =>
            Some(MoveError.OverLimit(kind, limits.laters))
          case MoveKind.Delegate if delegates >= limits.delegates =>
            Some(MoveError.OverLimit(kind, limits.delegates))
          case _ => None
        })
        .orElse {
          used = used + name
          kind match {
            case MoveKind.Ask => asks += 1
            case MoveKind.Judge => judgments += 1
            case MoveKind.Call => calls += 1
            case MoveKind.Occasion => rooms = rooms ++ room
            case MoveKind.Later => laters += 1
            case MoveKind.Delegate => delegates += 1
            case MoveKind.Keep => ()
          }
          None
        }

    def delegate(name: MoveName, from: Tainted[WorkBrief]): Either[MoveError, Delegated] =
      refused(name, MoveKind.Delegate).toLeft(()).flatMap { _ =>
        val asked = Trusted.asIs(from).extract
        val believed = Delegation.believed(acting, from.integrity)
        val digest = MovesJournal.delegate(asked)
        val came =
          steps.run(Act.delegate, Act.Delegate(name, acting, asked, believed, digest)).merge
        if (!MovesJournal.sameDelegate(came.digest, asked)) Left(diverge(name)) else came.came
      }

    private def diverge(name: MoveName): MoveError = {
      diverged = diverged.orElse(Some(name))
      MoveError.Diverged(name)
    }

    def ask[R](name: MoveName, posed: Tainted[Posed[R]]): Either[MoveError, Asked[R]] = {
      val believed = posed.integrity
      Trusted.asIs(posed).extract match {
        case Posed.Text(request) => text(name, request, believed)
        case Posed.Json(system, messages, reply) => json(name, system, messages, reply, believed)
        case Posed.Judgment(request, questions) => judgment(name, request, questions, believed)
      }
    }

    /** The text ask `name` of `request`, its reply `believed` at that: its step, recorded form
      * and digest are the ones every job's history holds.
      */
    private def text(
        name: MoveName,
        request: ModelRequest,
        believed: Integrity
    ): Either[MoveError, Asked[Message.Assistant]] =
      refused(name, MoveKind.Ask).toLeft(()).flatMap { _ =>
        val digest = MovesJournal.ask(request)
        val asked = made(Act.ask(Act.text), Act.Text(name, acting, request, digest))
        settled(name, asked, MovesJournal.sameAsk(asked.made.digest, request)) {
          case AskMade.Made(_, message, at, _) =>
            Some(Right(Asked(Mint.tainted(message, believed), at)))
          case _ => None
        }
      }

    /** The JSON ask `name` of `system` then `messages`, its reply read by `reply` and `believed`
      * at that.
      */
    private def json[T](
        name: MoveName,
        system: String,
        messages: Vector[Message],
        reply: Typed[T],
        believed: Integrity
    ): Either[MoveError, Asked[T]] =
      shaped(name, system, messages, reply, believed)(Act.ask(Act.json[T]).map(s => (s, ())))
        .map(_._1)

    /** As [[json]], its steps `flow`, with what `flow` passed beside its reply. */
    private def shaped[T, X](
        name: MoveName,
        system: String,
        messages: Vector[Message],
        reply: Typed[T],
        believed: Integrity
    )(
        flow: Flow[MovesEnv, Act.Json[T], Nothing, (Act.Settling, X)]
    ): Either[MoveError, (Asked[T], X)] =
      refused(name, MoveKind.Ask).toLeft(()).flatMap { _ =>
        val digest = MovesJournal.json(system, messages, reply.schema)
        val (asked, x) = made(flow, Act.Json(name, acting, system, messages, reply, digest))
        val same = MovesJournal.sameJson(asked.made.digest, system, messages, reply.schema)
        settled(name, asked, same) {
          case AskMade.Shaped(_, written, at, _, _, _) =>
            Some(readBack(reply, written).map(r => Asked(Mint.tainted(r, believed), at)))
          case _ => None
        }.map((_, x))
      }

    /** The judgment `name` of `request`, its answers read by `questions` and `believed` at that.
      */
    private def judgment[T](
        name: MoveName,
        request: Request,
        questions: Ask[?, T],
        believed: Integrity
    ): Either[MoveError, Asked[T]] =
      refused(name, MoveKind.Judge).toLeft(()).flatMap { _ =>
        val digest = MovesJournal.judgment(request)
        val asked =
          made(Act.ask(Act.judgment[T]), Act.Judgment(name, acting, request, questions, digest))
        settled(name, asked, MovesJournal.sameJudgment(asked.made.digest, request)) {
          case AskMade.Judged(_, written, at, _, _) =>
            Some(judgedBack(questions, written).map(r => Asked(Mint.tainted(r, believed), at)))
          case _ => None
        }
      }

    /** What an ask comes to once its steps recorded `asked` ([[Act.ask]]): [[MoveError.Diverged]]
      * unless `same`; else the record step's failure (which outranks a refusal or an unread
      * reply, since calls were paid for and their cost is lost), its refusal, an unread reply's
      * [[MoveError.Model]], or `read` of what it made (`None`: a record of another shape, which
      * diverges).
      */
    protected def settled[R](name: MoveName, asked: Act.Settling, same: Boolean)(
        read: AskMade -> Option[Either[MoveError, Asked[R]]]
    ): Either[MoveError, Asked[R]] =
      if (!same) Left(diverge(name))
      else
        (asked.made, asked.kept) match {
          case (_, Left(why)) => Left(MoveError.Store(why))
          case (AskMade.Refused(AskMade.Kind.Capped, _, _, _), _) => Left(MoveError.Capped)
          case (AskMade.Refused(AskMade.Kind.Model, why, _, _), _) => Left(MoveError.Model(why))
          case (AskMade.Refused(AskMade.Kind.Store, why, _, _), _) => Left(MoveError.Store(why))
          // The journal reads no uncleared refusal without its label.
          case (AskMade.Refused(AskMade.Kind.Uncleared, why, _, at), _) =>
            Left(at.fold(MoveError.Model(why))(MoveError.Uncleared(_)))
          case (AskMade.Unshaped(_, why, _), _) => Left(MoveError.Model(why))
          case (AskMade.Unjudged(_, why, _), _) => Left(MoveError.Model(why))
          case (other, Right(())) => read(other).getOrElse(Left(diverge(name)))
        }

    def call(
        name: MoveName,
        service: Service,
        tool: ToolName,
        arguments: Tainted[ujson.Obj]
    ): Either[MoveError, Called] =
      refused(name, MoveKind.Call).toLeft(()).flatMap { _ =>
        CallSlot.of(turn, 0, calls - 1) match {
          case None => Left(MoveError.Store(s"no call slot ${calls - 1}"))
          case Some(cs) => sent(name, cs, service, tool, arguments)
        }
      }

    def extract(
        name: MoveName,
        from: Tainted[String],
        question: String,
        shape: Shape
    ): Either[MoveError, Option[Trusted[Extracted]]] =
      Extraction.reply(shape) match {
        case Left(why) => Left(MoveError.Model(why))
        case Right(typed) =>
          val messages = Extraction.messages(Trusted.asIs(from).extract, question, shape)
          type Said = Option[Trusted[Option[Extracted]]]
          val flow: Flow[MovesEnv, Act.Json[Option[Extracted]], Nothing, (Act.Settling, Said)] =
            Act.raised(Act.json[Option[Extracted]], Extraction.Node) {
              case AskMade.Shaped(_, written, _, level, _, _) =>
                readBack(typed, written).toOption.map(a => (answer = a, level = level))
              case _ => None
            }
          shaped(name, Extraction.System, messages, typed, from.integrity)(flow).map((_, said) =>
            said.flatMap(t => t.extract.map(x => t.map(_ => x)))
          )
      }

    private def sent(
        name: MoveName,
        cs: CallSlot,
        service: Service,
        tool: ToolName,
        tainted: Tainted[ujson.Obj]
    ): Either[MoveError, Called] = {
      val (arguments, believed) = (Trusted.asIs(tainted).extract, tainted.integrity)
      val digest = MovesJournal.call(service, tool, arguments)
      val call = Act.Call(name, acting, cs, service, tool, arguments, believed, digest)
      made(Act.call(acting.integrity), call) match {
        case Act.CallCame.Unsent(_, _, recorded)
            if !MovesJournal.sameCall(recorded, service, tool, arguments) =>
          Left(diverge(name))
        case Act.CallCame.Unsent(CallMade.Kind.Store, why, _) => Left(MoveError.Store(why))
        case Act.CallCame.Unsent(_, why, _) => Right(Called.Failed(why))
        case Act.CallCame.Sent(recorded, waited) =>
          if (!MovesJournal.sameCall(recorded, service, tool, arguments)) Left(diverge(name))
          else waited
      }
    }
  }

  /** `written`, a recorded reply, read by `reply` again: checked by its schema, with no repair
    * (they were made before it was recorded), and read.
    */
  private def readBack[T](reply: Typed[T], written: String): Either[MoveError, T] =
    scala.util
      .Try(ujson.read(written))
      .toEither
      .left
      .map(e => s"its recorded reply is not JSON: ${e.getMessage}")
      .flatMap(v => reply.schema.check(v, Set.empty).left.map(_.message))
      .flatMap(reply.read)
      .left
      .map(MoveError.Model(_))

  /** `written`, a judgment's recorded answers, read by `questions` again. */
  private def judgedBack[T](questions: Ask[?, T], written: String): Either[MoveError, T] =
    answersBack(written).flatMap(
      questions.read(_).left.map(e => MoveError.Model(Act.unanswered(e)))
    )

  /** `written`, a judgment's recorded answers, as answers again. */
  private def answersBack(written: String): Either[MoveError, Vector[Answer]] =
    scala.util
      .Try(ujson.read(written))
      .toEither
      .left
      .map(e => s"its recorded answers are not JSON: ${e.getMessage}")
      .flatMap(_.arrOpt.toRight("its recorded answers are not an array"))
      .flatMap(_.toVector.foldLeft[Either[String, Vector[Answer]]](Right(Vector())) { (acc, a) =>
        acc.flatMap(done => AnswersJson.read(a).map(done :+ _))
      })
      .left
      .map(MoveError.Model(_))

}
