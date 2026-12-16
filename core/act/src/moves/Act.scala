package grit.act.moves

import java.time.{Instant, ZoneId}

import grit.act.phase.{
  Asking,
  Awaited,
  Calling,
  Classifying,
  Hearing,
  Shaped,
  Shaping,
  Spawning,
  WaitSteps,
  Waiting
}
import grit.core.act.{
  Acting,
  ActsFor,
  Allowance,
  Answer,
  Called,
  Declassifying,
  Delegated,
  Delegation,
  Dreaming,
  MoveError,
  MoveName,
  Pieced,
  Piecing,
  Posed,
  Sorting
}
import grit.core.agent.WorkBrief
import grit.core.classify.{AnswersJson, Ask, ClassifierError, Reply, Request}
import grit.core.clock.Clock
import grit.core.document.{
  Declassified,
  DocLabel,
  DocText,
  Document,
  DocumentKeeper,
  DocumentSearch
}
import grit.core.durable.{Flow, Journaled, Step, StepName}
import grit.core.edge.{Permit, ToolRequests}
import grit.core.files.{FileError, PieceKeeper, Understood}
import grit.core.flow.{Downgrade, Mint}
import grit.core.id.{
  CallSlot,
  ConversationId,
  DocumentVersionId,
  EntryId,
  FileHandle,
  JobName,
  PluginName,
  ScheduleId,
  ToolCallId,
  TurnRef,
  WorkflowId
}
import grit.core.job.Grace
import grit.core.message.{AssistantBlock, Message, SpendCap}
import grit.core.model.{Catalog, NameRepair, Pinned, Pins}
import grit.core.place.Service
import grit.core.prompt.Fenced
import grit.core.provider.{ModelRequest, Models}
import grit.core.route.{Routed, Uncleared}
import grit.core.schema.Typed
import grit.core.screen.{Benched, Checks, Screen}
import grit.core.stitch.{Strand, StrandExcerpts}
import grit.core.store.{Db, StoreError, Tx, UsageLedger}
import grit.core.tool.{Bound, Hosted, Outcome, Repairs, ToolName, ToolSet, Toolbox}
import grit.core.visibility.{Integrity, Label, Subject}
import grit.std.either.Traversal.sequence

/** The names a move's steps are recorded under, from the input each step runs over: the move
  * itself as `move`, named for what it is (`ask`, `call` or `keep`), then its phases, each the
  * move's name and the phase's: an ask's cost recorded (`record`), a call's wait given up on
  * (`expire`, `abandon`) and its answer read (`answer`). A stored form: a run in flight
  * replays by them.
  */
final class ActName[-I] private (
    val move: StepName[I],
    val record: StepName[I],
    val expire: StepName[I],
    val abandon: StepName[I],
    val answer: StepName[I]
)

object ActName {

  /** `family:key` for the move, and `family:key:phase` for its phases, over an `I`:
    * `keyed[I](family)(key)`, the key from the input.
    */
  def keyed[I]: Keying[I] = new Keying[I]

  /** An act's names over an `I`, waiting for their family and key. */
  final class Keying[I] private[ActName] () {

    /** The names of the family `family`, keyed by `key`. */
    inline def apply[N <: String & Singleton](inline family: N)(key: I -> String): ActName[I] =
      of[I](
        StepName.keyed[I](family)(key),
        StepName.keyed[I](family)(i => s"${key(i)}:record"),
        StepName.keyed[I](family)(i => s"${key(i)}:expire"),
        StepName.keyed[I](family)(i => s"${key(i)}:abandon"),
        StepName.keyed[I](family)(i => s"${key(i)}:answer")
      )
  }

  private def of[I](
      move: StepName[I],
      record: StepName[I],
      expire: StepName[I],
      abandon: StepName[I],
      answer: StepName[I]
  ): ActName[I] = new ActName(move, record, expire, abandon, answer)
}

/** A planner's moves' steps, as flows over [[MovesEnv]]: each move made once, recorded under the
  * names [[Act.Names]] gives it, its bodies acting only through the env a run hands them.
  * Whether a move may be made, and what its records come to, are [[DurableMoves]]'.
  */
private[moves] object Act {

  /** The input of a move's steps: the move `name`. */
  trait Move {
    def name: MoveName
  }

  /** A planner's move: one made under `acting`. */
  trait Acted extends Move {
    def acting: Acting
  }

  /** An ask's `ask:{name}`, and `ask:{name}:{phase}` for its phases. */
  val Asks: ActName[Move] = ActName.keyed[Move]("ask")(m => MoveName.value(m.name))

  /** A call's `call:{name}`, and `call:{name}:{phase}` for its phases. */
  val Calls: ActName[Move] = ActName.keyed[Move]("call")(m => MoveName.value(m.name))

  /** A keep's `keep:{name}`. */
  val Keeps: ActName[Move] = ActName.keyed[Move]("keep")(m => MoveName.value(m.name))

  /** A piece move's `piece:{name}`. */
  val Piecings: ActName[Move] = ActName.keyed[Move]("piece")(m => MoveName.value(m.name))

  val Laters: ActName[Move] = ActName.keyed[Move]("later")(m => MoveName.value(m.name))

  /** The text ask `name` of `request`, under `digest`. */
  final case class Text(name: MoveName, acting: Acting, request: ModelRequest, digest: String)
      extends Acted

  /** The JSON ask `name` of `system` then `messages`, its reply read by `reply`, under `digest`.
    */
  final case class Json[T](
      name: MoveName,
      acting: Acting,
      system: String,
      messages: Vector[Message],
      reply: Typed[T],
      digest: String
  ) extends Acted

  /** The summary `name` of `seen` and `shown`, after `system`: the strands' messages read
    * through `excerpts`, each within `chars`, dated in `datedIn` when it names a zone; then each of `shown` that `documents` reads and
    * whose plugin is one of `readable`, as much of it as `showing` shows; its reply read by
    * `reply`, under `digest`.
    */
  final case class Summary[T](
      name: MoveName,
      acting: Acting,
      seen: Vector[Strand.Digested],
      shown: Vector[DocumentVersionId],
      system: String,
      chars: Int,
      showing: Dreaming.Showing,
      reply: Typed[T],
      datedIn: Option[ZoneId],
      excerpts: StrandExcerpts,
      documents: DocumentSearch,
      readable: Vector[PluginName],
      digest: String
  ) extends Acted

  /** The sort `name` of `item` among `among` by `sorting`: what it reads read through
    * `excerpts` and `documents`, only documents of a plugin of `readable`, under `digest`.
    */
  final case class Sort[C <: caps.Pure, R](
      name: MoveName,
      acting: Acting,
      item: Dreaming.Item,
      among: Sorting.Among[C],
      sorting: Sorting[C, R],
      excerpts: StrandExcerpts,
      documents: DocumentSearch,
      readable: Vector[PluginName],
      digest: String
  ) extends Acted

  /** The judgment `name` of `request`, its answers read by `questions`, under `digest`. */
  final case class Judgment[T](
      name: MoveName,
      acting: Acting,
      request: Request,
      questions: Ask[?, T],
      digest: String
  ) extends Acted

  /** The call `name` of `tool` at `service` with `arguments`, believed at `believed`, as the
    * call at `cs`, under `digest`.
    */
  final case class Call(
      name: MoveName,
      acting: Acting,
      cs: CallSlot,
      service: Service,
      tool: ToolName,
      arguments: ujson.Obj,
      believed: Integrity,
      digest: String
  ) extends Acted

  /** The keep `name` of `value` into `keeper`'s documents. */
  final case class Keep[I](name: MoveName, acting: Acting, value: I, keeper: DocumentKeeper)
      extends Acted

  /** The booking `name` of `job`'s run at `at`, as late as `grace` after it, with `params` as
    * `job` writes them, believed at `integrity`.
    */
  final case class Later(
      name: MoveName,
      acting: Acting,
      job: JobName,
      params: ujson.Value,
      at: Instant,
      grace: Grace,
      integrity: Integrity
  ) extends Acted

  /** The piece move `name` of `piecing` into `keeper`'s pieces, believed at `integrity`. */
  final case class Piece(
      name: MoveName,
      acting: Acting,
      piecing: Piecing,
      keeper: PieceKeeper,
      integrity: Integrity
  ) extends Acted

  /** What an ask's `ask:{n}` recorded, and its `ask:{n}:record`'s result: `Right` when it
    * recorded nothing to keep.
    */
  final case class Settling(made: AskMade, kept: Either[String, Unit])

  /** What a call came to: its `call:{n}` unsent, `why`, under `digest`; or sent, under
    * `digest`, and then what its wait and answer came to.
    */
  enum CallCame {
    case Unsent(kind: CallMade.Kind, why: String, digest: String)
    case Sent(digest: String, waited: Either[MoveError, Called])
  }

  /** The text ask's `ask:{n}`: admitted, then the model's reply. */
  val text: Step[MovesEnv, Text, AskMade] = {
    import MovesJournal.given
    Step[MovesEnv, Text, AskMade](Asks.move)(env =>
      t => texted(env, t.acting, Summaries, t.request, t.digest)
    )
  }

  /** A text ask of `request` for `acting`, under `digest`: admitted to `role`'s pins, then the
    * model's reply.
    */
  private def texted(
      env: MovesEnv^,
      acting: Acting,
      role: Catalog -> Pins,
      request: ModelRequest,
      digest: String
  ): AskMade =
    admitted(env.records, env.models, env.db, env.clock, acting, role, digest) match {
      case Left(refusal) => refusal
      case Right((at, pin)) =>
        Asking.reply(env.models.provider(pin), request, Hearing.silent(), env.clock) match {
          case Left(why) => AskMade.Refused(AskMade.Kind.Model, why, digest)
          case Right(message) =>
            AskMade.Made(
              digest,
              message,
              at,
              env.records.estimator.withSettings(pin.settings).request(request)
            )
        }
    }

  /** The rewrite `name` as `reading` reads it ([[Declassifying.read]]), the first or, with
    * `again`, the retry, under `digest`.
    */
  final case class Rewriting(
      name: MoveName,
      acting: Acting,
      reading: Declassifying.Reading,
      again: Option[Declassifying.Again],
      digest: String
  ) extends Acted

  /** The screening `name` of what `of` names, read again as its rewrite's [[Rewriting]] read
    * it, under `digest`.
    */
  final case class Screening(
      name: MoveName,
      acting: Acting,
      of: Declassifying.Of,
      digest: String
  ) extends Acted

  /** What a rewrite's step read of its `source`, beside its ask, and `level`, the acting's
    * integrity met with its text's.
    */
  final case class Sourced(source: Declassified.Source, level: Integrity)

  /** A rewrite's `ask:{n}`: what its reading names read in one transaction for its acting's
    * subject ([[Declassifying.read]]), then asked of the dream role's pins as
    * [[Declassifying.request]]; beside it, what it read of the source. A refusal
    * `Unread(why)` says why it read nothing, in the words of [[Declassifying.Unread.why]].
    */
  val rewrite: Step[MovesEnv, Rewriting, (AskMade, Option[Sourced])] = {
    import MovesJournal.given
    Step[MovesEnv, Rewriting, (AskMade, Option[Sourced])](Asks.move)(env =>
      r =>
        env.db.read(r.acting.subject)(Declassifying.read(r.reading)) match {
          case Left(e) => (AskMade.Refused(AskMade.Kind.Store, e.described, r.digest), None)
          case Right(Left(why)) =>
            (AskMade.Refused(AskMade.Kind.Unread(why), why.why, r.digest), None)
          case Right(Right(shown)) =>
            (
              texted(env, r.acting, Dreams, Declassifying.request(shown, r.again), r.digest),
              Some(Sourced(shown.source, r.acting.integrity.meet(shown.integrity)))
            )
        }
    )
  }

  /** A screening's `ask:{n}`: read again as its rewrite's was ([[Declassifying.read]]), then,
    * when it read the same, the classifier's answers about the text it names alone
    * ([[grit.core.screen.Screen.Text]]): a rewrite's to [[Declassifying.screen]] of the policy's
    * checks, a source's to its floor ([[grit.core.screen.Screen.baseline]]); beside them, the
    * [[grit.core.screen.Screen.Shape]] they were asked in. A refusal `Unread(why)` says why it
    * read nothing. A bench's example is read by
    * [[Declassifying.exhibit]] and asked its checks' signals, beside it its kind, shape and the
    * checks' screening ([[Beside.Example]]); past the last, a refusal `Ended` beside the
    * screening; checks that do not read, a refusal `Unread(Unchecked)` beside why; checks not
    * read here, a refusal `Unread(Unchecked)` with nothing beside it.
    */
  val screening: Step[MovesEnv, Screening, (AskMade, Option[Beside])] = {
    import MovesJournal.given
    val Unchecked = AskMade.Kind.Unread(Declassifying.Unread.Unchecked)
    Step[MovesEnv, Screening, (AskMade, Option[Beside])](Asks.move)(env =>
      s => {
        def read(reading: Declassifying.Reading)(
            asked: Declassifying.Shown => (AskMade, Option[Beside])
        ): (AskMade, Option[Beside]) =
          env.db.read(s.acting.subject)(Declassifying.read(reading)) match {
            case Left(e) => (AskMade.Refused(AskMade.Kind.Store, e.described, s.digest), None)
            case Right(Left(why)) =>
              (AskMade.Refused(AskMade.Kind.Unread(why), why.why, s.digest), None)
            case Right(Right(shown)) => asked(shown)
          }
        s.of match {
          case Declassifying.Of.Rewrite(reading, text, _) =>
            read(reading) { shown =>
              val screen = Declassifying.screen(shown.checks)
              val ask = screen.ask
              (
                judged(
                  env,
                  s.acting,
                  Request.of(Screen.Text(DocText.value(text)), ask),
                  ask,
                  s.digest
                ),
                Some(Beside.Shaped(screen.shape))
              )
            }
          case Declassifying.Of.Source(reading) =>
            read(reading) { shown =>
              val ask = Declassifying.Baseline
              (
                judged(env, s.acting, Request.of(Screen.Text(shown.text), ask), ask, s.digest),
                Some(Beside.Shaped(Screen.Shape(Declassifying.Floor.size, Vector.empty)))
              )
            }
          case Declassifying.Of.Example(keeper, policy, at) =>
            env.db.read(s.acting.subject)(Declassifying.exhibit(keeper, policy, at)) match {
              case Left(e) => (AskMade.Refused(AskMade.Kind.Store, e.described, s.digest), None)
              case Right(Left(Declassifying.Unbenched.NotRead)) =>
                (AskMade.Refused(Unchecked, "its checks are not read", s.digest), None)
              case Right(Left(Declassifying.Unbenched.Unreadable(why))) =>
                (
                  AskMade.Refused(Unchecked, why.said, s.digest),
                  Some(Beside.Unreadable(why))
                )
              case Right(Right(Declassifying.Exhibit(screening, None))) =>
                (
                  AskMade.Refused(AskMade.Kind.Ended, "no example at its position", s.digest),
                  Some(Beside.Ended(screening))
                )
              case Right(Right(Declassifying.Exhibit(screening, Some(e)))) =>
                val ask = e.screen.ask
                (
                  judged(env, s.acting, Request.of(e.text, ask), ask, s.digest),
                  Some(Beside.Example(e.kind, e.screen.shape, screening))
                )
            }
        }
      }
    )
  }

  /** What a screening's step recorded beside its ask, never a signal's or an example's text. */
  enum Beside extends caps.Pure {

    /** It asked in `shape`. */
    case Shaped(shape: Screen.Shape)

    /** A bench's example of `kind`, asked in `shape`, of the checks under `screening`. */
    case Example(kind: Benched.Kind, shape: Screen.Shape, screening: Declassified.Screening)

    /** A bench's ask past the last example of the checks under `screening`: nothing asked. */
    case Ended(screening: Declassified.Screening)

    /** A bench's checks do not read, `why`: nothing asked. */
    case Unreadable(why: Checks.Unreadable)
  }

  /** The JSON ask's `ask:{n}`: admitted, then the model's reply, shaped and repaired. */
  def json[T]: Step[MovesEnv, Json[T], AskMade] = {
    import MovesJournal.given
    Step[MovesEnv, Json[T], AskMade](Asks.move)(env =>
      j =>
        shaping(
          env,
          j.acting,
          Summaries,
          j.system,
          j.messages,
          j.reply,
          j.digest,
          j.acting.integrity
        )
    )
  }

  /** A summary's `ask:{n}`: its strands' messages and its documents read in one transaction for
    * its acting's subject, then, when every strand's are the ones its scan digested, asked of
    * the dream role's pins as a JSON ask under [[Fenced.told]] of its system text, of one
    * user message, [[Dreaming.shown]] of each strand's excerpt and each document read under
    * its plugin's label; its `level` the
    * acting's integrity met with every message's and document's.
    */
  def summary[T]: Step[MovesEnv, Summary[T], AskMade] = {
    import MovesJournal.given
    Step[MovesEnv, Summary[T], AskMade](Asks.move)(env =>
      s =>
        env.db.read(s.acting.subject)(read(s)) match {
          case Left(e) => AskMade.Refused(AskMade.Kind.Store, e.described, s.digest)
          case Right(None) => AskMade.Refused(AskMade.Kind.StrandChanged, Changed, s.digest)
          case Right(Some((strands, documents))) =>
            val text = Dreaming.shown(
              strands.map(st => Dreaming.excerpted(st.excerpt, s.datedIn)),
              documents.map((d, label) => (label, d.text)),
              s.showing
            )
            val messages = Vector(Message.User(text))
            val level = (strands.map(_.integrity) ++ documents.map(_._1.integrity))
              .foldLeft(s.acting.integrity)(_.meet(_))
            val told = Fenced.told(s.system)
            shaping(env, s.acting, Dreams, told, messages, s.reply, s.digest, level)
              .withShown(documents.map(_._1.version))
        }
    )
  }

  /** What `s` is shown: each strand's excerpt and each document read with its plugin's label;
    * `None` when a strand's messages are not the ones its scan digested.
    */
  private def read[T](
      s: Summary[T]
  )(using Tx^): Either[StoreError, Option[(Vector[Strand.Shown], Vector[(Document, DocLabel)])]] =
    sequence(s.seen.map(seen => s.excerpts.excerpt(seen, s.chars))).flatMap { excerpts =>
      sequence(excerpts.map(_.toRight(()))) match {
        case Left(_) => Right(None)
        case Right(strands) =>
          s.documents
            .labelled(s.shown)
            .map(ds => Some((strands, ds.filter((d, _) => s.readable.contains(d.plugin)))))
      }
    }

  /** A JSON ask of `system` then `messages` for `acting`, under `digest`: admitted to `role`'s
    * pins, then the model's reply, shaped and repaired, recorded at `level`.
    */
  private def shaping[T](
      env: MovesEnv^,
      acting: Acting,
      role: Catalog -> Pins,
      system: String,
      messages: Vector[Message],
      reply: Typed[T],
      digest: String,
      level: Integrity
  ): AskMade =
    admitted(env.records, env.models, env.db, env.clock, acting, role, digest) match {
      case Left(refusal) => refusal
      case Right((at, pin)) =>
        val settings = pin.settings
        val request =
          Shaping.request(system, messages, Posed.ReplyTool, reply.schema, settings.strict)
        val estimator = env.records.estimator.withSettings(settings)
        def costs(calls: Vector[Shaped.Call]): Vector[AskMade.Call] =
          calls.map(c =>
            AskMade.Call(
              c.answer.model,
              c.answer.usage,
              estimator.request(c.sent),
              c.answer.upstream
            )
          )
        Shaping.shaped(
          env.models.provider(pin),
          request,
          Posed.ReplyTool,
          reply,
          settings.names,
          settings.repairs,
          Posed.Json.Repairs,
          env.clock
        ) match {
          case Shaped.Read(conforming, _, calls) =>
            AskMade.Shaped(digest, conforming.text, at, level, costs(calls))
          case Shaped.Unread(why, calls) => AskMade.Unshaped(digest, why, costs(calls))
          case Shaped.Failed(why, Vector()) => AskMade.Refused(AskMade.Kind.Model, why, digest)
          case Shaped.Failed(why, calls) => AskMade.Unshaped(digest, why, costs(calls))
        }
    }

  /** The judgment's `ask:{n}`: admitted, then the classifier's answers, asked only when its
    * service is cleared for what the admitting read knew.
    */
  def judgment[T]: Step[MovesEnv, Judgment[T], AskMade] = {
    import MovesJournal.given
    Step[MovesEnv, Judgment[T], AskMade](Asks.move)(env =>
      j => judged(env, j.acting, j.request, j.questions, j.digest)
    )
  }

  /** A sort's `ask:{n}`: its item and candidates read in one transaction for its acting's
    * subject ([[Sorting.read]]), then, when there is something to ask, judged as
    * [[judgment]]'s are, its record holding what it read
    * ([[AskMade.Sorted]]); refused `changed` when the item's strand changed since its scan, and
    * `unsorted` when its item, or every candidate a yes/no sorting asks of, was not read.
    */
  def sort[C <: caps.Pure, R]: Step[MovesEnv, Sort[C, R], AskMade] = {
    import MovesJournal.given
    Step[MovesEnv, Sort[C, R], AskMade](Asks.move)(env =>
      s =>
        env.db.read(s.acting.subject)(
          Sorting.read(
            s.item,
            s.among,
            s.sorting,
            s.excerpts,
            s.documents,
            s.readable,
            s.acting.integrity
          )
        ) match {
          case Left(e) => AskMade.Refused(AskMade.Kind.Store, e.described, s.digest)
          case Right(Left(Sorting.Unasked.Changed)) =>
            AskMade.Refused(AskMade.Kind.StrandChanged, Changed, s.digest)
          case Right(Left(Sorting.Unasked.Unread)) =>
            AskMade.Refused(AskMade.Kind.Unsorted, Unsorted, s.digest)
          case Right(Right(p)) =>
            judged(env, s.acting, p.request, p.questions, s.digest) match {
              case j: AskMade.Judged => j.copy(sorted = Some(AskMade.Sorted(p.level, p.asked)))
              case other => other
            }
        }
    )
  }

  /** A judgment of `request` for `acting`, its answers read by `questions`, under `digest`:
    * admitted, then the classifier's answers, asked only when its service is cleared for what
    * the admitting read knew.
    */
  private def judged[T](
      env: MovesEnv^,
      acting: Acting,
      request: Request,
      questions: Ask[?, T],
      digest: String
  ): AskMade =
    admits(env.records, env.db, env.clock, acting, digest) match {
      case Left(refusal) => refusal
      case Right((at, routed)) =>
        env.classifier.at(routed) match {
          case Left(u) => uncleared(u, "no classifier", digest)
          case Right(asked) =>
            Classifying.replied(asked, request, env.clock) match {
              case Left(error) => AskMade.Refused(AskMade.Kind.Model, unanswered(error), digest)
              case Right(reply) =>
                val call = classified(env.records, request, reply, env.classifier.upstream)
                reply.answers.flatMap(a => questions.read(a.answers).map(_ => a)) match {
                  case Left(error) => AskMade.Unjudged(digest, unanswered(error), call)
                  case Right(answers) =>
                    val written =
                      ujson.write(ujson.Arr.from(answers.answers.map(AnswersJson.write)))
                    AskMade.Judged(digest, written, at, call)
                }
            }
        }
    }

  /** The costs of an ask's model or classifier `calls`, recorded in its `ask:{n}:record` for
    * `turn`, under `workflow`, in a transaction opened for `subject`; and what its `ask:{n}`
    * `made`.
    */
  private[moves] final case class Spent[+A](
      name: MoveName,
      turn: TurnRef,
      workflow: WorkflowId,
      subject: Subject,
      calls: Vector[AskMade.Call],
      made: A
  ) extends Move

  private[moves] val recorded: Step[MovesEnv, Spent[Any], Either[String, Unit]] = {
    import MovesJournal.given
    Step.transact[MovesEnv, Spent[Any], Either[String, Unit]](Asks.record, _.subject)(env =>
      s => {
        val base = s"move:${WorkflowId.value(s.workflow)}:${MoveName.value(s.name)}"
        costed(env.records.ledger, s.turn, s.workflow, base, s.calls)
      }
    )
  }

  /** An ask made by `made`, then, when its record holds model calls, their costs recorded,
    * whatever shape recorded them: a run replays its steps by place, so a record step the first
    * run took is taken again.
    */
  def ask[I <: Acted](made: Step[MovesEnv, I, AskMade]): Flow[MovesEnv, I, Nothing, Settling] =
    settled(Flow.step(made).map(m => (m, ()))).map(_._1)

  /** As [[ask]], with what `made` recorded beside its ask passed beside it. */
  def askBeside[I <: Acted, X](
      made: Step[MovesEnv, I, (AskMade, X)]
  ): Flow[MovesEnv, I, Nothing, (Settling, X)] =
    settled(Flow.step(made))

  /** As [[ask]], with `node` made over what `of` takes from what `made` recorded, beside it. */
  def raised[I <: Acted, A, B](made: Step[MovesEnv, I, AskMade], node: Downgrade[A, B])(
      of: AskMade -> Option[A]
  ): Flow[MovesEnv, I, Nothing, (Settling, Option[B])] =
    settled(node.on(made)(of))

  /** `head`'s ask, then its costs recorded as [[ask]] says, passing `head`'s `X` beside it. */
  private def settled[I <: Acted, X](
      head: Flow[MovesEnv, I, Nothing, (AskMade, X)]
  ): Flow[MovesEnv, I, Nothing, (Settling, X)] =
    head.keeping
      .map((in, made) => {
        val (m, x) = made
        if (m.spent.isEmpty) Right((Settling(m, Right(())), x))
        else {
          val turn = in.acting.turn
          Left(Spent(in.name, turn, turn.workflowId, in.acting.subject, m.spent, made))
        }
      })
      .andThen(
        Flow.either(
          (Flow.step(recorded): Flow[
            MovesEnv,
            Spent[(AskMade, X)],
            Nothing,
            Either[String, Unit]
          ]).keeping
            .map((s, kept) => (Settling(s.made._1, kept), s.made._2)),
          Flow.pass[(Settling, X)]
        )
      )

  /** A sent call, and what its `call:{n}` recorded. */
  private final case class Sending(call: Call, digest: String) extends Acted {
    def name: MoveName = call.name
    def acting: Acting = call.acting
  }

  /** A call: its request written for its edge (`call:{n}`); when sent, waited on (the call's
    * `expire` and `abandon`, as [[Calling.await]] takes them, waited on even
    * when its input diverged, so the run's later steps keep their places), and its answer read
    * once its edge rang or answered done (`answer`), held at its service's place's label joined
    * with what it kept ([[Calling.answerRead]]), believed at what its service declares of
    * its answer's items ([[grit.core.visibility.Visibility.believed]]) met with its arguments'
    * integrity; one recorded with no integrity is read at `start`, what its run starts believed
    * at.
    */
  def call(start: Integrity): Flow[MovesEnv, Call, Nothing, CallCame] = {
    import MovesJournal.given
    val sent = Step.transact[MovesEnv, Call, CallMade](Calls.move, _.acting.subject)(env =>
      c => dispatch(env.records, c)
    )
    val answered = {
      given Journaled[Either[String, Called]] = MovesJournal.answered(start)
      Step.transact[MovesEnv, Sending, Either[String, Called]](Calls.answer, _.acting.subject)(
        env =>
          s =>
            (tx: Tx^) ?=> {
              val c = s.call
              Calling
                .answerRead[String](env.records.requests, c.cs, None)
                .map(r =>
                  called(
                    r,
                    r.label.join(Tx.roomLabel(c.service.place)),
                    Tx.visibility(tx).believed(c.service, r.outcome.accounted).meet(c.believed)
                  )
                )
            }
      )
    }
    val awaiting: Flow[MovesEnv, Sending, Nothing, Awaited[String]] =
      Calling
        .await[Sending, String](
          WaitSteps(Calls.expire, Calls.abandon),
          s => Waiting(s.call.cs, Some(s.call.service.place), s.acting.subject, None)
        )
        .over[MovesEnv](env => env.records.requests)
    val waited: Flow[MovesEnv, Sending, Nothing, Either[MoveError, Called]] =
      awaiting.keeping
        .map {
          case (s, Awaited.Rung(_) | Awaited.Answered(Outcome.Done(_, _, _, _, _))) => Left(s)
          case (_, Awaited.Answered(Outcome.Interrupted) | Awaited.Known(Outcome.Interrupted)) =>
            Right(Right(Called.Interrupted))
          case (_, Awaited.Answered(o)) => Right(Right(Called.Failed(failed(o))))
          case (_, Awaited.Known(o)) => Right(Right(Called.Failed(failed(o))))
          case (_, Awaited.Unread(why)) => Right(Left(MoveError.Store(why)))
        }
        .andThen(
          Flow.either(
            Flow.step(answered).map(_.left.map(MoveError.Store(_))),
            Flow.pass[Either[MoveError, Called]]
          )
        )
    Flow
      .step(sent)
      .keeping
      .map {
        case (c, CallMade.Sent(digest)) => Left(Sending(c, digest))
        case (_, CallMade.Unsent(kind, why, digest)) => Right(CallCame.Unsent(kind, why, digest))
      }
      .andThen(
        Flow.either(
          waited.keeping.map((s, w) => CallCame.Sent(s.digest, w)),
          Flow.pass[CallCame]
        )
      )
  }

  /** A keep: `body` over its value and documents, `at` its step's clock, in one transaction
    * under a savepoint, so nothing it wrote is kept when it is `Left` or the store fails: its
    * result, or why nothing was kept.
    */
  def keep[I, A](body: (I, DocumentKeeper, Instant) -> Tx^ ?-> Either[StoreError, A])(using
      Journaled[A]
  ): Flow[MovesEnv, Keep[I], Nothing, Either[String, A]] = {
    given Journaled[Either[String, A]] = MovesJournal.kept[A]
    Flow.step(
      Step.transact[MovesEnv, Keep[I], Either[String, A]](Keeps.move, _.acting.subject)(env =>
        k => {
          val at = env.clock.now()
          env.records.savepoints
            .atomic((tx: Tx^) ?=> body(k.value, k.keeper, at)(using tx))
            .left
            .map(_.described)
        }
      )
    )
  }

  /** A delegate's `delegate:{name}`. */
  val Delegates: ActName[Move] = ActName.keyed[Move]("delegate")(m => MoveName.value(m.name))

  /** A delegate's run's ending, read as `delegate:{name}:ended`. */
  private val DelegateEnded: StepName[Move] =
    StepName.keyed[Move]("delegate")(m => s"${MoveName.value(m.name)}:ended")

  /** A delegate's run's reply, spend and branch, read as `delegate:{name}:read`. */
  private val DelegateRead: StepName[Move] =
    StepName.keyed[Move]("delegate")(m => s"${MoveName.value(m.name)}:read")

  /** The delegate `name` of `asked`, its brief believed at `believed`, under `digest`. */
  final case class Delegate(
      name: MoveName,
      acting: Acting,
      asked: WorkBrief,
      believed: Integrity,
      digest: String
  ) extends Acted

  /** What a delegate came to: the digest its start recorded, and how its run stands, or why it
    * was not started.
    */
  final case class Delegating(digest: String, came: Either[MoveError, Delegated])

  /** [[grit.core.act.Moves.delegate]]'s steps: its start (`delegate:{n}`), the schedule's
    * principal and what the run's transaction knows read in one short transaction for its
    * acting, then, that transaction closed, the run begun through its env's inbox; then, for a run
    * begun or found, how it stands ([[Spawning.stands]], `delegate:{n}:ended` and `:read`).
    */
  val delegate: Flow[KeepingEnv, Delegate, Nothing, Delegating] = {
    val begin = Step[KeepingEnv, Delegate, Spawning.Begun](Delegates.move)(env =>
      d => begun(env, d)
    )(using Spawning.begun)
    val stands: Flow[KeepingEnv, (Delegate, TurnRef, SpendCap), Nothing, Delegated] =
      Spawning
        .stands[(Delegate, TurnRef, SpendCap)](
          DelegateEnded.on(_._1),
          DelegateRead.on(_._1),
          s => Spawning.Stand(s._2, s._3, s._1.acting)
        )
        .over[KeepingEnv](_.spawning)
    Flow
      .step(begin)
      .keeping
      .andThen(
        Flow.branch((db: (Delegate, Spawning.Begun)) =>
          db._2.came match {
            // The digest its start recorded, which a rerun's input may not be.
            case Spawning.Began.Started(child, cap) =>
              Right((db._1.copy(digest = db._2.digest), child, cap))
            case Spawning.Began.Unstarted(why) => Left(Delegating(db._2.digest, Right(why)))
            case Spawning.Began.Unreadable(why) =>
              Left(Delegating(db._2.digest, Left(MoveError.Store(why))))
          }
        )(
          Flow.pass[Delegating],
          stands.keeping.map((s, came) => Delegating(s._1.digest, Right(came)))
        )
      )
  }

  /** `d`'s run begun as grit's own, from what its acting's transaction knows: refused, nothing
    * begun, under a schedule not grit's.
    */
  private def begun(env: KeepingEnv^, d: Delegate): Spawning.Begun = {
    val read = env.moves.db.read(d.acting.subject) {
      val principal = d.acting.actsFor match {
        case ActsFor.Asker => Right(None)
        case ActsFor.Scheduled(schedule) =>
          env.moves.records.schedules.read(schedule).map(_.map(_.principal))
      }
      principal.map((_, Tx.classification))
    }
    read match {
      case Left(e) =>
        Spawning.Begun(
          d.digest,
          Spawning.Began.Unreadable(s"the run's schedule could not be read: ${e.described}")
        )
      case Right((principal, from)) =>
        Delegation.forGrit(principal) match {
          case Left(why) => Spawning.Begun(d.digest, Spawning.Began.Unstarted(why))
          case Right(()) => Spawning.begin(env.spawning, d.digest, d.believed, d.asked, from)
        }
    }
  }

  /** [[grit.core.act.Keeping.later]]'s step. */
  val later: Flow[MovesEnv, Later, Nothing, Either[String, ScheduleId]] = {
    given Journaled[Either[String, ScheduleId]] =
      MovesJournal.kept[ScheduleId](using MovesJournal.booked)
    Flow.step(
      Step.transact[MovesEnv, Later, Either[String, ScheduleId]](Laters.move, _.acting.subject)(
        env =>
          l => {
            val id = ScheduleId.booked(l.acting.turn, MoveName.value(l.name))
            env.records.schedules
              .book(id, l.job, l.params, l.at, l.grace, l.integrity, env.clock.now())
              .map(_ => id)
              .left
              .map(_.described)
          }
      )
    )
  }

  /** A piece move's step: what [[grit.core.act.Keeping.piece]] says it does, admitting its file
    * in a read and keeping its pieces through `jot`, each as the acting's subject, with no
    * transaction held while the file is read; its result, or why nothing was kept.
    */
  val piece: Step[KeepingEnv, Piece, Either[String, Pieced]] = {
    given Journaled[Either[String, Pieced]] = MovesJournal.kept[Pieced](using MovesJournal.pieced)
    Step[KeepingEnv, Piece, Either[String, Pieced]](Piecings.move)(env =>
      p => {
        val (subject, at) = (p.acting.subject, env.moves.clock.now())
        val done: Either[StoreError, Pieced] = p.piecing match {
          case Piecing.Withdraw(gone) =>
            env.jot.write(subject)(Piecing.withdrawn(gone, p.keeper, at).map(Pieced.Withdrawn(_)))
          case relabel: Piecing.Relabel =>
            env.jot.write(subject)(Piecing.relabelled(relabel, p.keeper, p.integrity, at))
          case mark: Piecing.Mark => env.jot.write(subject)(Piecing.marked(mark, p.keeper, at))
          case survey: Piecing.Survey =>
            val formats = env.files.formats
            env.moves.db.read(subject)(
              Piecing.due(survey, p.keeper, formats.reads, formats.first)
            )
          case read: Piecing.Read =>
            treeOf(env, subject, read.file).flatMap { file =>
              env.jot.write(subject)(
                Piecing.kept(read, file, p.keeper, p.integrity, env.moves.records.estimator, at)
              )
            }
        }
        done.left.map(_.described)
      }
    )
  }

  /** The name the sender gave the file `env`'s area keeps under `file`, and its tree as the
    * area's formats read it; or why it is unread, the area's words; or the store's failure.
    */
  private def treeOf(
      env: KeepingEnv^,
      subject: Subject,
      file: FileHandle
  ): Either[StoreError, Either[String, (String, Understood)]] =
    env.moves.db.read(subject)((tx: Tx^) ?=> Right(env.files.admit(file))).flatMap {
      case Left(FileError.Store(e)) => Left(e)
      case Left(other) => Right(Left(other.message))
      case Right(admitted) =>
        env.files.open(admitted)(o => o.tree(env.files.formats)) match {
          case Left(FileError.Store(e)) => Left(e)
          case Left(other) => Right(Left(other.message))
          case Right(Left(unread)) => Right(Left(unread.message))
          case Right(Right(tree)) => Right(Right((admitted.record.name, tree)))
        }
    }

  /** The pins a move's ask is made under: the summary role's ([[Summaries]]) for every ask but
    * a dreaming job's summary, which is the dream role's ([[Dreams]]).
    */
  private val Summaries: Catalog -> Pins = _.pin.summary
  private val Dreams: Catalog -> Pins = _.dream

  /** Whether an ask may be made, read in one transaction for `acting`'s subject: the label
    * what it is made from may hold, and the first of the catalog's pins for `role` cleared
    * for what that read knew; or its refusal, under `digest`, when [[admits]] refuses it, no
    * catalog reads, or no pin is cleared.
    */
  private def admitted(
      records: MoveRecords,
      models: Models^,
      db: Db^,
      clock: Clock^,
      acting: Acting,
      role: Catalog -> Pins,
      digest: String
  ): Either[AskMade, (Label, Pinned)] =
    admits(records, db, clock, acting, digest).flatMap { (at, routed) =>
      models.catalog() match {
        case Left(why) =>
          Left(AskMade.Refused(AskMade.Kind.Model, s"no model catalog: $why", digest))
        case Right(catalog) =>
          routed
            .cleared(role(catalog))
            .map(pins => (at, pins.first))
            .toRight(uncleared(Uncleared(routed.classification.label), "no model", digest))
      }
    }

  /** An ask refused, under `digest`, because `what` it could go to is cleared for `u`. */
  private def uncleared(u: Uncleared, what: String, digest: String): AskMade =
    AskMade.Refused(
      AskMade.Kind.Uncleared,
      s"$what cleared for ${Label.written(u.classification)}",
      digest,
      Some(u.classification)
    )

  /** Whether `acting`'s allowance admits an ask, read in one transaction for its subject: the
    * label what it is made from may hold, and what that read was routed for; or its refusal,
    * under `digest`, when the store fails or the allowance does not admit it.
    */
  private def admits(
      records: MoveRecords,
      db: Db^,
      clock: Clock^,
      acting: Acting,
      digest: String
  ): Either[AskMade, (Label, Routed)] =
    admission(
      records,
      db,
      clock,
      acting.allowance,
      acting.turn.conversationId,
      acting.subject
    ) match {
      case Left(e) => Left(AskMade.Refused(AskMade.Kind.Store, e.described, digest))
      case Right((false, _, _)) =>
        val why = acting.allowance match {
          case Allowance.Capped(_) => SpendCapped
          case Allowance.Admitted | Allowance.Daily(_) => Capped
        }
        Left(AskMade.Refused(AskMade.Kind.Capped, why, digest))
      case Right((true, at, routed)) => Right((at, routed))
    }

  /** Whether `allowance` admits an ask now, read in one transaction for `subject`, with the
    * label what it is made from may hold and what that read was routed for.
    */
  private[moves] def admission(
      records: MoveRecords,
      db: Db^,
      clock: Clock^,
      allowance: Allowance,
      conversation: ConversationId,
      subject: Subject
  ): Either[StoreError, (Boolean, Label, Routed)] =
    db.read(subject)((tx: Tx^) ?=>
      Asking
        .admits(allowance, conversation, records.spending, clock.now())
        .map((_, Tx.floor(tx), Routed.of))
    )

  /** The cost of a classifier's call, replying `reply` to `request`, served by `upstream`:
    * charged however its answers read.
    */
  private[moves] def classified(
      records: MoveRecords,
      request: Request,
      reply: Reply,
      upstream: Option[String]
  ): AskMade.Call =
    AskMade.Call(
      reply.model,
      reply.usage,
      records.estimator.system(Request.json(request).render()),
      upstream
    )

  /** `calls`' costs recorded for `turn`, kept under `workflow`: the first under `base`, the first repair's under
    * `{base}:repair`, a later one's under `{base}:repair{i}`. Each id is this move's alone, so
    * one recorded already is its own earlier record.
    */
  private def costed(
      ledger: UsageLedger,
      turn: TurnRef,
      workflow: WorkflowId,
      base: String,
      calls: Vector[AskMade.Call]
  )(using Tx^): Either[String, Unit] =
    calls.zipWithIndex
      .foldLeft[Either[StoreError, Unit]](Right(())) { case (done, (c, i)) =>
        done.flatMap { _ =>
          val entry = EntryId(i match {
            case 0 => base
            case 1 => s"$base:repair"
            case _ => s"$base:repair$i"
          })
          Asking.cost(
            ledger,
            entry,
            turn,
            workflow,
            c.model,
            c.upstream,
            c.usage,
            c.estimate
          ) match {
            case Left(StoreError.DuplicateId(_)) => Right(())
            case other => other
          }
        }
      }
      .left
      .map(_.described)

  /** Why a classifier gave no answer that reads. */
  def unanswered(error: ClassifierError): String = error match {
    case ClassifierError.Unavailable(cause) => s"the classifier is unavailable: $cause"
    case ClassifierError.Refused(cause) => s"the classifier refused the request: $cause"
    case ClassifierError.Unreadable(why) => s"the classifier's answers do not read: $why"
  }

  /** A call's `call:{n}` body: whom the call is made for, the advert at its service's place,
    * its entry for its tool, its arguments bound to it, and its request written for the edge
    * serving there, answered with its refusal when this transaction may not send it.
    */
  private def dispatch(records: MoveRecords, c: Call)(using Tx^): CallMade = {
    val digest = c.digest
    def unsent(kind: CallMade.Kind, why: String): Either[CallMade, Nothing] =
      Left(CallMade.Unsent(kind, why, digest))
    def stored[A](e: Either[StoreError, A]): Either[CallMade, A] =
      e.left.map(err => CallMade.Unsent(CallMade.Kind.Store, err.described, digest))
    val place = c.service.place
    val unserved = failed(Calling.unserved(c.service))
    val made = for {
      principal <- stored(
        Calling.principal(c.acting.actsFor, c.cs, records.askers, records.schedules)
      ).flatMap(_.fold(unsent(CallMade.Kind.Refused, Nobody))(Right(_)))
      advert <- stored(records.edges.serving(place))
        .flatMap(_.fold(unsent(CallMade.Kind.Unserved, unserved))(Right(_)))
      set <- stored(records.toolSets.get(advert.tools))
      entry <- set
        .named(c.tool)
        .fold(unsent(CallMade.Kind.Unadvertised, unadvertised(c.service, c.tool)))(Right(_))
      hosted <- bound(entry, c.cs, c.arguments, c.believed).left.map(why =>
        CallMade.Unsent(CallMade.Kind.Refused, why, digest)
      )
      // A job's run holds no routed classification: it sends at what its transaction knows.
      request = Calling.request(c.cs, hosted, place, Permit.Free, principal, Tx.classification)
      refusal = ToolRequests.refusal(request)
      went <- stored(
        Calling.dispatch(records.requests, records.edges, place, Vector(request))
      )
      _ <- if (went) Right(()) else unsent(CallMade.Kind.Unserved, unserved)
      _ <- refusal.fold[Either[CallMade, Unit]](Right(()))(o =>
        unsent(CallMade.Kind.Refused, failed(o))
      )
    } yield CallMade.Sent(digest)
    made.merge
  }

  /** A call of `entry` with `arguments`, `believed` at that, bound as an advertised tool is: its
    * destination read from the arguments' `to`; why not, when it asks first, its arguments do
    * not bind, or they are believed less than it requires
    * ([[grit.core.tool.CallError.Withheld]]).
    */
  private def bound(
      entry: ToolSet.Entry,
      cs: CallSlot,
      arguments: ujson.Obj,
      believed: Integrity
  ): Either[String, Bound.Hosted] =
    Hosted.advertised(entry) match {
      case None => Left(failed(Calling.unapproved(entry.name)))
      case Some(offered) =>
        // A planner's arguments are its code's, not a model's: nothing is repaired, and they
        // are stamped as believed.
        val asSent = Repairs(NameRepair.AsSent, Set.empty)
        val sent = Mint.tainted[AssistantBlock.ToolCall](
          AssistantBlock.ToolCall(ToolCallId(cs.key), ToolName.value(entry.name), arguments),
          believed
        )
        Toolbox
          .of[{}](offered)
          .left
          .map(_ => "unreachable: one tool")
          .flatMap(_.bind(sent, asSent).left.map(_.message))
          .flatMap {
            case h: Bound.Hosted => Right(h)
            case _ => Left(s"${ToolName.value(entry.name)} is not a hosted tool")
          }
    }

  /** What an outcome read is to a planner, its answer holding nothing above `at` and believed
    * at `believed`.
    */
  private def called(read: Outcome.Read, at: Label, believed: Integrity): Called =
    read.outcome match {
      case Outcome.Done(text, _, _, _, _) =>
        Called.Done(Mint.tainted(Answer(text, read.stated), believed), at)
      case Outcome.Interrupted => Called.Interrupted
      case other => Called.Failed(failed(other))
    }

  private def failed(o: Outcome): String =
    o.result(ToolCallId("move")).content

  private def unadvertised(service: Service, tool: ToolName): String =
    s"${service.name} does not offer ${ToolName.value(tool)}, so this call did not run."

  private val Nobody = "There is nobody to make this call for, so it did not run."

  private val Changed = "its strand's messages changed since its scan"

  private val Unsorted = "it read nothing to place, or nothing to place it among"

  private[moves] val Capped = "The day's spend reached its cap, so no model was asked."

  private val SpendCapped =
    "The conversation's spend reached its spend cap, or some of it was not priced, so no model was asked."

}
