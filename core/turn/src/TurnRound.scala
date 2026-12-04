package grit.turn

import java.time.Instant

import scala.concurrent.duration.FiniteDuration
import scala.jdk.DurationConverters.ScalaDurationOps

import grit.act.phase.{Calling, SendBackSteps, SpawnEnv, SpawnSteps, Spawning}
import grit.core.act.{Acting, ActsFor, Allowance, Delegated, Extraction, Gates}
import grit.core.approval.Approval
import grit.core.durable.{Flow, Observed, Step, StepName}
import grit.core.edge.Permit
import grit.core.id.{EntryId, ToolCallId, TurnRef}
import grit.core.message.Message
import grit.core.place.Place
import grit.core.store.{EntryStore, Tx}
import grit.core.tool.{Bound, Delegate, ToolName}
import grit.core.visibility.{Integrity, Subject}

import TurnLoop.{Next, Pending, Round}
import TurnTools.{Kind, Settled, Slot}
import TurnJournal.given

/** A turn's tool loop, as a flow: each round's `gate:n`, its model call
  * `ask:n`, and, for a reply that calls tools ([[TurnLoop.next]]), its `ask:n:record`, its free
  * hosted calls sent to each place together (`call:n:send` to the workspace,
  * `call:n:send:{place}` to a service it reaches), and each call settled in order: in its
  * `call:n:j`, after `call:n:j:approve` and a person's answer for one that asks, and after a
  * hosted call's own steps ([[TurnHosted.settle]]). Until a reply answers, or a step fails. Its
  * bodies act through an [[Env]]; what crosses its rounds is [[Progress]], on the wire.
  */
private[turn] object TurnRound {

  /** What a turn's rounds act through: each member the body of a step, or what one reads. A
    * call is read against what its round offers, stamped at `at.level` ([[TurnTools.read]]),
    * by each member that takes it, every time: what it binds to never leaves this. It has no
    * capture-set parameter, and everything it hands out is pure or captures it alone, so no
    * runner of a call can reach the loop's state on the wire.
    */
  trait Env {

    /** `gate:n`'s body: round `at.round`'s gate, decided from the turn's start for the first
      * round and from `at.level` after; [[TurnFailure.OverCap]] when the turn is a spawned
      * child's and its spend cap no longer admits an ask, so the round makes no call.
      */
    def gate(at: Progress): Either[TurnFailure, Gated]

    /** The body of round `at.round`'s model call: the model's reply. */
    def call(at: Progress): Either[TurnFailure, Message.Assistant]

    /** `ask:n:record`'s body: `reply`, the reply to `at.round` that called tools, kept, and
      * what each of its `calls` is. Fails, as every member here does, when the tools the round
      * offers no longer make one toolbox, which `record-window` checked in the run that
      * recorded it ([[TurnFlow]]), and as `TurnFailure.Store` when its offer's tool set or
      * prompt, or its route's profile, is not kept ([[TurnHosting.offered]],
      * [[Turn.Routed.picked]]).
      */
    def record(at: Progress, reply: Message.Assistant, calls: Vector[Pending])(using
        Tx^
    ): Either[TurnFailure, Kept]

    /** `pending`, the call at `slot` of round `at.round`, bound to its hosted tool. Fails, as
      * each member below that binds a call does, with [[TurnFailure.ToolsChanged]] when it
      * binds otherwise than its round recorded.
      */
    def hosted(at: Progress, slot: Slot, pending: Pending): Either[TurnFailure, Bound.Hosted]

    /** What a person is shown of `call`, whose tool asks them first, and how long it waits for
      * their answer: the lesser of its tool's wait and its loop's ([[Calling.gate]]).
      */
    def asked(call: Call): Either[TurnFailure, grit.act.phase.Gated.Ask]

    /** The `call:n:j` body of `call`, refused or free: answered with its outcome, unrun, at
      * the turn's level, or run, an extraction it makes made through `raise`.
      */
    def settle(call: Call, raise: Extraction.Raising^): Either[TurnFailure, Settled]

    /** The `call:n:j` body of `call`, gated, answered by `approval`
      * ([[TurnTools.Settling.decide]]).
      */
    def decide(call: Call, approval: Approval): Either[TurnFailure, Settled]

    /** Where a call's child is recorded, started, ended and read, among the types the turn's
      * deployment declares ([[Spawning.spawn]]).
      */
    def spawning: SpawnEnv^{this}

    /** The `call:n:j` body of `asked`, which handed its task to a child that came to `came`:
      * answered unrun as [[grit.core.act.Delegated.said]] says, from the type its round
      * recorded, a reply believed at the child's integrity met with the turn's level
      * ([[TurnDelegate.believed]]), anything else at the turn's level.
      */
    def delegated(asked: Delegation, came: Delegated): Either[TurnFailure, Settled]

    /** Where the calls' results are kept. */
    def settling: TurnTools.Settling^{this}

    /** The time a step's body dates what it keeps. */
    def now(): Instant

    /** Where hosted calls go. */
    def hosting: TurnHosting
  }

  /** A step's input, of round `round`. */
  trait OfRound {
    def round: Round
  }

  /** A step's input, of the call at `slot`. */
  trait OfCall {
    def slot: Slot
  }

  /** What a turn's loop runs under: `turn`, offering what `offer` names, its calls made as
    * `routed` says over `seen`, what its requests show before its own entries, as `budget` allows, `asked` the classification its
    * model is asked about when the classifier was unsure; a call that asks a person first
    * waits at most `answerWithin`, as [[gates]] says.
    */
  final case class Looping(
      turn: TurnRef,
      offer: TurnOffer.Recorded,
      routed: Turn.Routed,
      seen: TurnShown.Seen,
      asked: Option[TurnAgenda.Classification],
      budget: TurnLoop.Rounds,
      answerWithin: FiniteDuration
  ) {

    /** What becomes of a call whose tool asks a person first: under a spawned child's root, the
      * gates [[grit.core.act.Delegation.narrowed]] gives a child; else its asker's, for
      * `answerWithin`.
      */
    def gates: Gates = offer.root match {
      case TurnOffer.Root.Spawned(_) => Gates.Closed
      case TurnOffer.Root.Addressed | TurnOffer.Root.Heard | TurnOffer.Root.Named |
          TurnOffer.Root.ByName | TurnOffer.Root.Occasion =>
        Gates.Asker(answerWithin)
    }
  }

  /** Where a turn's loop, run under `looping`, stands at round `round`: for a gated turn, the
    * gate of each round so far, by its index; and every reply so far, as the model sent it,
    * the first first: the verdict on the message's item is read from the first and checked
    * against them all.
    */
  final case class Progress(
      looping: Looping,
      round: Round,
      gates: Map[Int, Gated],
      replies: Vector[Message.Assistant]
  ) extends OfRound {

    /** The turn's level, what its rows are believed at: its first gate's, met with each later
      * one's in turn; [[Integrity.Authority]] before any.
      */
    def level: Integrity =
      Integrity.meetAll(gates.values.map(_.level)).getOrElse(Integrity.Authority)

    /** The loop's budget after the replies so far ([[TurnLoop.Rounds.after]]). */
    def budget: TurnLoop.Rounds = looping.budget.after(replies)

    /** Whether a turn answering here ended at its limit: this round is its budget's ending
      * ([[TurnLoop.asksStatus]]), on a turn briefed for one task, its last call with tools or
      * after, and its reply did not declare the task done ([[TurnLoop.declared]]); on a
      * conversing one, its last call or after.
      */
    def atLimit: Boolean = {
      val cut = budget
      val handoff = looping.offer.handoff
      // A cut turn that never declared, as where a provider cannot force task_status, goes on:
      // a needless turn costs less than a task left half done as if finished.
      val done = replies.lastOption
        .flatMap(TurnLoop.declared(cut, handoff, round, _))
        .exists(_.state == TaskStatus.State.Done)
      // A conversing turn answering on its last call with tools was told so and answered.
      val last = TurnLoop.declares(handoff) || round.index >= cut.last.index
      TurnLoop.asksStatus(cut, round) && last && !done
    }

    private[TurnRound] def gatedBy(gate: Gated): Progress =
      copy(gates = gates.updated(round.index, gate))
  }

  /** What a turn's loop is allowed: `budget`, its model calls and input limit, and `answerWithin`, the longest
    * a call that asks a person first waits for them. Recorded with the turn's window, so a
    * rerun keeps the limits its turn started under.
    */
  final case class Limits(budget: TurnLoop.Rounds, answerWithin: FiniteDuration)

  /** What a round whose reply called tools kept: the reply, as `reply`, and what each of its
    * calls is, in order, as the run that kept it read them.
    */
  final case class Kept(reply: EntryId, kinds: Vector[Kind])

  /** A loop that answered with `answer`, the reply to `at.round` with its calls dropped. */
  final case class Looped(answer: Message.Assistant, at: Progress)

  /** A loop that ended for `failure`, where `at` says. */
  final case class Stalled(failure: TurnFailure, at: Progress)

  /** What the model call `ask:round` shows a reader of the turn's history: that round `round`
    * (from 0) was asked.
    */
  final case class AskRecorded(round: Int) extends Observed

  /** The call `pending` of `at.round`'s reply, at `slot`, bound as `kind`; `sent`, whether its
    * round's free hosted calls to its place reached a serving edge.
    */
  final case class Call(at: Progress, slot: Slot, pending: Pending, kind: Kind, sent: Boolean)
      extends OfCall {
    def id: ToolCallId = pending.call.id

    /** Which steps settle it, by its kind: its own step (`Left(Left)`), a child's steps then its
      * own (`Left(Right)`), its own step once a person approves it (`Right(Left)`), or an
      * edge's (`Right(Right)`).
      */
    def routing: Either[Either[Call, Delegation], Either[Call, Hosting]] = kind match {
      case Kind.Refused | Kind.Free => Left(Left(this))
      case Kind.Delegating(asked) => Left(Right(Delegation(this, asked)))
      case Kind.Gated => Right(Left(this))
      case Kind.Hosted(tool, asks, place) => Right(Right(Hosting(this, tool, asks, place)))
    }
  }

  /** `call`, whose `asked` is a run started or findings sent back to one. */
  final case class Delegation(call: Call, asked: Delegate) extends OfCall {
    def slot: Slot = call.slot
  }

  /** `call`, of a hosted tool `tool` at `place`, which `asks` a person first or not. */
  final case class Hosting(call: Call, tool: ToolName, asks: Boolean, place: Option[Place])
      extends OfCall {
    def slot: Slot = call.slot
  }

  /** The names of the loop's steps, and of a person's wait, and how a name is read back: the
    * one home of each. Round n's model call is `ask:n`, its record `ask:n:record`, its gate
    * `gate:n`; call j of its reply is `call:n:j`, with its phases `call:n:j:{phase}`; its free
    * hosted calls are sent in `call:n:send` to the workspace and `call:n:send:{place}` to a
    * service it reaches.
    */
  object Names {
    val gate: StepName[OfRound] = StepName.keyed[OfRound]("gate")(r => Step.Gate(n(r)).key)
    val ask: StepName[OfRound] = StepName.keyed[OfRound]("ask")(r => Step.Ask(n(r)).key)
    val record: StepName[OfRound] = StepName.keyed[OfRound]("ask")(r => Step.Record(n(r)).key)
    val send: StepName[OfRound] = StepName.keyed[OfRound]("call")(r => Step.Send(n(r), None).key)
    val sendTo: StepName[Sending] =
      StepName.keyed[Sending]("call")(s => Step.Send(n(s), Some(s.place.written)).key)
    val call: StepName[OfCall] = StepName.keyed[OfCall]("call")(c => Step.Call(n(c), j(c)).key)
    val approve: StepName[OfCall] =
      StepName.keyed[OfCall]("call")(c => Step.Approve(n(c), j(c)).key)
    val dispatch: StepName[OfCall] =
      StepName.keyed[OfCall]("call")(c => Step.Dispatch(n(c), j(c)).key)
    val expire: StepName[OfCall] = StepName.keyed[OfCall]("call")(c => Step.Expire(n(c), j(c)).key)
    val abandon: StepName[OfCall] =
      StepName.keyed[OfCall]("call")(c => Step.Abandon(n(c), j(c)).key)

    /** A person's time to answer about a call: a wait's label, never recorded. */
    val answer: StepName[OfCall] = StepName.keyed[OfCall]("call")(c => Step.Wait(n(c), j(c)).key)

    /** The steps of a call that spawns a child ([[Spawning.spawn]]), its wait for the child's
      * ring, `call:n:j:await`, a label never recorded.
      */
    def spawning[I <: OfCall]: SpawnSteps[I] = SpawnSteps[I](
      StepName.keyed[OfCall]("call")(c => Step.Narrow(n(c), j(c)).key),
      StepName.keyed[OfCall]("call")(c => Step.Spawn(n(c), j(c)).key),
      StepName.keyed[OfCall]("call")(c => Step.Await(n(c), j(c)).key),
      StepName.keyed[OfCall]("call")(c => Step.Ended(n(c), j(c)).key),
      StepName.keyed[OfCall]("call")(c => Step.Read(n(c), j(c)).key)
    )

    /** The steps of a call that sends findings back to a run ([[Spawning.sendBack]]):
      * `call:n:j:narrow`, `call:n:j:next`, `call:n:j:await` (a label never recorded) and
      * `call:n:j:read`.
      */
    def sendingBack[I <: OfCall]: SendBackSteps[I] = SendBackSteps[I](
      StepName.keyed[OfCall]("call")(c => Step.Narrow(n(c), j(c)).key),
      StepName.keyed[OfCall]("call")(c => Step.Next(n(c), j(c)).key),
      StepName.keyed[OfCall]("call")(c => Step.Await(n(c), j(c)).key),
      StepName.keyed[OfCall]("call")(c => Step.Read(n(c), j(c)).key)
    )

    /** A step of the loop, by its round `round` and, for one of a call, the call's `index`. */
    enum Step {
      case Ask(round: Int)
      case Record(round: Int)
      case Gate(round: Int)
      case Send(round: Int, place: Option[String])
      case Call(round: Int, index: Int)
      case Approve(round: Int, index: Int)
      case Wait(round: Int, index: Int)
      case Dispatch(round: Int, index: Int)
      case Expire(round: Int, index: Int)
      case Abandon(round: Int, index: Int)
      case Narrow(round: Int, index: Int)
      case Spawn(round: Int, index: Int)
      case Next(round: Int, index: Int)
      case Await(round: Int, index: Int)
      case Ended(round: Int, index: Int)
      case Read(round: Int, index: Int)

      /** The name this step is recorded under, or a wait labelled. */
      def name: String = s"$family:$key"

      private def family: String = this match {
        case Ask(_) | Record(_) => ask.family
        case Gate(_) => gate.family
        case _ => call.family
      }

      private[Names] def key: String = this match {
        case Ask(n) => s"$n"
        case Record(n) => s"$n:record"
        case Gate(n) => s"$n"
        case Send(n, None) => s"$n:send"
        case Send(n, Some(place)) => s"$n:send:$place"
        case Step.Call(n, j) => s"$n:$j"
        case Approve(n, j) => s"$n:$j:approve"
        case Wait(n, j) => s"$n:$j:wait"
        case Dispatch(n, j) => s"$n:$j:dispatch"
        case Expire(n, j) => s"$n:$j:expire"
        case Abandon(n, j) => s"$n:$j:abandon"
        case Narrow(n, j) => s"$n:$j:narrow"
        case Spawn(n, j) => s"$n:$j:spawn"
        case Next(n, j) => s"$n:$j:next"
        case Await(n, j) => s"$n:$j:await"
        case Ended(n, j) => s"$n:$j:ended"
        case Read(n, j) => s"$n:$j:read"
      }
    }

    object Step {

      /** The step `name` names; `None` for a name that is not the loop's. */
      def of(name: String): Option[Step] =
        name.split(":", 5).toVector match {
          case Vector(f, Num(n)) if f == ask.family => Some(Ask(n))
          case Vector(f, Num(n), "record") if f == ask.family => Some(Record(n))
          case Vector(f, Num(n)) if f == gate.family => Some(Gate(n))
          case Vector(f, Num(n), "send") if f == call.family => Some(Send(n, None))
          case Vector(f, Num(n), "send", place, rest*) if f == call.family =>
            Some(Send(n, Some((place +: rest).mkString(":"))))
          case Vector(f, Num(n), Num(j)) if f == call.family => Some(Step.Call(n, j))
          case Vector(f, Num(n), Num(j), phase) if f == call.family =>
            phase match {
              case "approve" => Some(Approve(n, j))
              case "wait" => Some(Wait(n, j))
              case "dispatch" => Some(Dispatch(n, j))
              case "expire" => Some(Expire(n, j))
              case "abandon" => Some(Abandon(n, j))
              case "narrow" => Some(Narrow(n, j))
              case "spawn" => Some(Spawn(n, j))
              case "next" => Some(Next(n, j))
              case "await" => Some(Await(n, j))
              case "ended" => Some(Ended(n, j))
              case "read" => Some(Read(n, j))
              case _ => None
            }
          case _ => None
        }

      private object Num {
        def unapply(s: String): Option[Int] =
          Option.when(s.forall(_.isDigit))(s).flatMap(_.toIntOption)
      }
    }

    private def n(r: OfRound): Int = r.round.index
    private def n(c: OfCall): Int = c.slot.round.index
    private def j(c: OfCall): Int = c.slot.index
  }

  /** The loop from its first round, run under its input: its hosted calls go to the places its
    * offer gives them, sent as its pins say.
    */
  def flow: Flow[Env, Looping, Stalled, Looped] =
    Flow
      .pass[Looping]
      .map(l => Progress(l, Round.First, Map.empty, Vector.empty))
      .andThen(Flow.loop(round))

  /** What a row `turn` writes is believed at: `believed`, its level once it reached its loop
    * ([[Progress.level]]), or, for a turn that ended before it, what its entries say
    * ([[EntryStore.believed]]).
    */
  private[turn] def believedAt(entries: EntryStore, turn: TurnRef, believed: Option[Integrity])(
      using Tx^
  ): Either[TurnFailure, Integrity] =
    believed.fold(entries.believed(turn).left.map(TurnFailure.ofStore))(Right(_))

  /** A person asked about `call` in `call:n:j:approve`, shown what its tool asks them, then
    * their answer, waited for as long as [[Env.asked]] gives them ([[Calling.approval]]); why
    * the ask was not kept, when it was not, and nothing waited for.
    */
  private[turn] val approved: Flow[Env, Call, Nothing, Either[TurnFailure, Approval]] = {
    val asked = Step.transact[Env, Call, Either[TurnFailure, Asked]](
      Names.approve,
      c => Subject.Turn(c.slot.turn)
    )(r =>
      c =>
        (tx: Tx^) ?=> {
          val at = r.now()
          r.asked(c)
            .flatMap(a =>
              TurnTools
                .ask(r.settling.entries, c.slot, c.id, a.shown, at, at.plus(a.within.toJava))
                .map(Asked(_, Some(a.within)))
            )
        }
    )
    Flow
      .step(asked)
      .keeping
      .map((c, kept) => kept.map(a => Waiting(c, a.within.getOrElse(c.at.looping.answerWithin))))
      .andThen(Calling.approval[Waiting](Names.answer, _.call.id, _.within).right)
  }

  /** What `call:n:j:approve` kept: the ask entry `entry`, and how long its call waits for an
    * answer, `None` for an ask recorded before each call kept its own wait, which waits its
    * loop's ([[Limits.answerWithin]]).
    */
  private[turn] final case class Asked(entry: EntryId, within: Option[FiniteDuration])

  /** A gated call, `call`, waiting up to `within` for a person's answer. */
  private final case class Waiting(call: Call, within: FiniteDuration) extends OfCall {
    def slot: Slot = call.slot
  }

  /** A reply to `at.round` that called tools, its `calls` to settle before the call `next`. */
  private final case class Settle(
      at: Progress,
      reply: Message.Assistant,
      calls: Vector[Pending],
      next: Round
  ) extends OfRound {
    def round: Round = at.round
  }

  /** `at.round`'s calls, each at its slot, bound as its kind, before the call `next`. */
  private final case class Slotted(at: Progress, next: Round, calls: Vector[(Slot, Pending, Kind)])

  /** `calls` of `at.round`'s reply, free and hosted at `place`, sent together. */
  final case class Sending(at: Progress, place: Place, calls: Vector[(Slot, Pending)])
      extends OfRound {
    def round: Round = at.round
  }

  /** `at.round`'s calls, to settle in order before the call `next`. */
  private final case class Calls(at: Progress, next: Round, calls: Vector[Call])

  /** A gated call, answered by `approval`. */
  private final case class Decided(call: Call, approval: Approval) extends OfCall {
    def slot: Slot = call.slot
  }

  /** One round: its gate, its call, and, when its reply called tools, those calls settled. */
  private def round: Flow[Env, Progress, Stalled, Either[Progress, Looped]] = {
    val gate = Step[Env, Progress, Either[TurnFailure, Gated]](Names.gate)(r => at => r.gate(at))
    val gating = Flow.decide(gate)((at, g) => stalling(at)(g.map(at.gatedBy)))
    val calling = Step[Env, Progress, Either[TurnFailure, Message.Assistant]](
      Names.ask,
      at => Some(AskRecorded(at.round.index))
    )(r => at => r.call(at))
    gating
      .andThen(Flow.decide(calling)(replied))
      .andThen(
        Flow.either(
          Flow.either(
            settles.map[Either[Progress, Looped]](Left(_)),
            Flow.either(retried, doneEarly)
          ),
          Flow.pass[Looped].map[Either[Progress, Looped]](Right(_))
        )
      )
  }

  /** The patch under which a reply to the budget's last call that calls a tool is refused and
    * that call made once more (ADR 0004); a history from before it answered that reply, its
    * calls dropped.
    */
  val LastCallRefused: String = "last-call-refused"

  /** A reply to the budget's last call that called a tool ([[Next.Again]]): `settle`, its calls
    * each refused, before the last call made once more; `before`, how the round ended for a
    * history recorded before the patch `last-call-refused`.
    */
  private final case class Retry(settle: Settle, before: Either[Stalled, Looped])

  /** The patch under which a turn briefed for one task whose reply calls task_status alone,
    * declaring done, before the turn is ending, ends with its handoff (ADR 0004); a history from
    * before it refused that call as early and went on.
    */
  val DoneEarly: String = "task-status-done-early"

  /** A reply declaring done early ([[Next.DoneEarly]]): how the round ends, `after`; `before`,
    * its call settled refused, for a history recorded before the patch `task-status-done-early`.
    */
  private final case class Early(before: Settle, after: Either[Stalled, Looped])

  /** What a round does after its call came to `called`: ends, answers, settles its calls, or
    * settles them refused and makes the last call again.
    */
  private def replied(
      at: Progress,
      called: Either[TurnFailure, Message.Assistant]
  ): Either[Stalled, Either[Either[Settle, Either[Retry, Early]], Looped]] =
    called match {
      case Left(failure) => Left(Stalled(failure, at))
      case Right(reply) =>
        val now = at.copy(replies = at.replies :+ reply)
        TurnLoop.next(now.budget, at.looping.offer.handoff, at.round, reply) match {
          case Next.Ends(ending) => ends(now, ending).map(Right(_))
          case Next.Settle(calls, next) => Right(Left(Left(Settle(now, reply, calls, next))))
          case Next.Again(calls, next, before) =>
            Right(Left(Right(Left(Retry(Settle(now, reply, calls, next), ends(now, before))))))
          case Next.DoneEarly(calls, next, ending) =>
            Right(Left(Right(Right(Early(Settle(now, reply, calls, next), ends(now, ending))))))
        }
    }

  /** After a reply that declared done early: the round's ending; a history recorded before the
    * patch `task-status-done-early` holds the call settled refused here instead, and goes on to
    * the round after, as it did then (ADR 0004).
    */
  private def doneEarly: Flow[Env, Early, Stalled, Either[Progress, Looped]] =
    Flow.patch[Env, Early, Stalled, Either[Progress, Looped]](DoneEarly)(
      Flow.pass[Early].map(_.before).andThen(settles.map[Either[Progress, Looped]](Left(_))),
      Flow.fromEither[Early, Stalled, Either[Progress, Looped]](_.after.map(Right(_)))
    )

  /** How the round `now` stands at, its reply the last of `now.replies`, ends as `ending`. */
  private def ends(now: Progress, ending: TurnLoop.Ended): Either[Stalled, Looped] =
    ending match {
      case TurnLoop.Ended.Answer(answer) => Right(Looped(answer, now))
      case TurnLoop.Ended.Silent(_) =>
        val said =
          s"the reply to ${Names.Step.Ask(now.round.index).name} said nothing and called no tool"
        Left(Stalled(TurnFailure.Model(said), now))
      case TurnLoop.Ended.OutOfOutput(reply) =>
        Left(Stalled(TurnFailure.OutOfOutput(reply.usage.output), now))
    }

  /** After a reply to the budget's last call that called a tool: its calls settled, each
    * refused, then the round after, the last call made once more. A history recorded before the
    * patch `last-call-refused` holds the round's ending here instead, and ends as it did then
    * (ADR 0004).
    */
  private def retried: Flow[Env, Retry, Stalled, Either[Progress, Looped]] =
    Flow.patch[Env, Retry, Stalled, Either[Progress, Looped]](LastCallRefused)(
      Flow.fromEither[Retry, Stalled, Either[Progress, Looped]](_.before.map(Right(_))),
      Flow.pass[Retry].map(_.settle).andThen(settles.map[Either[Progress, Looped]](Left(_)))
    )

  /** A reply's calls settled: the reply kept with what each of its calls is, its free hosted
    * calls sent, and each call settled in order; then the round after.
    */
  private def settles: Flow[Env, Settle, Stalled, Progress] = {
    val record = Step.transact[Env, Settle, Either[TurnFailure, Kept]](
      Names.record,
      s => Subject.Turn(s.at.looping.turn)
    )(r => s => (tx: Tx^) ?=> r.record(s.at, s.reply, s.calls))
    Flow
      .decide(record)((s, kept) => stalling(s.at)(kept).flatMap(k => slotted(s, k.kinds)))
      .andThen(
        Flow
          .each[Env, Slotted, Stalled, Sending, (Place, Boolean)](sends)(sending)
          .keeping
          .map((s: Slotted, sent: Vector[(Place, Boolean)]) => calls(s, sent.toMap))
      )
      .andThen(
        Flow
          .each[Env, Calls, Stalled, Call, Unit](_.calls)(one)
          .keeping
          .map((c: Calls, _: Vector[Unit]) => c.at.copy(round = c.next))
      )
  }

  /** `s`'s calls at their slots, bound as `kinds` say. */
  private def slotted(s: Settle, kinds: Vector[Kind]): Either[Stalled, Slotted] =
    stalling(s.at)(
      s.calls
        .zip(kinds)
        .zipWithIndex
        .foldLeft[Either[TurnFailure, Vector[(Slot, Pending, Kind)]]](Right(Vector.empty)) {
          case (acc, ((pending, kind), index)) =>
            for {
              done <- acc
              slot <- Slot.of(s.at.looping.turn, s.at.round, index)
            } yield done :+ ((slot, pending, kind))
        }
        .map(Slotted(s.at, s.next, _))
    )

  /** `s`'s free hosted calls, by the place each goes to, in the order each place is first
    * called; a call whose tool has no place is left out.
    */
  private def sends(s: Slotted): Vector[Sending] = {
    val free = s.calls.collect { case (slot, pending, Kind.Hosted(_, false, Some(place))) =>
      (place, (slot, pending))
    }
    free.map(_._1).distinct.map(place => Sending(s.at, place, free.filter(_._1 == place).map(_._2)))
  }

  /** `s`'s calls, each with whether its place's send reached a serving edge, as `sent` says. */
  private def calls(s: Slotted, sent: Map[Place, Boolean]): Calls =
    Calls(
      s.at,
      s.next,
      s.calls.map { (slot, pending, kind) =>
        val went = kind match {
          case Kind.Hosted(_, _, Some(place)) => sent.getOrElse(place, false)
          case _ => false
        }
        Call(s.at, slot, pending, kind, went)
      }
    )

  /** A send: `call:n:send` to the offer's workspace, else `call:n:send:{place}`. */
  private def sending: Flow[Env, Sending, Stalled, (Place, Boolean)] = {
    def sent(name: StepName[Sending]): Step[Env, Sending, Either[TurnFailure, Boolean]] =
      Step.transact[Env, Sending, Either[TurnFailure, Boolean]](
        name,
        s => Subject.Turn(s.at.looping.turn)
      )(r =>
        s =>
          (tx: Tx^) ?=> {
            val Looping(turn, _, pins, _, _, _, _) = s.at.looping
            val hosted = s.calls.foldLeft[Either[TurnFailure, Vector[(Slot, Bound.Hosted)]]](
              Right(Vector.empty)
            ) { case (acc, (slot, pending)) =>
              acc.flatMap(done => r.hosted(s.at, slot, pending).map(h => done :+ ((slot, h))))
            }
            hosted.flatMap(TurnHosted.dispatch(r.hosting, turn, s.place, _, Permit.Free, pins))
          }
      )
    val send = Flow.branch((s: Sending) =>
      if (s.at.looping.offer.workspace.contains(s.place)) Left(s) else Right(s)
    )(Flow.step(sent(Names.send)), Flow.step(sent(Names.sendTo)))
    send.decided((s, went) => stalling(s.at)(went.map(s.place -> _)))
  }

  /** One call settled: run or answered in its own step, asked about first when gated, or sent
    * to an edge when hosted.
    */
  private def one: Flow[Env, Call, Stalled, Unit] = {
    val here = Extraction.Node.step[Env, Call, Either[TurnFailure, Settled]](Names.call)(r =>
      raise => c => r.settle(c, raise)
    )
    val decided = Step[Env, Decided, Either[TurnFailure, Settled]](Names.call)(r =>
      d => r.decide(d.call, d.approval)
    )
    val gated = approved.keeping
      .map((c, answer) => answer.map(Decided(c, _)))
      .andThen(Flow.step(decided).right[TurnFailure].map(_.flatten))
    val routed = Flow.branch((c: Call) => c.routing)(
      Flow.either(Flow.step(here), delegating),
      Flow.either(gated, TurnHosted.settle)
    )
    routed.decided((c, settled) => stalling(c.at)(settled.map(_ => ())))
  }

  /** A call that hands its task to a child, or sends findings back to one: its child spawned and
    * waited for as [[Spawning.spawn]] says, or its run given findings and waited for as
    * [[Spawning.sendBack]] says, by its parent acting for the turn's asker, admitted, at the turn's
    * gates and believed at the turn's level, its brief believed so too and read within the
    * turn's route; then what it came to answered in `call:n:j`.
    */
  private def delegating: Flow[Env, Delegation, Nothing, Either[TurnFailure, Settled]] = {
    val answered = Step[Env, Came, Either[TurnFailure, Settled]](Names.call)(r =>
      c => r.delegated(c.asked, c.came)
    )
    val spawned = Spawning
      .spawn[Requested](Names.spawning[Requested], _.request)
      .over[Env](r => r.spawning)
      .keeping
      .map((r, came) => Came(r.delegation, came))
    val sentBack = Spawning
      .sendBack[SendingBack](Names.sendingBack[SendingBack], _.sentBack)
      .over[Env](r => r.spawning)
      .keeping
      .map((r, came) => Came(r.delegation, came))
    val requested = Flow.fromEither[Delegation, Either[TurnFailure, Settled], Requested](d =>
      requestOf(d).map(Requested(d, _)).toRight(Left(TurnFailure.Store(Unrequested)))
    )
    val found = Flow.fromEither[Delegation, Either[TurnFailure, Settled], SendingBack](d =>
      sendBackOf(d).map(SendingBack(d, _)).toRight(Left(TurnFailure.Store(Unrequested)))
    )
    val start = Flow.attempt(requested.andThen(spawned).andThen(Flow.step(answered))).map(_.merge)
    val onward = Flow.attempt(found.andThen(sentBack).andThen(Flow.step(answered))).map(_.merge)
    Flow.branch((d: Delegation) =>
      d.asked match {
        case _: Delegate.Start => Left(d)
        case _: Delegate.SendBack => Right(d)
      }
    )(start, onward)
  }

  /** `d`'s request, when it starts a run; `None` only when its slot is not of its turn, which a
    * slot made of the turn's own ref never is, or when it sends findings back to one.
    */
  private def requestOf(d: Delegation): Option[Spawning.Request] = d.asked match {
    case Delegate.Start(agent, task) =>
      val (at, l) = (d.call.at, d.call.at.looping)
      Spawning.Request.of(
        d.slot.call,
        acting(at, l),
        agent,
        task,
        at.level,
        l.routed.bound
      )
    case _: Delegate.SendBack => None
  }

  /** `d`'s send-back, when it sends findings back to a run; `None` when it starts one, or its
    * slot is not of its turn.
    */
  private def sendBackOf(d: Delegation): Option[Spawning.SentBack] = d.asked match {
    case Delegate.SendBack(run, findings) =>
      val (at, l) = (d.call.at, d.call.at.looping)
      Spawning.SentBack.of(d.slot.call, acting(at, l), run, findings, at.level, l.routed.bound)
    case _: Delegate.Start => None
  }

  /** The acting of a turn's call at `at`, in its loop `l`. */
  private def acting(at: Progress, l: Looping): Acting =
    Acting(l.turn, ActsFor.Asker, Allowance.Admitted, l.gates, at.level)

  /** Why a call that spawns or sends findings back is failed when its request cannot be made. */
  private val Unrequested: String = "a spawn's call is not of its own turn"

  /** `delegation`'s call, asked of a child as `request`. */
  private final case class Requested(delegation: Delegation, request: Spawning.Request)
      extends OfCall {
    def slot: Slot = delegation.slot
  }

  /** `delegation`'s call, asked of a run as `sentBack`. */
  private final case class SendingBack(delegation: Delegation, sentBack: Spawning.SentBack)
      extends OfCall {
    def slot: Slot = delegation.slot
  }

  /** What `asked`'s run came to. */
  private final case class Came(asked: Delegation, came: Delegated) extends OfCall {
    def slot: Slot = asked.slot
  }

  /** `failed`'s failure as the loop's stall, where `at` says. */
  private def stalling[A](at: Progress)(failed: Either[TurnFailure, A]): Either[Stalled, A] =
    failed.left.map(Stalled(_, at))
}
