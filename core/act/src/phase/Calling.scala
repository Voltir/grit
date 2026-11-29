package grit.act.phase

import scala.concurrent.duration.*

import grit.core.act.{ActsFor, Gates}
import grit.core.approval.Approval
import grit.core.durable.{Flow, Journaled, Step, StepName}
import grit.core.edge.{EdgeDirectory, Permit, RequestState, ToolRequest, ToolRequests}
import grit.core.id.{CallSlot, PrincipalId, ToolCallId, TurnRef}
import grit.core.identity.Principal
import grit.core.job.ScheduleStore
import grit.core.place.{Place, Service}
import grit.core.store.{Askers, StoreError, Tx}
import grit.core.tool.{Bound, Outcome, ToolName}
import grit.core.visibility.{Classification, Label, Subject}

/** The steps a hosted call's wait takes when its edge is silent, named from its input: `expire`,
  * after [[Calling.ServeWithin]], and `abandon`, after [[Calling.RunWithin]] more. A reader
  * names each wait for the step that ends it when the edge stays silent.
  */
final case class WaitSteps[I](expire: StepName[I], abandon: StepName[I])

/** What a sent request's wait reads: the request at `cs`, addressed to `place`, in steps
  * opened for `subject`, while they know no more than `bound` (`None`: unbounded).
  */
final case class Waiting(cs: CallSlot, place: Option[Place], subject: Subject, bound: Option[Label])

/** What a call's gate made of it. */
enum Gated {

  /** Sent as it is: its tool asks no one. */
  case Free

  /** Sent once a person shown `shown` approves it, waiting up to `within`: the lesser of its tool's
    * own wait and its acting's ([[grit.core.act.Gates.Asker]]).
    */
  case Ask(shown: String, within: FiniteDuration)

  /** Not sent: answered `outcome`. */
  case Refused(outcome: Outcome)
}

/** What waiting on a request came to. */
enum Awaited[F] {

  /** Its edge rang: the answer is on the request, read by [[Calling.answer]]. */
  case Rung(cs: CallSlot)

  /** Its edge's answer, found on the request when the wait ended: the edge's words. */
  case Answered(outcome: Outcome)

  /** Known without an edge's answer: no edge claimed it, or the one that did was abandoned.
    * grit's own words.
    */
  case Known(outcome: Outcome)

  /** The request could not be read: `failure`. */
  case Unread(failure: F)
}

/** A hosted call's phases (ADR 0017): its gate, whom it is made for, its request, sent to the
  * edge serving its place, the wait for that edge, a person's approval, and the answer read.
  */
object Calling {

  /** How long a request waits to be claimed, from the commit of the step that sent it (a
    * serving edge is woken by that commit and claims within milliseconds): 10 s. Then it is
    * expired, and the call answered that no edge is serving.
    */
  val ServeWithin: FiniteDuration = 10.seconds

  /** How long a claimed request waits for its answer after [[ServeWithin]]: a minute past
    * [[grit.core.host.Shell.Longest]]. Then it is abandoned, and the call answered
    * [[Outcome.Interrupted]]: it may have partly run.
    */
  val RunWithin: FiniteDuration = grit.core.host.Shell.Longest + 1.minute

  /** What `gates` makes of `bound`, a call whose tool may ask first: `Free` when it asks no
    * one; else `Ask` under [[Gates.Asker]], and under [[Gates.Closed]] `Refused` with a
    * `Failed` saying its tool asks a person first and nobody waits on this call to approve it.
    */
  def gate(gates: Gates, bound: (Bound.Gated | Bound.Hosted)^): Gated = {
    val ask = bound match {
      case g: Bound.Gated => Some(g.ask)
      case h: Bound.Hosted => h.ask
    }
    val own = bound match {
      case g: Bound.Gated => g.within
      case h: Bound.Hosted => h.within
    }
    (ask, gates) match {
      case (None, _) => Gated.Free
      case (Some(shown), Gates.Asker(within)) => Gated.Ask(shown, own.min(within))
      case (Some(_), Gates.Closed) => Gated.Refused(unapproved(bound.tool))
    }
  }

  /** What a call of `tool` is answered when its tool asks a person first and nobody waits to
    * approve it: a `Failed` saying so. It is not sent.
    */
  def unapproved(tool: ToolName): Outcome =
    Outcome.Failed(
      s"${ToolName.value(tool)} asks a person first, and nobody waits on this call to approve " +
        "it, so it did not run."
    )

  /** What a call addressed to `service`'s place is answered when no live edge serves it: a
    * `Failed` naming it. It is not sent.
    */
  def unserved(service: Service): Outcome = Outcome.Failed(noService(service))

  /** Whom `actsFor` names for the call at `cs`, read in this transaction: its turn's asker
    * ([[asker]]), or its schedule's principal through `schedules`. `None` when there is no asker
    * or the schedule is gone: the call is not sent.
    */
  def principal(actsFor: ActsFor, cs: CallSlot, askers: Askers, schedules: ScheduleStore)(using
      Tx^
  ): Either[StoreError, Option[PrincipalId]] =
    actsFor match {
      case ActsFor.Asker => asker(cs.turn, askers)
      case ActsFor.Scheduled(schedule) => schedules.read(schedule).map(_.map(_.principal))
    }

  /** `turn`'s asker, read in this transaction through `askers`, as a request names them: grit
    * as [[PrincipalId.Grit]], a person as their id. `None` when the turn has none: its calls are
    * not sent.
    */
  def asker(turn: TurnRef, askers: Askers)(using Tx^): Either[StoreError, Option[PrincipalId]] =
    askers
      .of(turn)
      .map(_.map {
        case Principal.Grit => PrincipalId.Grit
        case Principal.Person(id, _) => id
      })

  /** The request for the call at `cs`, bound to `hosted`, addressed to `place`, let through by
    * `permit`, for `principal`, from `cs`'s conversation, made at `at`; a changing call's
    * ([[Bound.Hosted.changes]]) destination is `place`.
    */
  def request(
      cs: CallSlot,
      hosted: Bound.Hosted,
      place: Place,
      permit: Permit,
      principal: PrincipalId,
      at: Classification
  ): ToolRequest =
    ToolRequest(
      cs,
      ToolRequest.Protocol,
      cs.turn.conversationId,
      place,
      principal,
      hosted.tool,
      permit,
      hosted.retry,
      hosted.arguments,
      hosted.repairs,
      hosted.destination.orElse(Option.when(hosted.changes)(place)),
      at
    )

  /** Those of `sent` addressed to `place` written for the live edge serving it, which is woken
    * when this transaction commits: true. False, and nothing written, when no live edge serves
    * `place` or none is addressed there. One that may not be sent at its classification is
    * written answered with its refusal ([[grit.core.edge.ToolRequests.refusal]]), and is never
    * claimed.
    */
  def dispatch(
      requests: ToolRequests,
      edges: EdgeDirectory,
      place: Place,
      sent: Vector[ToolRequest]
  )(using Tx^): Either[StoreError, Boolean] = {
    val there = sent.filter(_.workspace == place)
    if (there.isEmpty) Right(false)
    else
      edges
        .serving(place)
        .flatMap(
          _.fold[Either[StoreError, Boolean]](Right(false))(_ =>
            requests.dispatch(there).map(_ => true)
          )
        )
  }

  /** The wait for the request `waiting` gives, sent by a step that committed, over the
    * requests a run hands it: `Rung` when its edge rings within [[ServeWithin]]; else
    * `steps.expire` settles it (a transact step for the wait's subject): answered meanwhile,
    * `Answered`; unclaimed, `Known` with a `Failed` naming its place's service, or saying no
    * edge serves it; claimed, waited on [[RunWithin]] more, then `Rung`, or `steps.abandon`:
    * answered meanwhile, `Answered`, else `Known(Interrupted)`. A step that cannot read the
    * request is `Unread`, as is one whose transaction knows more than the wait's bound
    * ([[Tx.within]], checked first, saying to ask again). An answer is read as [[answer]] reads
    * one: only what the step's transaction may read of it, and `Unread` when what it kept is
    * above that bound or the floor. Its steps record what they found in `F`'s form.
    */
  def await[I, F](steps: WaitSteps[I], waiting: I -> Waiting)(using
      faults: Faults[F],
      recorded: Journaled[Either[F, RequestState]]
  ): Flow[ToolRequests, I, Nothing, Awaited[F]] = {
    val expire = Step.transact[ToolRequests, I, Either[F, RequestState]](
      steps.expire,
      i => waiting(i).subject
    )(requests =>
      i => {
        val w = waiting(i)
        standing(
          bounded(w.bound).flatMap(_ => requests.settle(w.cs)).flatMap(settled(_, w.bound))
        )
      }
    )
    val abandon = Step.transact[ToolRequests, I, Either[F, RequestState]](
      steps.abandon,
      i => waiting(i).subject
    )(requests =>
      i => {
        val w = waiting(i)
        standing(
          bounded(w.bound).flatMap(_ => requests.abandon(w.cs)).flatMap(settled(_, w.bound))
        )
      }
    )
    // A recorded message, a ring or (from an earlier build) a whole outcome, is only a wake-up.
    def rung(label: StepName[I], wait: FiniteDuration): Flow[Any, I, Awaited[F], I] =
      Flow.recv(label, i => waiting(i).cs.key, _ => wait).decided {
        case (i, Some(_)) => Left(Awaited.Rung(waiting(i).cs))
        case (i, None) => Right(i)
      }
    val waited: Flow[ToolRequests, I, Awaited[F], Awaited[F]] =
      rung(steps.expire, ServeWithin)
        .andThen(Flow.decide(expire) {
          case (_, Left(failure)) => Left(Awaited.Unread(failure))
          case (_, Right(RequestState.Answered(o))) => Left(Awaited.Answered(o))
          case (i, Right(RequestState.Expired)) =>
            val place = waiting(i).place
            Left(Awaited.Known(Outcome.Failed(place.flatMap(_.service).fold(NoEdge)(noService))))
          case (i, Right(RequestState.Claimed)) => Right(i)
        })
        .andThen(rung(steps.abandon, RunWithin))
        .andThen(Flow.step(abandon).map {
          case Left(failure) => Awaited.Unread(failure)
          case Right(RequestState.Answered(o)) => Awaited.Answered(o)
          case Right(_) => Awaited.Known(Outcome.Interrupted)
        })
    Flow.attempt(waited).map(_.merge)
  }

  /** A person's answer to the gated call `call` gives, waited for up to `within` on
    * [[Approval.topic]], a reader naming the wait `label`: [[Approval.TimedOut]] when none
    * came; [[Approval.Declined]], saying why, when the message does not read, so the call does
    * not run.
    */
  def approval[I](
      label: StepName[I],
      call: I -> ToolCallId,
      within: I -> FiniteDuration
  ): Flow[Any, I, Nothing, Approval] =
    Flow.recv(label, i => Approval.topic(call(i)), within).map {
      case None => Approval.TimedOut
      case Some(message) =>
        Approval
          .decode(message)
          .fold(
            why =>
              Approval.Declined(Some(s"The answer could not be read ($why), so it did not run.")),
            identity
          )
    }

  /** The answer on the request at `cs`, read for this transaction, its edge having rung: a
    * `Failed` saying why when it holds none or is no longer kept; `Left`, the store's failure in
    * `F`'s form, when it cannot be read. The one place an answer is read once its edge rang;
    * [[await]]'s two steps read one that came as they settled. Each read shows only what this
    * transaction may read of it ([[Outcome.readable]]), and is `Left`, saying to ask again and
    * keeping nothing, when what it kept is above `bound` (`None`: unbounded) or the floor
    * ([[Tx.holds]]).
    */
  def answer[F](requests: ToolRequests, cs: CallSlot, bound: Option[Label])(using
      Tx^
  )(using Faults[F]): Either[F, Outcome] =
    answerRead[F](requests, cs, bound).map(_.outcome)

  /** [[answer]], with the label of what it kept ([[Outcome.Read]]): [[Label.Public]] for an
    * answer not cut, and for every `Failed` [[answer]] gives.
    */
  def answerRead[F](requests: ToolRequests, cs: CallSlot, bound: Option[Label])(using
      Tx^
  )(using faults: Faults[F]): Either[F, Outcome.Read] =
    requests.answered(cs) match {
      case Right(Some(o)) => readable(o, bound).left.map(e => faults.store(e.toString))
      case Right(None) =>
        Right(Outcome.Read(Outcome.Failed(RungUnanswered), Label.Public, Outcome.Stated.None))
      case Left(StoreError.Invalid(_)) =>
        Right(Outcome.Read(Outcome.Failed(RungGone), Label.Public, Outcome.Stated.None))
      case Left(e) => Left(faults.store(e.toString))
    }

  private[phase] def bounded(bound: Option[Label])(using Tx^): Either[StoreError, Unit] =
    bound.fold(Right(()))(Tx.within(_))

  /** `o` as this transaction reads it, or why not: what it kept is above `bound` or the floor. */
  private def readable(o: Outcome, bound: Option[Label])(using
      tx: Tx^
  ): Either[StoreError, Outcome.Read] = {
    val read = o.readable
    Tx.holds(read.label, bound.getOrElse(Tx.floor(tx))).map(_ => read)
  }

  /** A settled request's state, any answer on it read as [[readable]] reads it. */
  private def settled(state: RequestState, bound: Option[Label])(using
      Tx^
  ): Either[StoreError, RequestState] = state match {
    case RequestState.Answered(o) =>
      readable(o, bound).map(r => RequestState.Answered(r.outcome))
    case other => Right(other)
  }

  private def standing[F](state: Either[StoreError, RequestState])(using
      faults: Faults[F]
  ): Either[F, RequestState] =
    state.left.map(e => faults.store(e.toString))

  private val RungUnanswered =
    "The edge rang, but its request holds no answer, so this call's result is unknown."

  private val RungGone = "This call's request is no longer kept, so its result is unknown."

  private val NoEdge =
    "No edge is serving this conversation's directory right now, so this call did not run."

  private def noService(service: Service): String =
    s"No edge is serving ${service.name} right now, so this call did not run."
}
