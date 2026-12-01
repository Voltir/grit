package grit.turn

import grit.core.allot.Allotment
import grit.core.durable.{Durable, Flows, Journaled, StepRecord}
import grit.core.id.{EntryId, EntrySeq, TurnRef, WorkflowId}
import grit.core.inbox.TurnEnding
import grit.core.model.{Pinned, StrictSchemas, TurnProfile, TurnProfileId}
import grit.core.store.{Db, Entry, Jot, ModelProfileStore, Payload, StoreError, Tx}
import grit.core.tool.{Tool, Toolbox}
import grit.core.visibility.{Classification, Label}

import TurnFailure.reason
import TurnLoop.Round
import TurnShown.{asked, gateNotes, gatedOffer, loopShape, offered, shown, stubsAt}

/** The durable turn: one workflow per turn, run as [[TurnFlow]] describes it. Each step's
  * output is recorded, so a turn resumed after a crash never calls a model twice. A step that
  * fails returns a [[TurnFailure]], recorded like any other output, so a rerun ends the same
  * way without calling anything. A failure before the reply ends the turn; a failed summary
  * leaves the reply standing, and the turn without a summary. The agenda never fails a turn.
  */
object Turn {

  /** The turn's compatibility epoch (ADR 0004). Every turn in flight was started under an
    * epoch, and only an engine of the same epoch, and the same deployment version
    * ([[under]]), resumes it. Change the steps compatibly
    * with `Durable.patch` and keep the epoch; change the epoch only for a break a patch
    * cannot carry, which strands the turns in flight under the old one. `TurnReplayTests`
    * replays the histories recorded under this epoch.
    */
  val Epoch = "2026-10-18"

  /** The application version an engine opens under for a deployment whose own version is
    * `deployment`: [[Epoch]], `+`, then `deployment`. Only an engine of the same one resumes
    * a workflow started under it.
    */
  def under(deployment: String): String = s"$Epoch+$deployment"

  /** The epoch the application version `version` names: what comes before its first `+`, or
    * all of it when it holds none.
    */
  def epochOf(version: String): String = version.takeWhile(_ != '+')

  /** The names of the turn's steps, as DBOS records them; which run, and in what order, is
    * [[TurnFlow.flow]]'s ([[all]]).
    */
  object Step {
    val PinModels: String = TurnSteps.Names.pinModels.family
    val Weigh: String = TurnSteps.Names.weigh.family
    val Route: String = TurnSteps.Names.route.family
    val Offer: String = TurnSteps.Names.offer.family
    val RecordFailure: String = TurnSteps.Names.recordFailure.family
    val Stitched: String = TurnSteps.Names.stitched.family
    val Classify: String = TurnSteps.Names.classify.family
    val RecordAgenda: String = TurnSteps.Names.recordAgenda.family
    val Carried: String = TurnSteps.Names.carried.family
    val Search: String = TurnSteps.Names.search.family
    val Assemble: String = TurnSteps.Names.assemble.family
    val RecordWindow: String = TurnSteps.Names.recordWindow.family
    val Ask: String = TurnRound.Names.ask.family
    val RecordVerdict: String = TurnSteps.Names.recordVerdict.family
    val Append: String = TurnSteps.Names.append.family
    val Judge: String = TurnSteps.Names.judge.family
    val RecordSpeech: String = TurnSteps.Names.recordSpeech.family
    val Summarise: String = TurnSteps.Names.summarise.family
    val AppendSummary: String = TurnSteps.Names.appendSummary.family

    /** The families the turn's flow records, in the order a run first reaches each
      * ([[Flows.names]]): a tool loop's by their family alone (`gate`, `ask`, `call`).
      */
    val all: Vector[String] = Flows.names(TurnFlow.flow).map(_.name)

    /** The family of `ask:n:record`, the tool loop's record of round n's reply that called
      * tools.
      */
    val Record: String = "ask:record"

    /** The family of `gate:n`, what round n's request shows and offers ([[Gated]]),
      * decided before its model call `ask:n`.
      */
    val Gate: String = "gate"

    /** The needs gate's verdict on the turn's message, before its query ([[TurnNeeds]]). */
    val Needs: String = "ask:needs"

    /** The cost of the needs gate's call recorded, when its classifier answered. */
    val NeedsRecord: String = "ask:needs:record"

    /** The turn's query written for its search, a move of its own. */
    val Query: String = "ask:query"

    /** The cost of the turn's query recorded, when its writer answered. */
    val QueryRecord: String = "ask:query:record"

    /** The family of `ask:relevance-n`, the turn's judging batch n of what its search found. */
    val Relevance: String = "ask:relevance"

    /** The family of `ask:relevance-n:record`, batch n's cost recorded, when its classifier
      * answered.
      */
    val RelevanceRecord: String = "ask:relevance:record"

    private val RelevanceBatch = "ask:relevance-\\d+".r
    private val RelevanceBatchRecord = "ask:relevance-\\d+:record".r

    /** Whether `name` is a step of the turn's loop in which its own model is called (`ask:n`,
      * of [[Ask]]): what a rehearsal stops at. The assembly's asks ([[Query]], [[Relevance]]),
      * a round's [[Record]] and the summary are not.
      */
    def answering(name: String): Boolean = family(name).contains(Ask)

    /** The family of `call:n:j`, the tool loop's settling of call j of round n's reply. */
    val Call: String = "call"

    /** The family of `call:n:j:approve`, the tool loop's asking a person about call j of round
      * n's reply, a gated one, before it waits for their answer.
      */
    val Approve: String = "call:approve"

    /** The family of `call:n:send` and `call:n:send:{place}`, round n's free hosted calls sent
      * together to the edge serving the workspace, or a place the turn reaches (written).
      */
    val Send: String = "call:send"

    /** The family of `call:n:j:dispatch`, call j of round n, a gated hosted one, sent once a
      * person approved it.
      */
    val Dispatch: String = "call:dispatch"

    /** The family of `call:n:j:expire`, call j of round n given up on when no edge claimed it
      * in time, or found claimed and waited on again.
      */
    val Expire: String = "call:expire"

    /** The family of `call:n:j:abandon`, call j of round n given up on when its edge claimed
      * it and did not answer in time.
      */
    val Abandon: String = "call:abandon"

    /** The family of `call:n:j:wait`, a person's time to answer about call j of round n's
      * reply: not a step the turn records, but its wait between `call:n:j:approve` and the
      * answer, which DBOS records as [[StepRecord.Received]] ([[named]] and [[running]] give it
      * this name).
      */
    val Wait: String = "call:wait"

    /** The family of `call:n:j:narrow`, a call that hands its task to a child, or sends
      * findings back to one: its parent's transaction deciding whether the child may be made,
      * or reading what the findings are refused above ([[grit.act.phase.Spawning]]).
      */
    val Narrow: String = "call:narrow"

    /** The family of `call:n:j:spawn`, that call's child recorded and started. */
    val Spawn: String = "call:spawn"

    /** The family of `call:n:j:next`, that call's findings begun as its run's next turn. */
    val Next: String = "call:next"

    /** The family of `call:n:j:await`, that call's wait for its child's ring: not a step the
      * turn records, but DBOS's [[StepRecord.Received]], which [[named]] gives this name.
      */
    val Await: String = "call:await"

    /** The family of `call:n:j:ended`, that call's child's end read after a wait passed. */
    val Ended: String = "call:ended"

    /** The family of `call:n:j:read`, that call's child's reply and spend read once it ended. */
    val Read: String = "call:read"

    /** The step `name` stands for among [[all]], the assembly's asks ([[Needs]],
      * [[NeedsRecord]], [[Query]], [[QueryRecord]], [[Relevance]], [[RelevanceRecord]]) and the
      * tool loop's families
      * ([[Gate]], [[Record]], [[Approve]], [[Wait]], [[Call]], [[Send]], [[Dispatch]],
      * [[Expire]], [[Abandon]]): its round, batch, index or place dropped (`ask:3` is [[Ask]],
      * `ask:relevance-1` is [[Relevance]], `call:1:0` is [[Call]]). `None` for a name that is not the turn's, such as a patch's marker or
      * DBOS's own records of a wait ([[StepRecord.Received]] before [[named]] renames it).
      */
    def family(name: String): Option[String] =
      name match {
        case _ if name.startsWith(StepRecord.marker("")) => None
        case Needs | NeedsRecord | Query | QueryRecord => Some(name)
        case RelevanceBatch() => Some(Relevance)
        case RelevanceBatchRecord() => Some(RelevanceRecord)
        case _ => loopFamily(name)
      }

    /** `name`'s family when it is the tool loop's, or else one of [[all]]. */
    private def loopFamily(name: String): Option[String] =
      Loop.of(name) match {
        case Some(Loop.Ask(_)) => Some(Ask)
        case Some(Loop.Gate(_)) => Some(Gate)
        case Some(Loop.Record(_)) => Some(Record)
        case Some(Loop.Approve(_, _)) => Some(Approve)
        case Some(Loop.Wait(_, _)) => Some(Wait)
        case Some(Loop.Call(_, _)) => Some(Call)
        case Some(Loop.Send(_, _)) => Some(Send)
        case Some(Loop.Dispatch(_, _)) => Some(Dispatch)
        case Some(Loop.Expire(_, _)) => Some(Expire)
        case Some(Loop.Abandon(_, _)) => Some(Abandon)
        case Some(Loop.Narrow(_, _)) => Some(Narrow)
        case Some(Loop.Spawn(_, _)) => Some(Spawn)
        case Some(Loop.Next(_, _)) => Some(Next)
        case Some(Loop.Await(_, _)) => Some(Await)
        case Some(Loop.Ended(_, _)) => Some(Ended)
        case Some(Loop.Read(_, _)) => Some(Read)
        case None => Option.when(all.contains(name))(name)
      }

    /** The names of `recorded`, the steps a turn recorded in order, as a watcher is shown
      * them: a [[StepRecord.Received]] that ends the wait after `call:n:j:approve` is
      * `call:n:j:wait`, and one after `call:n:j:spawn`, `call:n:j:ended` or `call:n:j:next`, or
      * after another such wait, `call:n:j:await`; every other name is as recorded.
      */
    def named(recorded: Vector[String]): Vector[String] =
      recorded
        .foldLeft((Vector.empty[String], Option.empty[TurnRound.Names.Step])) {
          case ((out, waits), name) =>
            (Loop.of(name), waits) match {
              case (Some(ask: Loop.Approve), _) =>
                (out :+ name, Some(Loop.Wait(ask.round, ask.index)))
              case (Some(Loop.Spawn(n, j)), _) => (out :+ name, Some(Loop.Await(n, j)))
              case (Some(Loop.Next(n, j)), _) => (out :+ name, Some(Loop.Await(n, j)))
              case (Some(Loop.Ended(n, j)), _) => (out :+ name, Some(Loop.Await(n, j)))
              // A review waits again at once when a wait lapses: its next one is the same await.
              case (_, Some(wait: Loop.Await)) if name == StepRecord.Received =>
                (out :+ wait.name, Some(wait))
              case (_, Some(wait)) if name == StepRecord.Received => (out :+ wait.name, None)
              case _ if family(name).nonEmpty => (out :+ name, None)
              case _ => (out :+ name, waits)
            }
        }
        ._1
  }

  /** A step of the tool loop, by what its name says. */
  private val Loop = TurnRound.Names.Step

  /** The step `turn` is in, given what its workflow has `recorded` (a step is recorded when it
    * completes): the step [[Flows.read]] names next over the turn's flow, a person's wait by
    * its label (`call:n:j:wait`, [[Step.Wait]]); once every step is recorded, the last, named
    * as [[Step.named]] names it. A history that does not read as this build's turn (one of
    * another epoch) is in its last record, as recorded.
    */
  def running(turn: TurnRef, recorded: Vector[StepRecord]): String =
    Flows.read(TurnFlow.flow, turn, recorded).map(_.at) match {
      case Right(Flows.Read.Next(step, _)) => step
      case Right(Flows.Read.Ended(_, _)) =>
        Step.named(recorded.map(_.name)).lastOption.getOrElse(Step.PinModels)
      case Left(_) => recorded.lastOption.fold(Step.PinModels)(_.name)
    }

  /** The turn workflow's body, for the turn whose workflow id is `workflowId`: its flow
    * ([[TurnFlow]]), its model offered the tools its `offer` step recorded from `tooling`'s.
    * Returns what the turn did, for logs: its reply and summary are in the store, never in
    * this string. A spawned child's turn rings its parent, or the turn its note names as
    * waiter, once its flow returns, however it
    * ended ([[grit.core.inbox.SpawnInbox.returned]]); a ring that fails, or a turn whose step
    * threw, rings nothing, and its parent learns of its end only at its next
    * [[grit.act.phase.Spawning.Every]].
    */
  def body[C^](env: TurnEnv^, tooling: TurnTooling[C]^)(
      workflowId: WorkflowId
  )(using d: Durable^): String =
    WorkflowId
      .as("turn", TurnRef.fromWorkflowId)(workflowId)
      .fold(
        identity,
        turn => {
          val turning = new TurnSteps.Turning(env, tooling, d.stream(TurnStream.Key))
          val did = Flows.run(TurnFlow.flow, turning, turn).merge
          ring(env, turn, did)
          did
        }
      )

  // Not a step: a rerun rings again, and the ring's key keeps one. Every turn asks; the inbox
  // tells a run of work's ending to whatever waits on it, rings the turn its note names as
  // waiter, and answers Invalid, ringing no one, for one whose conversation is neither a run of
  // work's nor a spawned child's; that answer, like a failed
  // ring's, is dropped unlogged (SpawnInbox.returned).
  private def ring(env: TurnEnv^, turn: TurnRef, did: String): Unit = {
    val _ = env.spawns.returned(turn, TurnEnding.of(did))
  }

  /** The id of the `i`-th search query assembly wrote for `turn`, from 0. */
  def queryId(turn: TurnRef, i: Int): EntryId = {
    val base = s"query:${WorkflowId.value(turn.workflowId)}"
    EntryId(if (i == 0) base else s"$base:$i")
  }

  /** The id of the record of the prefix of `turn`'s last call ([[grit.core.store.Payload.Prefix]]). */
  def prefixId(turn: TurnRef): EntryId = EntryId(s"prefix:${WorkflowId.value(turn.workflowId)}")

  /** The id of the record of `turn`'s window. */
  def windowId(turn: TurnRef): EntryId = EntryId(s"window:${WorkflowId.value(turn.workflowId)}")

  /** The pin each role's calls are made under, and the classification each read whose content
    * a model is sent is bounded by: a routed turn's [[Route]], its allotment laid over its turn
    * pin's effort, a summary uncleared failing `Uncleared`.
    */
  private[turn] final case class Picked(
      turn: Pinned,
      summary: Either[TurnFailure, Pinned],
      query: Option[Pinned],
      bound: Option[Label]
  ) extends Bounded {

    /** How the turn's summary is asked: [[SummaryAsk.OnPrefix]] when its summary pin names the
      * turn pin's pair and effort, else [[SummaryAsk.Alone]]; `Uncleared` as [[summary]] is.
      */
    def summaryAsk: Either[TurnFailure, SummaryAsk] =
      summary.map(s =>
        // A provider's cache is its model's, and a change of effort, a thinking parameter,
        // invalidates the messages it holds; an output budget changes neither.
        if (
          s.assignment.ref == turn.assignment.ref && s.assignment.effort == turn.assignment.effort
        ) SummaryAsk.OnPrefix(s)
        else SummaryAsk.Alone(s)
      )
  }

  /** How a turn's summary is asked, under the pin it is asked of. */
  private[turn] enum SummaryAsk {

    /** As one more call on the turn's own prefix ([[TurnSummary.asking]]). */
    case OnPrefix(pin: Pinned)

    /** As a request of its own ([[TurnSummary.of]]). */
    case Alone(pin: Pinned)

    def pin: Pinned
  }

  private[turn] object Picked {
    def of(r: Route): Picked =
      Picked(
        r.turn.copy(assignment =
          r.turn.assignment.copy(effort = r.allotment.reasoning.over(r.turn.assignment.effort))
        ),
        r.summary.toRight(TurnFailure.Uncleared(r.classification)),
        r.query,
        Some(r.classification)
      )
  }

  /** The classification each read of a turn whose content a model is sent is bounded by;
    * `None`: unbounded.
    */
  private[turn] trait Bounded {
    def bound: Option[Label]

    /** `db`, its reads bounded as this says ([[Db.within]]). */
    def reads(db: Db^): Db^ = bound match {
      case Some(b) => Db.within(db, b)
      case None => db
    }

    /** `jot`, its writes bounded as this says ([[Jot.within]]). */
    def keeps(jot: Jot^): Jot^ = bound match {
      case Some(b) => Jot.within(jot, b)
      case None => jot
    }

    /** Whether a transaction knows no more than this is bounded by ([[Tx.within]]). */
    def known(using Tx^): Either[StoreError, Unit] = bound.fold(Right(()))(Tx.within(_))

    /** What the turn sends and writes out at in a transaction: a routed turn's classification
      * held while it runs ([[Tx.locked]]), else what the transaction knows.
      */
    def at(using Tx^): Classification = bound.fold(Tx.classification)(Tx.locked(_))
  }

  /** A turn's route as its steps carry it: `route`, its pins named by their place in the
    * profile kept under `profile`, which the steps that make calls read back ([[picked]]).
    */
  private[turn] final case class Routed(profile: TurnProfileId, route: Route.Recorded)
      extends Bounded {
    def bound: Option[Label] = Some(route.classification)

    /** The calls the turn's loop is allotted. */
    def calls: Allotment.Calls = route.allotment.calls

    /** The pins this names, the profile read through `env`'s `db` by id
      * ([[TurnSteps.profileOf]], which says why every run reads the same one unrecorded):
      * `TurnFailure.Store` when the profile is not kept or has no pin where `route` names one.
      */
    def picked(env: TurnEnv^): Either[TurnFailure, Picked] =
      TurnSteps.profileOf(env, profile).flatMap(in)

    /** [[picked]], the profile read from `profiles` in this transaction. */
    def pickedIn(profiles: ModelProfileStore)(using Tx^): Either[TurnFailure, Picked] =
      TurnSteps.profileIn(profiles, profile).flatMap(in)

    private def in(p: TurnProfile): Either[TurnFailure, Picked] =
      route.in(p).left.map(TurnFailure.Store(_)).map(Picked.of)
  }

  /** [[TurnRecord.requests]], under `redrawn` in place of the window record the turn kept when
    * given ([[TurnRecord.redrawn]]).
    */
  private[turn] def rebuilt(
      turn: TurnRef,
      steps: Vector[StepRecord],
      reads: TurnRecord.Reads,
      redrawn: Option[Payload.Window]
  )(using Tx^): Either[String, TurnRecord.Calls] = {
    import TurnJournal.given
    val workflow = WorkflowId.value(turn.workflowId)
    // A step's value, `None` when it is not recorded; `Left` when it recorded a failure.
    def recorded[A](name: String)(using
        Journaled[Either[TurnFailure, A]]
    ): Either[String, Option[A]] =
      TurnRecord.read[Either[TurnFailure, A]](steps, name).flatMap {
        case Some(Right(a)) => Right(Some(a))
        case Some(Left(failure)) => Left(s"$name recorded a failure: ${reason(failure)}")
        case None => Right(None)
      }
    def needed[A](name: String)(using Journaled[Either[TurnFailure, A]]): Either[String, A] =
      recorded[A](name).flatMap(_.toRight(s"$workflow recorded no $name step"))
    def kept[A](what: String, read: Either[StoreError, A]): Either[String, A] =
      read.left.map(e => s"$what of $workflow unread: ${e.described}")
    for {
      // The rounds asked, as each model call's input shows them, in order.
      rounds <- Flows
        .read(TurnFlow.flow, turn, steps)
        .left
        .map(why => s"$workflow does not read as this build's turn: $why")
        .map(_.observed.collect { case TurnRound.AskRecorded(n) => n })
      // Each asked round's ask:n:record, which kept its reply when it called tools, and its
      // gate:n, recorded when the round was gated.
      looped = rounds.map(n => Round.at(n) -> Loop.Record(n).name)
      gated = rounds.map(n => n -> Loop.Gate(n).name)
      byRef <- needed[TurnOffer.Recorded](Step.Offer)
      profileId <- needed[TurnProfileId](Step.PinModels)
      classified <- TurnRecord.read[TurnAgenda.Classification](steps, Step.Classify)
      profile <- kept("profile", reads.profiles.get(profileId))
        .flatMap(_.toRight(s"no profile kept under ${TurnProfileId.value(profileId)}"))
      offer <- kept("offer", TurnOffer.load(reads.toolSets, reads.prompts, byRef))
      (set, prompt) = (offer.tools, offer.prompt)
      // What the turn's requests showed before its own entries, as its window record keeps it.
      record <- redrawn.fold(kept("window", reads.entries.get(windowId(turn))).flatMap {
        case Some(Entry(_, _, _, _, _, w: Payload.Window, _, _)) => Right(w)
        case _ => Left(s"$workflow kept no window record")
      })(Right(_))
      showing <- kept(
        "window",
        shown(
          reads.entries,
          reads.principals,
          reads.documents,
          reads.pieces,
          turn,
          TurnShown.Seen.of(record)
        )
      )
      place <- kept("conversation", TurnShown.placeOf(reads.conversations, turn))
      calls <- looped.foldLeft[Either[String, Vector[(Round, EntryId)]]](Right(Vector.empty)) {
        case (acc, (round, name)) =>
          acc.flatMap(done =>
            recorded[TurnRound.Kept](name).map(kept => done ++ kept.map(round -> _.reply))
          )
      }
      answer <- recorded[TurnSteps.Appended](Step.Append).map(_.map(_.reply))
      // The loop's limits and each round's reply, which decide its notes as they did live. A
      // call that recorded a failure has no reply, and ended the turn: its failure is the
      // turn's own ([[TurnRecord.failure]]), so it is read as the round with none.
      limits <- recorded[TurnRound.Limits](Step.RecordWindow)
      replies <- TurnRecord.replies(steps, rounds)
      gates <- gated.foldLeft[Either[String, Map[Int, Gated]]](Right(Map.empty)) {
        case (acc, (round, name)) =>
          acc.flatMap(done => recorded[Gated](name).map(g => done ++ g.map(round -> _)))
      }
      recordedRoute <- recorded[Route.Recorded](Step.Route)
      routed <- recordedRoute.fold(Right(None))(_.in(profile).map(Some(_)))
      settings = routed.fold(profile.turn.first)(_.turn).settings
      strict = settings.strict == StrictSchemas.Enforced
      asking = classified.flatMap(asked)
      // The set as recorded, each tool as a turn reads one its build no longer has: its schema
      // is what a typed tool sends when not strict (Tool.entry records args.schema(false)).
      own = Toolbox.of[{}](set.tools.map(Tool.gone)*).getOrElse(Toolbox.Empty)
      tools <- offered(own, asking, byRef.root).left.map(reason)
      schemas = tools.schemas(strict)
      offering = TurnLoop.offered(
        byRef.handoff,
        gatedOffer(tools.set, byRef.hiding, schemas, strict),
        strict
      )
      // How round `round`'s call was shaped, as it was live, with `more` notes besides.
      shapeAt = (round: Round, more: Vector[(Round, String)]) =>
        loopShape(
          asking,
          offering,
          settings.afterResult,
          settings.guidance,
          gateNotes(gates, round, tools.set, byRef.hiding) ++ limits.fold(Vector.empty)(l =>
            TurnLoop.notes(l.budget.after(replies.take(round.index)), byRef.handoff, round) ++
              TurnLoop.readingNote(l.budget, byRef.handoff, tools.set, replies, round)
          ) ++ more
        )
      // What the window showed before the turn's own entries, as every call was sent it: the
      // window alone, shaped as a call is (under InLastResult a message after a carried result
      // is told in it), with no tag and no note: the asker and every note come after it.
      briefs = showing.parts.flatMap(_.brief).map((d, _) => grit.core.context.Shown.brief(d)).toSet
      window <- TurnShown
        .requestOf(
          prompt.render,
          showing.copy(mine = Vector.empty),
          turn,
          Map.empty,
          offer.zoned,
          place
        )
        .left
        .map(reason)
        .map { alone =>
          val shape = loopShape(
            None,
            offering,
            settings.afterResult,
            settings.guidance,
            Vector.empty
          )
          alone
            .shaped(shape)
            .messages
            .map(m =>
              if (briefs.contains(m)) TurnRecord.WindowMessage.Brief
              else TurnRecord.WindowMessage.Recalled
            )
        }
      // What the call whose reply is kept as `reply` was sent, with `more` notes besides.
      sent = (round: Round, more: Vector[(Round, String)], reply: EntryId) =>
        TurnShown
          .sentBefore(
            prompt.render,
            showing,
            turn,
            reply,
            stubsAt(gates, round, tools.set, byRef.hiding),
            offer.zoned,
            place,
            shapeAt(round, more)
          )
          .map(_._1)
          .left
          .map(reason)
      rounds <- calls.foldLeft[Either[String, Vector[TurnRecord.Call]]](Right(Vector.empty)) {
        case (acc, (round, reply)) =>
          acc.flatMap(done =>
            sent(round, Vector.empty, reply).map(r =>
              done :+ TurnRecord.Call(round.index, reply, r)
            )
          )
      }
      last = Round.at(calls.size)
      answered <- answer.fold[Either[String, Option[TurnRecord.Answered]]](Right(None))(reply =>
        for {
          on <- sent(last, Vector.empty, reply)
          // With no limits recorded the budget is not known: as its last call, told so.
          told <- limits.fold(sent(last, Vector(last -> TurnLoop.LastCall), reply))(_ => Right(on))
        } yield Some(TurnRecord.Answered(last.index, reply, on, told))
      )
      // The summary's request, once the turn asked it, as `summarise` built it under its pins:
      // on its prefix, the answering call's, offered and noted as that call was.
      summary <- (answer, routed.map(r => Picked.of(r).summaryAsk)) match {
        case (Some(reply), Some(Right(ask))) if steps.exists(_.name == Step.Summarise) =>
          kept("conversation's entries", reads.entries.list(turn.conversationId)).flatMap {
            listed =>
              // As the summary was asked: before it was kept and described its item.
              val all = listed
                .find(_.id == TurnSummary.id(turn))
                .fold(listed)(s =>
                  listed.filter(e => EntrySeq.value(e.seq) < EntrySeq.value(s.seq))
                )
              ask match {
                case SummaryAsk.Alone(_) => Right(Some(TurnSummary.of(all, turn)))
                case SummaryAsk.OnPrefix(_) =>
                  TurnSummary
                    .onPrefix(
                      all,
                      showing,
                      turn,
                      reply,
                      prompt.render,
                      stubsAt(gates, last, tools.set, byRef.hiding),
                      offer.zoned,
                      place,
                      shapeAt(last, Vector.empty)
                    )
                    .map(Some(_))
                    .left
                    .map(reason)
              }
          }
        case _ => Right(None)
      }
    } yield TurnRecord.Calls(
      rounds,
      answered,
      if (strict) TurnRecord.Schemas.Recorded else TurnRecord.Schemas.Sent,
      summary,
      window,
      settings,
      routed.flatMap(r => Picked.of(r).summaryAsk.toOption).map(_.pin.settings)
    )
  }

}
