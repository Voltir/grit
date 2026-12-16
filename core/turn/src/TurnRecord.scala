package grit.turn

import grit.act.moves.Judging
import grit.act.phase.Spawning
import grit.core.agent.BranchState
import grit.core.context.{Querying, Results, Retrieved}
import grit.core.document.DocumentSearch
import grit.core.durable.StepRecord
import grit.core.edge.RequestState
import grit.core.files.PieceSearch
import grit.core.id.{DocumentVersionId, EntryId, TurnRef, WorkflowId}
import grit.core.message.Message
import grit.core.model.{Pinned, Settings, TurnProfileId}
import grit.core.provider.ModelRequest
import grit.core.speech.Outcome
import grit.core.store.{
  ConversationStore,
  EntryStore,
  ModelProfileStore,
  Payload,
  Principals,
  PromptStore,
  Tx
}
import grit.core.tool.ToolSets
import grit.core.visibility.Label
import grit.std.either.Traversal.sequence

import TurnJournal.given

/** A turn after the fact, read from the steps it recorded ([[Turn.Step]]) and the ids its
  * entries and ledger rows are kept under, by the turn's own codecs: for a tool reading a turn
  * it did not run, never for the turn itself.
  */
object TurnRecord {

  /** The offer `steps` recorded; `None` when no `offer` step is recorded, or it recorded a
    * failure ([[failure]] says which). `Left` naming the step when its output does not read.
    */
  def offer(steps: Vector[StepRecord]): Either[String, Option[TurnOffer.Recorded]] = {
    read[Either[TurnFailure, TurnOffer.Recorded]](steps, Turn.Step.Offer).map(_.flatMap(_.toOption))
  }

  /** The label the `route` step `steps` recorded the turn's reads at, what its calls are routed
    * for; `None` when no `route` step is recorded, or it recorded a failure. `Left` naming the
    * step when its output does not read.
    */
  def routedAt(steps: Vector[StepRecord]): Either[String, Option[Label]] =
    read[Either[TurnFailure, Route.Recorded]](steps, Turn.Step.Route)
      .map(_.flatMap(_.toOption).map(_.classification))

  /** What `steps`' `carried` step found; `None` when it recorded none under
    * [[TurnAssembly.CarryReasons]] (the turn ended before drawing a window, or ran before the
    * step said why), or it failed ([[failure]] says why). `Left` naming the step when its
    * output does not read.
    */
  def carried(steps: Vector[StepRecord]): Either[String, Option[TurnBasis]] =
    if (!steps.exists(_.name == StepRecord.marker(TurnAssembly.CarryReasons))) Right(None)
    else
      read[Either[TurnFailure, TurnBasis]](steps, Turn.Step.Carried)
        .map(_.flatMap(_.toOption))

  /** What the `weigh` step `steps` recorded. `Left` naming the step when its output does not
    * read.
    */
  def weighed(steps: Vector[StepRecord]): Either[String, Weigh] = {
    read[Option[TurnWeighing.Weighed]](steps, Turn.Step.Weigh)
      .map(_.fold(Weigh.Unrecorded)(Weigh.Recorded(_)))
  }

  /** What the `judge` step recorded of the draft of a turn whose root is `root`; `None`
    * unless `root` is [[TurnOffer.Root.Heard]] or [[TurnOffer.Root.Occasion]] and the step recorded a judgement. `Left`
    * naming the step when its output does not read.
    */
  def judged(
      steps: Vector[StepRecord],
      root: TurnOffer.Root
  ): Either[String, Option[TurnJudge.Judgement]] = {
    root match {
      case TurnOffer.Root.Heard | TurnOffer.Root.Occasion =>
        read[TurnJudge.Judgement](steps, Turn.Step.Judge)
      case TurnOffer.Root.Addressed | TurnOffer.Root.Named | TurnOffer.Root.ByName |
          TurnOffer.Root.Spawned(_) =>
        Right(None)
    }
  }

  /** The stores a turn's requests are rebuilt from, as a reader sees them. */
  final case class Reads(
      conversations: ConversationStore,
      entries: EntryStore,
      principals: Principals,
      documents: DocumentSearch,
      pieces: PieceSearch,
      prompts: PromptStore,
      toolSets: ToolSets,
      profiles: ModelProfileStore
  )

  /** The model calls `turn`'s reply made, each with the request it was sent, rebuilt from
    * `steps` and `reads` through this build's code: the system prompt and tool set its
    * `offer` step recorded, the profile `pin-models` pinned, the window `assemble` drew, the
    * classification `classify` made, and, for each call, the turn's own entries kept before
    * that call's reply. The texts and tools this build adds (labels, gap lines, the topic
    * tag and the `topic` tool, the last-call note, "asks first") are this build's, which may differ from those of the build
    * that ran the turn. `Calls(Vector.empty, None, _, None, _)` for a turn whose first call's reply is
    * not kept yet. A turn whose call failed reads up to that call, with no answer: the failed
    * call's own request is not among them ([[failure]] names its failure).
    *
    * `Left` naming what does not read: steps that do not read as this build's turn (one of
    * another epoch, [[grit.core.durable.Flows.read]]), a step whose output does not read, a prompt, tool set
    * or profile not kept, a call's reply entry no longer kept, or a window naming entries
    * since deleted, with their seqs. A nearby entry or document since deleted, a plugin since disabled or a person since
    * renamed rebuilds as it is now, not as sent: each call's ledger row keeps the estimate of
    * what was sent to compare with.
    */
  def requests(turn: TurnRef, steps: Vector[StepRecord], reads: Reads)(using
      Tx^
  ): Either[String, Calls] =
    Turn.rebuilt(turn, steps, reads, None)

  /** The model calls `turn`'s reply made, rebuilt as [[requests]] rebuilds them but with
    * `window` in place of the window record the turn kept: the requests it would have sent had
    * its window been drawn so. Refused as [[requests]] is, `window` naming an entry not kept
    * among them.
    */
  def redrawn(turn: TurnRef, steps: Vector[StepRecord], reads: Reads, window: Payload.Window)(using
      Tx^
  ): Either[String, Calls] =
    Turn.rebuilt(turn, steps, reads, Some(window))

  /** The limits `steps` recorded with the turn's window; `None` when no such step is recorded,
    * or it recorded a failure. `Left` naming the step when its output does not read.
    */
  def limits(steps: Vector[StepRecord]): Either[String, Option[TurnRound.Limits]] =
    read[Either[TurnFailure, TurnRound.Limits]](steps, Turn.Step.RecordWindow)
      .map(_.flatMap(_.toOption))

  /** What ended the turn `steps` recorded, as its loop decided it live from its limits and its
    * replies: once its reply was kept, its reply, call budget or input limit; when none was
    * kept, [[EndedBy.OutOfOutput]] if its last call's reply was that. `None` for any other turn
    * that kept no reply (it failed otherwise, or has not answered), or one that kept a reply
    * with no offer or window recorded. `Left` naming a step whose output does not read.
    */
  def endedBy(steps: Vector[StepRecord]): Either[String, Option[EndedBy]] = {
    val rounds = steps.flatMap(s => Loop.of(s.name).collect { case Loop.Ask(n) => n }).sorted
    for {
      offered <- offer(steps)
      window <- limits(steps)
      appended <- read[Either[TurnFailure, TurnSteps.Appended]](steps, Turn.Step.Append)
      replied <- replies(steps, rounds)
      lastReply <- rounds.lastOption.fold(Right(None))(n =>
        read[Either[TurnFailure, Message.Assistant]](steps, Loop.Ask(n).name)
          .map(_.flatMap(_.toOption))
      )
    } yield appended.flatMap(_.toOption) match {
      case Some(_) =>
        for {
          o <- offered
          w <- window
          last <- rounds.lastOption
        } yield {
          // The budget as the loop held it at the round that answered.
          val cut = w.budget.after(replied)
          if (TurnLoop.notes(cut, o.handoff, TurnLoop.Round.at(last)).isEmpty) EndedBy.Reply
          else if (cut.calls < w.budget.calls) EndedBy.InputLimit
          else EndedBy.Budget
        }
      case None =>
        lastReply.map(TurnLoop.ended).collect { case TurnLoop.Ended.OutOfOutput(_) =>
          EndedBy.OutOfOutput
        }
    }
  }

  /** The replies `steps` recorded to the loop's `rounds`, in their order; a round whose call
    * recorded a failure, or none, has none. `Left` naming the step whose output does not read.
    */
  private[turn] def replies(
      steps: Vector[StepRecord],
      rounds: Vector[Int]
  ): Either[String, Vector[Message.Assistant]] =
    rounds.foldLeft[Either[String, Vector[Message.Assistant]]](Right(Vector.empty)) { (acc, n) =>
      acc.flatMap(done =>
        read[Either[TurnFailure, Message.Assistant]](steps, Loop.Ask(n).name)
          .map(done ++ _.flatMap(_.toOption))
      )
    }

  /** What ended a turn's loop. */
  enum EndedBy {

    /** Its call budget: it answered once its loop had told it its calls were running out
      * ([[TurnLoop.notes]]), on a budget its requests' input never cut.
      */
    case Budget

    /** Its input limit: as [[Budget]], on a budget its requests' input cut
      * ([[TurnLoop.Rounds.after]]).
      */
    case InputLimit

    /** Its model's own reply, before its loop told it its calls were running out. */
    case Reply

    /** Its last call's output budget: that reply was all thinking, with no text and no tool call
      * ([[TurnLoop.Ended.OutOfOutput]]), so the turn failed and kept no reply.
      */
    case OutOfOutput
  }

  /** The pin the turn's own calls were made under: the one its `route` step picked from the
    * profile its `pin-models` step pinned, read from `profiles`, with the effort the route's
    * allotment asks laid over the pin's own. `None` when either step is not recorded, or recorded
    * a failure. `Left` naming what does not read: a step's output, or the profile, not kept or
    * holding no pin where the route names one.
    */
  def pinned(steps: Vector[StepRecord], profiles: ModelProfileStore)(using
      Tx^
  ): Either[String, Option[Pinned]] =
    for {
      id <- read[Either[TurnFailure, TurnProfileId]](steps, Turn.Step.PinModels)
        .map(_.flatMap(_.toOption))
      recorded <- read[Either[TurnFailure, Route.Recorded]](steps, Turn.Step.Route)
        .map(_.flatMap(_.toOption))
      pin <- (id, recorded) match {
        case (Some(i), Some(r)) =>
          val named = TurnProfileId.value(i)
          for {
            kept <- profiles.get(i).left.map(e => s"the profile $named unread: ${e.described}")
            profile <- kept.toRight(s"no profile kept under $named")
            route <- r.in(profile)
          } yield Some(Turn.Picked.of(route).turn)
        case _ => Right(None)
      }
    } yield pin

  /** A turn's model calls: each whose reply called tools, oldest first (`looped`), then the
    * one that answered, once its reply or draft was kept (`answered`); `schemas` says whether
    * their tool definitions are those sent; and the request its summary was asked with, as
    * `summarise` builds it under the turn's pins, once it recorded that step and its summary
    * pin was cleared (`summary`); and `window`, one per message its window showed before its
    * own entries, in order. Every looped and answered request begins with exactly those
    * messages, as the summary's does when asked on the turn's prefix; one asked alone does not.
    * `settings` are those the turn's pin made its calls under, `summarySettings` those of the
    * summary's pin once it was cleared: each call's ledger row estimated its request under them
    * ([[grit.core.provider.TokenEstimator.withSettings]]).
    */
  final case class Calls(
      looped: Vector[Call],
      answered: Option[Answered],
      schemas: Schemas,
      summary: Option[ModelRequest],
      window: Vector[WindowMessage],
      settings: Settings,
      summarySettings: Option[Settings]
  )

  /** What a message a turn's window showed before its own entries is: a part's brief, or
    * anything else it recalled (earlier turns, a carried turn's exchange, nearby sections,
    * documents, pieces, a session's digest).
    */
  enum WindowMessage derives CanEqual {
    case Brief
    case Recalled
  }

  /** Call `round` (from 0), whose reply is kept as `reply`, sent `request`. */
  final case class Call(round: Int, reply: EntryId, request: ModelRequest)

  /** The call that answered, round `round`, its reply or draft kept as `reply`: sent `on`, noted
    * as its round was ([[TurnLoop.notes]]), or `last`, as its budget's last call, told so
    * ([[TurnLoop.LastCall]]). The two differ only for a turn recorded before its loop's limits
    * were (no `record-window` step), whose budget is not known, so which it was sent is not
    * either; its ledger row keeps the estimate of the request it was sent.
    */
  final case class Answered(round: Int, reply: EntryId, on: ModelRequest, last: ModelRequest)

  /** Whether a rebuilt request's tool definitions are those sent. */
  enum Schemas {

    /** As sent: the turn's pair did not enforce strict schemas. */
    case Sent

    /** As recorded: the pair enforced strict schemas, and a tool set records each tool's
      * non-strict parameters, so a tool the build typed was sent a form not rebuilt here, and
      * no rebuilt request's estimate is that of what was sent. Its name and description, and
      * every message and the system prompt, are rebuilt as for [[Sent]].
      */
    case Recorded
  }

  /** What a turn's `weigh` step recorded. */
  enum Weigh {

    /** No `weigh` step is recorded: the turn passed that point before weighing shipped, or has
      * not reached it.
      */
    case Unrecorded

    /** The step recorded `weighed`; `None` when it weighed nothing: no tags kept for its heard
      * root, or a root said to grit that its recipe did not read.
      */
    case Recorded(weighed: Option[TurnWeighing.Weighed])
  }

  /** The first of `steps` whose output is a [[TurnFailure]]: its step's family
    * ([[Turn.Step.family]]; the name as recorded when it has none) and the failure. A failure
    * ends the turn only when no reply follows it: a failed summary leaves the reply standing.
    */
  def failure(steps: Vector[StepRecord]): Option[(String, TurnFailure)] =
    steps.iterator
      .flatMap(s =>
        s.output.flatMap(TurnJournal.failure).map(Turn.Step.family(s.name).getOrElse(s.name) -> _)
      )
      .nextOption()

  /** What the `record-speech` step recorded became of a heard-rooted turn's draft; `None` when
    * the step is not recorded, or recorded a failure. `Left` when its output does not read.
    */
  def speech(steps: Vector[StepRecord]): Either[String, Option[Outcome]] = {
    read[Either[TurnFailure, Outcome]](steps, Turn.Step.RecordSpeech).map(_.flatMap(_.toOption))
  }

  /** The reply the turn's summary was asked for, as `steps`' `summarise` step recorded it, its
    * usage whole; `None` when no summary was asked, it failed, or its output cannot be read.
    */
  def summaryReply(steps: Vector[StepRecord]): Option[Message.Assistant] =
    read[Either[TurnFailure, Message.Assistant]](steps, Turn.Step.Summarise).toOption.flatten
      .flatMap(_.toOption)

  /** The tool loop's calls `steps` show given up on, by round and index, each from 0 (the
    * `n` and `j` of `call:n:j`). A call whose edge answered in the end is not among them.
    */
  def givenUp(steps: Vector[StepRecord]): Map[(Int, Int), GivenUp] = {
    val journal = summon[grit.core.durable.Journaled[Either[TurnFailure, RequestState]]]
    def state(s: StepRecord): Option[RequestState] =
      s.output.flatMap(journal.decode(_).toOption).flatMap(_.toOption)
    steps.flatMap { s =>
      Loop.of(s.name) match {
        case Some(Loop.Expire(n, j)) =>
          state(s).collect { case RequestState.Expired => (n, j) -> GivenUp.Expired }
        case Some(Loop.Abandon(n, j)) =>
          state(s).collect { case RequestState.Expired | RequestState.Claimed =>
            (n, j) -> GivenUp.Abandoned
          }
        case _ => None
      }
    }.toMap
  }

  /** The branch grit read of each run `steps`' `delegate` calls started or sent findings back to,
    * as each ended, in the order recorded; none for a read that recorded no branch (a run that
    * codes nowhere, a branch the turn may not read, a read recorded before branches were). Why
    * not: a read step's output does not read.
    */
  def delegatedBranches(steps: Vector[StepRecord]): Either[String, Vector[BranchState]] =
    sequence(steps.collect {
      case StepRecord(name, Some(output), _) if Loop.of(name).exists {
            case Loop.Read(_, _) => true
            case _ => false
          } =>
        Spawning.recordedBranch(output).left.map(why => s"$name: $why")
    }).map(_.flatten)

  /** A tool call the turn stopped waiting for. */
  enum GivenUp {

    /** No edge claimed it in time. */
    case Expired

    /** Its edge claimed it and did not answer in time. */
    case Abandoned
  }

  /** What a ledger row of `turn` paid for, by the id of the entry it is kept under; `None`
    * for an id none of `turn`'s calls is kept under.
    */
  def role(turn: TurnRef, entry: EntryId): Option[Role] = {
    val id = EntryId.value(entry)
    // The last part of an id, as a number: a candidate index, confirmed only by the id it makes.
    val last = id.lastIndexOf(':') match {
      case -1 => None
      case k => id.drop(k + 1).toIntOption.filter(_ >= 0)
    }
    // Where a move's answered call is kept, as its record step keeps it: `move:{wf}:{name}`.
    val moves = s"move:${WorkflowId.value(turn.workflowId)}:"
    if (entry == turn.replyId || entry == turn.draftId) Some(Role.Reply)
    else if (entry == TurnJudge.id(turn)) Some(Role.Judge)
    else if (entry == TurnSummary.id(turn)) Some(Role.Summary)
    else if (entry == TurnWeighing.id(turn)) Some(Role.Weigh)
    else if (id.startsWith(s"${Extract.Prefix}${WorkflowId.value(turn.workflowId)}:"))
      Some(Role.Extract)
    else if (
      Vector(TurnAgenda.placedId(turn), TurnAgenda.describedId(turn), TurnVerdict.verdictId(turn))
        .contains(entry)
    ) Some(Role.Agenda)
    else if ((0 +: last.toVector).exists(i => Turn.queryId(turn, i) == entry)) Some(Role.Query)
    else if (id == s"${moves}needs") Some(Role.Needs)
    else if (id == s"${moves}query") Some(Role.Query)
    else if (id.startsWith(s"${moves}relevance-"))
      id.stripPrefix(s"${moves}relevance-").toIntOption.filter(_ >= 0).map(Role.Relevance(_))
    else last.filter(n => TurnTools.callId(turn, TurnLoop.Round.at(n)) == entry).map(Role.Round(_))
  }

  /** What a model call of a turn was for. */
  enum Role {

    /** The classifier call judging whether the turn's message needs a search ([[TurnNeeds]]). */
    case Needs

    /** Assembly's search query. */
    case Query

    /** A classifier call judging batch `batch` (from 0) of what the turn's search found. */
    case Relevance(batch: Int)

    /** Placing the turn's message on its conversation's agenda, describing an item, or the
      * reply's verdict on one.
      */
    case Agenda

    /** The reply to round `index` (from 0) of the tool loop, which called tools. */
    case Round(index: Int)

    /** The reply, or a heard-rooted turn's draft. */
    case Reply

    /** The judge of a heard-rooted turn's draft. */
    case Judge

    /** The turn's summary. */
    case Summary

    /** Live triage's set asked of the message said to grit the turn answers, before its offer
      * ([[TurnWeighing.Weighed.Asked]]).
      */
    case Weigh

    /** A question `extract` put to a hidden item ([[Extract.costId]]). */
    case Extract
  }

  private val Loop = TurnRound.Names.Step

  /** The output of the step named `name` among `steps`, read by `A`'s journal; `None` when no
    * such step recorded one.
    */
  /** What a turn's search was: the query it wrote, the results its `search` step recorded, and
    * each judged one's verdict, in its batches' order.
    */
  final case class Retrieval(
      written: Querying.Written,
      results: Results,
      verdicts: Vector[(Retrieved, TurnRelevance.Verdict)]
  )

  /** What `steps` recorded of the turn's search; `None` when the turn wrote no query, its
    * search failed, or it ran before its window was drawn in steps. `Left` when an output does
    * not read.
    */
  def retrieval(steps: Vector[StepRecord]): Either[String, Option[Retrieval]] = {
    for {
      queried <- steps.find(_.name == Turn.Step.Query) match {
        case None => Right(None)
        case Some(s) => made[Either[TurnFailure, Querying]](s).map(Some(_))
      }
      found <- read[Either[TurnFailure, Results]](steps, Turn.Step.Search)
      verdicts <- sequence(
        steps
          .filter(s => Turn.Step.family(s.name).contains(Turn.Step.Relevance))
          .map(made[Vector[(Retrieved, TurnRelevance.Verdict)]](_))
      )
    } yield (queried.flatMap(_.toOption), found.flatMap(_.toOption)) match {
      case (Some(written: Querying.Written), Some(results)) =>
        Some(Retrieval(written, results, verdicts.flatten))
      case _ => None
    }
  }

  /** What the `ask:needs` step `steps` recorded: the needs gate's verdict, unjudged when it
    * asked nothing; `None` when the turn ended before it. `Left` when its output does not read.
    */
  def needs(steps: Vector[StepRecord]): Either[String, Option[TurnRelevance.Verdict]] =
    steps.find(_.name == Turn.Step.Needs) match {
      case None => Right(None)
      case Some(s) => made[TurnRelevance.Verdict](s)(using TurnJournal.verdict).map(Some(_))
    }

  /** The document versions the turn's reply or draft counted as followed; `None` when `append`
    * is not recorded, or recorded a failure. `Left` when its output does not read.
    */
  def followed(steps: Vector[StepRecord]): Either[String, Option[Vector[DocumentVersionId]]] =
    read[Either[TurnFailure, TurnSteps.Appended]](steps, Turn.Step.Append)
      .map(_.flatMap(_.toOption).map(_.followed))

  /** What a judgment's recorded `ask:{name}` step `s` made; `Left`, naming it, when it does not
    * read.
    */
  private def made[A](s: StepRecord)(using grit.core.durable.Journaled[A]): Either[String, A] =
    s.output
      .toRight("no output")
      .flatMap(Judging.made[A](_))
      .left
      .map(why => s"${s.name}: $why")

  /** The output `steps` recorded under the step `name`, decoded; `None` when none is recorded,
    * `Left` naming the step when it does not decode.
    */
  private[turn] def read[A](steps: Vector[StepRecord], name: String)(using
      journal: grit.core.durable.Journaled[A]
  ): Either[String, Option[A]] =
    steps.find(_.name == name).flatMap(_.output) match {
      case None => Right(None)
      case Some(output) => journal.decode(output).map(Some(_)).left.map(why => s"$name: $why")
    }
}
