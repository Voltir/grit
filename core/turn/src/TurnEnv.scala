package grit.turn

import java.time.Instant

import scala.concurrent.duration.FiniteDuration

import grit.act.moves.{MoveRecords, MovesEnv}
import grit.act.phase.Placing
import grit.core.agent.{Subagent, Subagents}
import grit.core.allot.{EffortRouting, Tasking}
import grit.core.classify.ClearedClassifier
import grit.core.clock.{Clock, Fresh}
import grit.core.context.ContextAssembler
import grit.core.document.DocumentStore
import grit.core.edge.{Deliveries, EdgeDirectory, ToolRequests}
import grit.core.files.PieceStore
import grit.core.host.Allowlist
import grit.core.id.{
  AgentType,
  ClaimHolder,
  ConversationId,
  EdgeName,
  EntryId,
  Harness,
  SessionId,
  TurnRef,
  WorkflowId
}
import grit.core.identity.Principal
import grit.core.inbox.SpawnInbox
import grit.core.persona.Persona
import grit.core.place.{Place, Reaches, Repository, Service, WorksIn}
import grit.core.provider.{Models, TokenEstimator}
import grit.core.recipe.TurnRecipe
import grit.core.session.{Event, Session, Sessions}
import grit.core.speech.{Speaking, SpeechStore}
import grit.core.spend.{Budget, Spending}
import grit.core.stitch.{StitchStore, Tuning}
import grit.core.store.{
  Askers,
  ConversationStore,
  Db,
  EntrySearch,
  EntryStore,
  Jot,
  ModelProfileStore,
  Origin,
  Payload,
  Principals,
  PromptStore,
  StoreError,
  Tx,
  UsageLedger,
  VoiceStore
}
import grit.core.tool.{Gate, Tool, ToolName, ToolSets, Toolbox}
import grit.core.triage.{Corpora, Tags, TriageStore, Weighing}

/** What a turn works with besides its `Durable` and its [[TurnTooling]]: its [[TurnRecords]]
  * and [[TurnHosting]], then the capabilities it calls. `assembler` builds its window,
  * `classifier` places its message on the agenda, `models` holds the catalog the turn
  * pins and makes each role's calls under its pin, `db` reads the store outside a
  * transaction, `clock` dates entries and paces the reply's stream, and `fresh` tags each
  * attempt at a model call ([[TurnStream]]); `classifier` also judges an unprompted turn's
  * draft, settled as [[TurnSpeech]] says, and stitches a conversation's first message as
  * [[TurnStitching]] says. `weighing` is what its root's answers are read from, or asked
  * of, before its offer ([[TurnWeighing]]); `routing`, what its `route` step reads besides
  * its clearances ([[TurnRouting]]). `moveRecords` keeps the costs of the asks it makes as
  * moves ([[moves]]). `spawns` is where a spawned child's turn rings its parent once it ends
  * ([[Turn.body]]). Two of them write: `stitching`'s `placements`, which queues an opening's
  * placement and waits for it, and `spawns`, which records and starts a child and rings a
  * parent; a step body that captures this and calls neither can only read the store.
  */
final case class TurnEnv(
    records: TurnRecords,
    hosting: TurnHosting,
    moveRecords: MoveRecords,
    assembler: ContextAssembler,
    classifier: ClearedClassifier^,
    models: Models^,
    db: Db^,
    clock: Clock^,
    fresh: Fresh^,
    speech: TurnSpeech,
    stitching: TurnStitching^,
    weighing: TurnWeighing^,
    routing: TurnRouting^,
    spawns: SpawnInbox^
) {

  /** What the turn's moves are made with: its own models, classifier, db and clock, their costs
    * kept by `moveRecords`.
    */
  def moves: MovesEnv^{this} =
    MovesEnv(moveRecords, models, classifier, db, clock)
}

/** What a turn's `route` step reads besides its clearances: the task questions it asks its root
  * when the pins it may be routed to are of more than one grade (`tasks`), the daily budget
  * and the spend its headroom is read from, and whether its route lays an effort over its pin's.
  */
final case class TurnRouting(
    tasks: Tasking^,
    budget: Budget,
    spending: Spending,
    effort: EffortRouting
)

/** What a turn's root is weighed by before its offer (ADR 0025): the tags live triage kept
  * for a heard message (`triage`), or, for a message said to grit whose answers its recipe
  * reads, live triage's set asked of it (`said`), which keeps nothing.
  */
final case class TurnWeighing(triage: TriageStore, said: Weighing^)

object TurnWeighing {

  /** What a turn's root was weighed with, by where it came from, or why asking failed. */
  enum Weighed {

    /** The tags live triage kept for the heard message the turn answers. */
    case Kept(kept: Tags)

    /** Live triage's set asked of the message said to grit the turn answers: a classifier
      * call the turn made, whose cost its `offer` step records under [[id]].
      */
    case Asked(asked: Weighing.Weighed)

    /** The turn's root was to be weighed, and was not, for `why`: its stores did not read
      * ([[Weighing.Unweighed.Unread]]), or live triage's set was to be asked of the message
      * said to grit it answers and was not. Its offer withholds nothing.
      */
    case Failed(why: Weighing.Unweighed)

    /** The answers its offer reads; none when asking failed. */
    def answers: Option[Tags] = this match {
      case Kept(kept) => Some(kept)
      case Asked(asked) => Some(asked.tags)
      case Failed(_) => None
    }
  }

  /** The id `turn`'s asking of its root is kept under in the usage ledger, in its `offer`
    * step's transaction; no entry has it.
    */
  def id(turn: TurnRef): EntryId = EntryId(s"weigh:${WorkflowId.value(turn.workflowId)}")
}

/** How a conversation's first message is stitched to an exchange in its room, and its strand
  * read (ADR 0060): the placements kept (`stitches`), the room's `search`, the `tuning`, and
  * what its opening's placement is waited on through (`placing`).
  */
final case class TurnStitching(
    stitches: StitchStore,
    search: EntrySearch,
    tuning: Tuning,
    placing: Placing.Env^
)

/** What a turn rooted on a heard message settles its draft against (ADR 0022): whether and
  * within what grit speaks (`speaking`, read when the draft is settled), where each decision
  * is kept (`store`), and the replies edges await (`deliveries`), where a posted one is sent.
  */
final case class TurnSpeech(speaking: Speaking, store: SpeechStore, deliveries: Deliveries)

/** Where a turn's entries, their costs and its model profile are written, how a request is
  * priced, whose names its messages are shown under (`principals`), the plugins'
  * documents and pieces its window shows and counts as placed (`documents`, `pieces`), and
  * where it records its session (`sessions`).
  */
final case class TurnRecords(
    entries: EntryStore,
    ledger: UsageLedger,
    estimator: TokenEstimator,
    profiles: ModelProfileStore,
    principals: Principals,
    documents: DocumentStore,
    pieces: PieceStore,
    sessions: TurnSessions
)

/** Where a turn records its session, one per conversation ([[grit.core.id.SessionId]]'s rule),
  * and the claim holder a conversation from each origin works as, whose claims its session
  * keeps from lapsing ([[grit.core.claim.Claim.lapses]]). Grit's own sessions; another
  * harness's are recorded by an edge through [[grit.core.edge.EdgeSessions]] (ADR 0050).
  */
final case class TurnSessions(store: Sessions, holder: Origin -> Option[ClaimHolder]) {

  /** `kind` with `shape`, logged as the event `n` at `at` on the session of `turn`'s
    * conversation (as `conversations` reads it): run by the turn's asker (as `askers` reads it),
    * at the conversation's label and place, working as the holder [[holder]] names for its
    * origin. A closing is logged only on a session already recorded, so a turn that logged no
    * call opens none. `Right`, keeping nothing, when the asker is no person, the conversation is
    * gone, no event can be made ([[Event.of]]), or the session is kept where the turn does not
    * read; `Left` when the store fails otherwise.
    */
  def record(
      conversations: ConversationStore,
      askers: Askers,
      turn: TurnRef,
      n: Long,
      at: Instant,
      kind: Event.Kind,
      shape: Event.Shape
  )(using Tx^): Either[StoreError, Unit] =
    conversations.get(turn.conversationId).flatMap {
      case None => Right(())
      case Some(c) =>
        // An event that cannot be made is no event, as one the store refuses is.
        val made = for {
          id <- SessionId.of(Harness.Grit, ConversationId.value(c.id))
          event <- Event.of(n, at, kind, shape)
        } yield (id, event)
        made.fold(
          _ => Right(()),
          (id, event) =>
            opened(id, kind).flatMap {
              case false => Right(())
              case true =>
                askers.of(turn).flatMap {
                  case Some(by: Principal.Person) =>
                    val header =
                      Session.Header(id, None, by, c.label, c.origin.place, holder(c.origin))
                    store.record(header, Vector(event)) match {
                      case Left(StoreError.Invalid(_)) => Right(())
                      case other => other.map(_ => ())
                    }
                  case _ => Right(())
                }
            }
        )
    }

  /** Whether an event of `kind` may be logged on the session `id`: any but a closing, and a
    * closing when this transaction reads the session.
    */
  private def opened(id: SessionId, kind: Event.Kind)(using Tx^): Either[StoreError, Boolean] =
    kind match {
      case Event.Kind.Closing(_) =>
        store.read(id) match {
          case Left(StoreError.Invalid(_)) => Right(false)
          case other => other.map(_.isDefined)
        }
      case _ => Right(true)
    }
}

/** What a turn offers, and where its hosted calls go (ADR 0017): each conversation's origin,
  * the system prompt and tool set each turn was offered (by content id), the requests its
  * hosted calls become, which edge serves a place, `voices`, the voice the turn's prompt
  * speaks in, and `askers`, who each turn's requests are made for.
  */
final case class TurnHosting(
    conversations: ConversationStore,
    prompts: PromptStore,
    toolSets: ToolSets,
    requests: ToolRequests,
    edges: EdgeDirectory,
    voices: VoiceStore,
    askers: Askers
) {

  /** The offer `recorded` names, read from `toolSets` and `prompts` by id ([[TurnOffer.load]],
    * which says why a step's body may read it on every run unrecorded); `TurnFailure.Store`
    * naming the set or fragment not kept.
    */
  def offered(recorded: TurnOffer.Recorded)(using Tx^): Either[TurnFailure, TurnOffer] =
    TurnOffer.load(toolSets, prompts, recorded).left.map(TurnFailure.ofStore)
}

/** The tools a turn's model may call in its loop ([[TurnLoop]]), and how the loop runs; the
  * order its tools are offered in: the module's README, "What a turn is offered".
  * `tools` run in the turn's own steps and act only through the capabilities `C`;
  * `operator`, too, but are offered only in a conversation with the person running grit
  * ([[grit.core.store.Audience.operator]]); `hosted` are run by an edge serving the conversation's workspace, and act through nothing here.
  * `jot` keeps each call's result from inside its step ([[TurnTools.Settling]]); `budget`
  * bounds its model calls, the last told to call no tool, and its requests' input when it says so; a call a person approves first
  * waits its tool's own time for their answer ([[grit.core.tool.Gate.Ask]]), at most
  * `answerWithin`. `worksIn` gives a conversation with no directory
  * its workspace ([[WorksIn.of]]); `reaches` gives a turn the services it reaches besides it
  * ([[Reaches.of]]), a heard-rooted one only their read tools, by links that let it
  * ([[Reaches.Heard]]). `recipe` shapes each turn by what it answers: its window's
  * width, and which of those services' tools it is offered, by the corpora
  * `knowledge` says supply each ([[grit.core.triage.Corpora.supplied]]). `persona`
  * is who the turn is told it is ([[TurnPrompt.called]]); `renders`, what each served edge
  * says its replies show, by its name ([[grit.core.edge.ServedEdge.renders]]). `administering`
  * are offered only on a turn a person put to grit (its root `Addressed` or `ByName`) in a room
  * an edge holds with colleagues ([[grit.core.store.Audience.Colleagues]]), never a heard or
  * unprompted turn, nor one in a direct message, a job's run or a directory's conversation;
  * whatever tools the deployment's `Offered` chose, which governs only the coding and operator
  * tools. `conversing`, grit's own tools for a conversation with people, are offered unless
  * `recipe` briefs the turn for one task ([[grit.core.recipe.Briefing.Tasked]]). `subagents`
  * are the types a spawned child runs as ([[spawnedAs]], [[TurnTooling.at]]). `hostedAt` holds
  * the engine-described tools a turn not spawned is offered besides `hosted` while its
  * workspace is the key ([[TurnTooling.at]]).
  */
final case class TurnTooling[C^](
    tools: Toolbox[C],
    operator: Toolbox[C],
    hosted: Vector[Tool.Offered],
    jot: Jot^,
    budget: TurnLoop.Rounds,
    answerWithin: FiniteDuration = Gate.AnswerWithin,
    worksIn: Vector[WorksIn] = Vector.empty,
    reaches: Vector[Reaches] = Vector.empty,
    recipe: TurnRecipe = TurnRecipe.Shipped,
    knowledge: Corpora = Corpora.Empty,
    persona: Persona = Persona.Grit,
    administering: Toolbox[C] = Toolbox.Empty,
    renders: Map[EdgeName, String] = Map.empty,
    conversing: Toolbox[C] = Toolbox.Empty,
    subagents: Spawnable = Spawnable.empty,
    hostedAt: Map[Place, Vector[Tool.Offered]] = Map.empty
) {

  /** The type a run begun with `note` runs as: [[TurnFailure.Undeclared]] when its type is not
    * among `subagents`.
    */
  def spawnedAs(note: Payload.Spawn): Either[TurnFailure, Spawnable.Child] =
    subagents(note.agent).toRight(TurnFailure.Undeclared(note.agent))
}

/** A deployment's subagents as its turns run them, `declared`: each type, with the hosted tools
  * a child of it is offered ([[Spawnable.of]]), and `hosts`, the repositories this process's edges
  * serve a coding child in.
  */
final case class Spawnable private (
    declared: Subagents,
    byType: Map[AgentType, Spawnable.Child],
    hosts: Set[Repository]
) extends caps.Pure {
  def apply(agent: AgentType): Option[Spawnable.Child] = byType.get(agent)
}

object Spawnable {

  /** A type a child runs as, and the hosted tools it is offered: a coding type's, for its
    * allowlist, at its repository; none for any other.
    */
  final case class Child private[Spawnable] (subagent: Subagent, hosted: Vector[Tool.Offered])
      extends caps.Pure {

    /** Where it works: its repository's place for a coding type, else nowhere. */
    def workspace: Option[Place] = subagent.tools match {
      case Subagent.Tools.Coding(_, repository, _) => Some(repository.place)
      case Subagent.Tools.Services(_) => None
    }

    /** The services it reaches besides its workspace. */
    def services: Vector[Service] = subagent.tools match {
      case Subagent.Tools.Coding(services, _, _) => services
      case Subagent.Tools.Services(services) => services
    }
  }

  val empty: Spawnable = Spawnable(Subagents.empty, Map.empty, Set.empty)

  /** Each of `subagents`, a coding type offered the hosted tools `coding` describes for its
    * repository and allowlist, in a process whose edges serve a coding child in `hosts`.
    */
  def of(
      subagents: Subagents,
      coding: (Repository, Allowlist) -> Vector[Tool.Offered],
      hosts: Set[Repository]
  ): Spawnable =
    Spawnable(
      subagents,
      subagents.byType.map { (agent, s) =>
        agent -> Child(
          s,
          s.tools match {
            case Subagent.Tools.Coding(_, repository, allowlist) => coding(repository, allowlist)
            case Subagent.Tools.Services(_) => Vector.empty
          }
        )
      },
      hosts
    )
}

object TurnTooling {

  /** Why `own` cannot be a turn's tools beside those every turn adds: it names `topic`,
    * read_hidden, extract or delegate ([[TurnDelegate]]); `None` when it can. A deployment
    * asks it where it builds its tools, so a clash fails at its start rather than on every turn.
    */
  def reserving[C^](own: Toolbox[C]): Option[String] =
    // An addressed turn's offer adds every reserved tool, topic among them.
    TurnShown
      .offered(own, None, TurnOffer.Root.Addressed)
      .left
      .toOption
      .map(TurnFailure.reason)
      .orElse(
        own
          .tool(TurnDelegate.Name)
          .map(_ => s"${ToolName.value(TurnDelegate.Name)} is grit's own tool's name")
      )

  /** What a turn rooted at `root` is offered from: for [[TurnOffer.Root.Spawned]], its type's
    * persona, services and hosted tools, briefed for one task ([[TurnRecipe.Tasked]]), with
    * none of `tooling`'s own, operator, administering or conversing tools, nor any subagent. Of
    * a type `tooling.subagents` no longer declares, as when it is removed between `pin-models`
    * and the offer, the deployment's persona and no tools. For any other root, `tooling`, its
    * `hosted` joined by what `hostedAt` holds for `workspace`. Either way its `hostedAt` is
    * empty.
    */
  def at[C^](
      tooling: TurnTooling[C]^,
      root: TurnOffer.Root,
      workspace: Option[Place]
  ): TurnTooling[C]^{tooling} =
    root match {
      case TurnOffer.Root.Spawned(agent) =>
        val child = tooling.subagents(agent)
        tooling.copy(
          tools = Toolbox.Empty,
          operator = Toolbox.Empty,
          hosted = child.fold(Vector.empty)(_.hosted),
          worksIn = Vector.empty,
          reaches = child.fold(Vector.empty)(_.services.map(Reaches(Place.Everywhere, _))),
          recipe = TurnRecipe.Tasked,
          persona = child.fold(tooling.persona)(_.subagent.persona),
          administering = Toolbox.Empty,
          conversing = Toolbox.Empty,
          subagents = Spawnable.empty,
          hostedAt = Map.empty
        )
      case TurnOffer.Root.Addressed | TurnOffer.Root.Heard | TurnOffer.Root.Named |
          TurnOffer.Root.ByName | TurnOffer.Root.Occasion =>
        tooling.copy(
          hosted =
            tooling.hosted ++ workspace.flatMap(tooling.hostedAt.get).getOrElse(Vector.empty),
          hostedAt = Map.empty
        )
    }
}
