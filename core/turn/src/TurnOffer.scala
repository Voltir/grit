package grit.turn

import java.time.ZoneId

import grit.core.context.Width
import grit.core.edge.Advert
import grit.core.id.{AgentType, ClaimHolder, TurnRef}
import grit.core.place.{Place, Reaches, Service, WorksIn}
import grit.core.prompt.{FragmentId, SystemPrompt, Voice}
import grit.core.recipe.{Briefing, Offering, Rooted, ServiceOffer}
import grit.core.speech.Venue
import grit.core.store.{
  Audience,
  EntryStore,
  Focus,
  Origin,
  Payload,
  Position,
  Principals,
  PromptStore,
  StoreError,
  Tx
}
import grit.core.tool.{Hosted, Tool, ToolName, ToolSet, ToolSetId, ToolSets, Toolbox}
import grit.core.triage.{Corpora, Tags}
import grit.core.visibility.{Classification, Integrity}

/** What a turn offers its model, as its `offer` step decided (ADR 0016, 0017): the workspace
  * its hosted calls are addressed to, none when its conversation has none
  * ([[TurnOffer.workspaceOf]]); its tool set; its system prompt; its `root`, what it answers;
  * `advertised`, the tools of its set taken from its workspace's edge's advert
  * ([[TurnOffer.Recorded]]); `reached`, the tools of the set taken from a reached
  * service's advert, each with the place its calls are addressed to ([[placeOf]]); the
  * `width` its window is drawn at; and the zones its message is dated in, as
  * [[TurnOffer.Recorded]] says.
  */
final case class TurnOffer(
    workspace: Option[Place],
    tools: ToolSet,
    prompt: SystemPrompt,
    root: TurnOffer.Root,
    advertised: Vector[ToolName],
    reached: Map[ToolName, Place],
    width: Width,
    zoned: Option[TurnOffer.Zoned]
) {

  /** The system text every model call of the turn is sent. */
  def system: String = prompt.render

  /** Where a hosted call of `name` is addressed: the reached place its tool came from, else
    * the workspace; `None` when the conversation has neither.
    */
  def placeOf(name: ToolName): Option[Place] = reached.get(name).orElse(workspace)
}

object TurnOffer {

  /** The `offer` step's output: references only, the texts kept by id; the turn's `root`,
    * which decides the steps it takes after its reply; `advertised`, the offered tools taken
    * from the workspace's serving edge's advert ([[grit.core.tool.Hosted.advertised]]); and
    * `reached`, those taken from a reached service's, each with its place. [[toolbox]]
    * rebuilds both from the recorded set. `shaped`, what its recipe made of it; `None` for an
    * offer recorded before recipes, which was drawn at the deployed width with nothing
    * withheld. `zoned`, the zone its message is dated in; `None` for an offer recorded before
    * zones, whose message was dated in UTC. `briefing`, how its recipe briefs the turn, which
    * decides whether its calls offer [[TaskStatus]] ([[TurnLoop.offered]]); `Conversing` for an
    * offer recorded before it. `venue`, where a heard-rooted turn's draft is posted, as its
    * decision placed it ([[grit.core.speech.SpeechStore.venue]]); the thread for any other turn,
    * and for an offer recorded before placement.
    */
  final case class Recorded(
      workspace: Option[Place],
      tools: ToolSetId,
      prompt: Vector[FragmentId],
      root: Root,
      advertised: Vector[ToolName] = Vector.empty,
      reached: Map[ToolName, Place] = Map.empty,
      shaped: Option[TurnShape] = None,
      zoned: Option[Zoned] = None,
      briefing: Briefing = Briefing.Conversing,
      venue: Venue = Venue.Thread
  ) {

    /** The width the turn's window is drawn at: its shape's, else the deployed width. */
    def width: Width = shaped.fold(Width.Deployed)(_.width)

    /** How its turn's calls offer [[TaskStatus]], from its `briefing` and `root`. */
    def handoff: TaskStatus.Handoff = TaskStatus.Handoff.of(briefing, root)

    /** Whether its turn may read what its gate hides: [[Hiding.Sealed]] for a turn briefed for
      * one task in a workspace (a run of `grit work`, or a spawned coding child), whose tools
      * work in a checkout; [[Hiding.Readable]] for any other.
      */
    def hiding: Hiding = (briefing, workspace) match {
      case (Briefing.Tasked, Some(_)) => Hiding.Sealed
      case _ => Hiding.Readable
    }
  }

  /** The zones a turn's message is dated in ([[TurnShown.answering]]), as its `offer` step found
    * them: `person`, where the source of the account that wrote its first entry places them
    * ([[grit.core.store.Principals.zoneOf]]), `None` when no source does (a local session, a job's
    * run, an account whose source names no zone); and `deployment`, the deployment's
    * ([[grit.core.spend.Budget.zone]]), in which a person whose zone is not known, and other people in
    * a channel, are read.
    */
  final case class Zoned(person: Option[ZoneId], deployment: ZoneId) {

    /** The zone the message is dated in: the person's, else the deployment's. */
    def dated: ZoneId = person.getOrElse(deployment)
  }

  /** What a turn answers: a message said to grit (`Addressed`); a heard one triage decided to
    * answer as said to grit, having read it as put to grit by name
    * ([[grit.core.speech.Decision.Answering]]): offered, told, shaped, written and summarised
    * as an `Addressed` one, its reply posted by its edge and its speech row kept
    * ([[grit.core.speech.Outcome.Replied]]) (`ByName`); or a heard one grit chose to draft a
    * reply to (`Heard`, [[grit.core.speech.Decision.Drafting]]). `Named` is a heard message
    * put to grit by name as an offer recorded it before such messages were answered as said
    * to grit: drafted, unjudged, and posted through speech
    * ([[grit.core.speech.Speech.postNamed]]); no offer records it now. An offer recorded
    * before roots existed is `Addressed`. `Occasion` is grit's own note of a job's occasion
    * ([[grit.core.store.Payload.Occasion]]), drafted with no search and posted where its
    * decision placed it. `Spawned` is a turn of a spawn-rooted conversation ([[SpawnNote]]),
    * offered and told as its type `agent` says ([[TurnTooling.at]]), otherwise as an
    * `Addressed` one.
    */
  enum Root {
    case Addressed, Heard, Named, ByName, Occasion
    case Spawned(agent: AgentType)
  }

  /** What `turn` is offered now, kept, and recorded as `turn`'s prompt: its conversation's
    * workspace ([[workspaceOf]]); the tools of `tooling`, of the live edge serving that
    * workspace and of each service `tooling.reaches` links its place to
    * ([[grit.core.place.Reaches.of]]), and its prompt's fragments, each in the order the
    * module's README gives ("What a turn is offered"). Of a reached service, a heard-rooted
    * turn is offered only the [[grit.core.tool.ToolSet.Entry.readOnly]] tools of a link whose
    * `heard` is [[grit.core.place.Reaches.Heard.ReadOnly]]. A service place, its
    * workspace or one it reaches, offers nothing when the turn does not read from it
    * ([[grit.core.store.Tx.readsFrom]]): a reached one is not named, and of a workspace an edge
    * serves the prompt says only that its tools are not available ([[TurnPrompt.Serving]]); and its tools that declare
    * no destination only when the turn also sends to it ([[grit.core.store.Tx.sendsTo]]):
    * their arguments go to it. An advertised tool that writes
    * ([[grit.core.tool.ToolSet.Entry.writes]]) is offered only the places the turn writes to,
    * and not at all when none is; what it sends and writes out is checked at `at`; one the engine describes, only when it writes to all of its
    * places. Its prompt is briefed ([[TurnPrompt.Briefed]]) when `holder` names one its
    * conversation's origin works as. Its root is `Spawned` when its conversation is
    * spawn-rooted ([[SpawnNote]]), whatever its own first entry: offered from its type's tooling
    * ([[TurnTooling.at]])
    * at the workspace its type names ([[Spawnable.Child.workspace]]), whose tools only an edge
    * serving that place offers. Else it is `ByName` when its first entry in
    * `entries` is a heard message ([[grit.core.store.Payload.Heard]]) and `answering` (triage
    * decided to answer it as said to grit, [[grit.core.speech.Decision.Answering]]), `Heard`
    * for any other heard message, `Occasion` when it is an occasion
    * ([[grit.core.store.Payload.Occasion]]); else `Addressed`. A `ByName` turn is offered, told
    * and shaped as an `Addressed` one, an `Occasion` one as a `Heard` one at its room's top
    * level. A `Heard` or `Occasion` turn records `venue`,
    * where its decision placed its draft; any other, its thread.
    *
    * `tooling.recipe` shapes it by its root ([[grit.core.recipe.Rooted]]: a heard message at
    * the focus it was said at, [[grit.core.store.Origin.focus]]): the shaping's width is
    * recorded for its window, and its offering decides each service it takes tools from (its
    * workspace's, then those it reaches) by the sources `tooling.knowledge` says supply it and
    * `weighed`'s answers (none when `weighed` is `None` or `Unanswered`,
    * [[grit.core.recipe.Offering.decide]]). A withheld service's tools are left out of the set,
    * `advertised` and `reached`, and what it may reach there or besides is not said; all of it
    * is in `shaped`, and its edge's instructions are not carried. A repository workspace's
    * instructions are carried only where what is said there is believed at member
    * ([[grit.core.visibility.Visibility.believedAt]]); its tools are offered either way. Its message is dated ([[Zoned]]) in the zone `principals` says its first
    * entry's account is placed in, else in `deployment`, the deployment's
    * ([[grit.core.spend.Budget.zone]]). `TurnFailure.Store` when a store fails, the conversation
    * is gone, or two tools offered share a name. A stored voice this build does not know is the
    * default, never a failure.
    */
  def decide[C^](
      hosting: TurnHosting,
      entries: EntryStore,
      principals: Principals,
      deployment: ZoneId,
      tooling: TurnTooling[C]^,
      turn: TurnRef,
      weighed: Option[Tags],
      answering: Boolean,
      venue: Venue,
      at: Classification,
      holder: Origin -> Option[ClaimHolder]
  )(using
      tx: Tx^
  ): Either[TurnFailure, Recorded] =
    (for {
      found <- hosting.conversations.get(turn.conversationId)
      conversation <- found.toRight(
        StoreError.Invalid(s"conversation of ${turn.workflowId} is gone")
      )
      all <- entries.list(turn.conversationId)
      first = all.filter(_.turnSeq == turn.turnSeq).minByOption(_.seq)
      // The root, how a recipe tells it apart, what it is told of it, and where it posts. Every
      // turn of a spawn-rooted conversation is its type's, whatever its own first entry.
      (root, rooted, unasked, placed) = SpawnNote.of(all).orElse(first.map(_.payload)) match {
        case Some(Payload.Heard(_)) if answering =>
          (Root.ByName, Rooted.Addressed, None, Venue.Thread)
        case Some(Payload.Heard(_)) =>
          val opening = all.minByOption(_.seq).map(_.id) == first.map(_.id)
          (
            Root.Heard,
            Rooted.Heard(
              conversation.origin.focus(if (opening) Position.Opening else Position.Reply)
            ),
            Some(venue match {
              case Venue.Thread => TurnPrompt.unprompted
              case Venue.Room(_) => TurnPrompt.unpromptedAtTop
            }),
            venue
          )
        case Some(Payload.Occasion(brief, _, _)) =>
          (Root.Occasion, Rooted.Heard(Focus.Open), Some(TurnPrompt.occasion(brief)), venue)
        case Some(Payload.Spawn(agent, _, _, _)) =>
          (Root.Spawned(agent), Rooted.Addressed, None, Venue.Thread)
        case _ => (Root.Addressed, Rooted.Addressed, None, Venue.Thread)
      }
      own = TurnTooling.at(tooling, root)
      shaping = own.recipe.at(rooted)
      // A child works where its type says, never where its room or its parent does.
      workspace = root match {
        case Root.Spawned(agent) => tooling.subagents(agent).flatMap(_.workspace)
        case _ => workspaceOf(conversation.origin, tooling.worksIn)
      }
      servedAt <- workspace.fold[Either[StoreError, Option[Advert]]](Right(None))(
        hosting.edges.serving
      )
      // Nothing of a workspace the turn does not read from is taken, as if no edge served it.
      advert = servedAt.filter(_ => workspace.exists(Tx.readsFrom(_)))
      served <- advert.fold[Either[StoreError, ToolSet]](Right(ToolSet.Empty))(a =>
        hosting.toolSets.get(a.tools)
      )
      // A directory is this machine, not outside grit: only a service is sent to.
      sends = workspace.flatMap(_.service).forall(Tx.sendsTo(_, at))
      names = served.tools.map(_.name).toSet
      // An engine-described tool is offered only as it is described, never narrowed.
      described = own.hosted.filter { h =>
        val whole = h.entry
        names.contains(h.name) &&
        whole.offerable(sends, at).map(_.writes.map(_.to)) == Some(whole.writes.map(_.to))
      }
      engines = (own.conversing.names ++ own.tools.names ++ own.operator.names ++
        own.administering.names ++ own.hosted.map(_.name) ++ Vector(TurnDelegate.Name)).toSet
      advertised = served.tools
        .filterNot(e => engines.contains(e.name))
        .flatMap(_.offerable(sends, at))
        .flatMap(Hosted.advertised)
      hosted: Vector[Tool.Offered] = described ++ advertised
      // A heard-rooted turn's draft runs its calls, and only its reply is gated: it reaches only
      // what its links let a heard turn read.
      (services, readOnly) = rooted match {
        case Rooted.Addressed => (Reaches.of(own.reaches, conversation.origin.place), false)
        case Rooted.Heard(_) =>
          val reads = own.reaches.filter(_.heard == Reaches.Heard.ReadOnly)
          (Reaches.of(reads, conversation.origin.place), true)
      }
      reached <- reachedFrom(hosting, services, engines ++ hosted.map(_.name), at, readOnly)
      reaching = reached.map((service, set, _) => (service, set))
      took = shape(shaping.offering, own.knowledge, weighed, workspace, hosted, reaching)
      (atWorkspace, reachedTook) = took.partition(_.via == TurnShape.Via.Workspace)
      kept = !atWorkspace.exists(_.offer.withheld)
      offeredHosted = if (kept) hosted else Vector.empty
      // shape takes the reached in reaching's order, one each.
      offeredReached = reached.zip(reachedTook).collect {
        case (r, t) if !t.offer.withheld => r
      }
      offeredReaching = offeredReached.map((service, set, _) => (service, set))
      administers = administering(root, conversation.origin)
      delegate <- delegating(own, root, conversation.origin, first, principals)
      whole <- setOf(own, conversation.origin, administers, delegate, hosted, reaching).map(_._2)
      offered <- setOf(
        own,
        conversation.origin,
        administers,
        delegate,
        offeredHosted,
        offeredReaching
      )
      (hostedSet, set) = offered
      _ <- hosting.toolSets.keep(set)
      _ <- if (whole.id == set.id) Right(()) else hosting.toolSets.keep(whole)
      // A system prompt is never stubbed, so a repository's files are taken only where what is
      // said there is believed at member, as its tools' results are (Visibility.believedAt).
      believed = workspace.forall(w =>
        w.repository.isEmpty || Tx
          .visibility(tx)
          .believedAt(w, Integrity.Member)
          .dominates(Integrity.Member)
      )
      place <- advert
        .filter(_ => believed)
        .fold[Either[StoreError, SystemPrompt]](Right(SystemPrompt.of(Vector.empty)))(a =>
          hosting.prompts.prompt(a.instructions)
        )
      // Each service the turn takes tools from brings the guidance its edge declared there.
      guidance <- hosting.prompts.prompt(offeredReached.collect {
        case (_, set, instructions) if set.tools.nonEmpty => instructions
      }.flatten)
      voice <- hosting.voices.current()
      // A turn briefed for one task is told neither grit's labels nor who may see what.
      conversing = own.recipe.briefing match {
        case Briefing.Conversing => true
        case Briefing.Tasked => false
      }
      prompt = SystemPrompt.of(
        Vector(
          if (conversing) TurnPrompt.Base else TurnPrompt.TaskBase,
          TurnPrompt.Candour,
          TurnPrompt.Answering
        ) ++ Option.when(conversing)(TurnPrompt.Security) ++ Vector(
          TurnPrompt.TagRule,
          TurnPrompt.edge(conversation.origin)
        ) ++ holder(conversation.origin).map(_ => TurnPrompt.Briefed) ++
          TurnPrompt.rendered(conversation.origin, own.renders) ++
          TurnPrompt.destination(conversation.origin) ++
          TurnPrompt.called(own.persona, conversation.origin) ++
          unasked ++
          TurnPrompt.voiced(own.persona, conversation.origin) ++
          Vector(TurnPrompt.room(conversation.origin, Tx.floor(tx))) ++
          Option.when(kept)(
            TurnPrompt.reach(
              workspace,
              servedAt.fold(TurnPrompt.Serving.Unserved)(_ =>
                TurnPrompt.Serving.Offering(hostedSet)
              )
            )
          ) ++
          offeredReaching.flatMap((service, set) => TurnPrompt.reached(service, set)) ++
          Voice.fragment(voice).filter(_ => conversation.origin.audience == Audience.Operator) ++
          place.fragments ++
          guidance.fragments
      )
      _ <- hosting.prompts.record(turn.workflowId, prompt)
      person <- first.fold[Either[StoreError, Option[ZoneId]]](Right(None))(e =>
        principals.zoneOf(e.id)
      )
    } yield Recorded(
      workspace,
      set.id,
      prompt.ids,
      root,
      if (kept) advertised.map(_.name) else Vector.empty,
      offeredReaching.flatMap((service, set) => set.tools.map(_.name -> service.place)).toMap,
      Some(TurnShape(shaping.width, whole.id, took)),
      Some(Zoned(person, deployment)),
      own.recipe.briefing,
      placed
    )).left.map(TurnFailure.ofStore)

  /** Each service a turn takes tools from, in order, as `offering` decides it by the sources
    * `knowledge` says supply it and `weighed`'s answers: `workspace`'s, when it is a service,
    * with `hosted`, then each of `reaching` with its set.
    */
  private def shape(
      offering: Offering,
      knowledge: Corpora,
      weighed: Option[Tags],
      workspace: Option[Place],
      hosted: Vector[Tool.Offered],
      reaching: Vector[(Service, ToolSet)]
  ): Vector[TurnShape.Took] = {
    val names: Vector[ToolName] = hosted.map(_.name)
    val from: Vector[(Service, TurnShape.Via, Vector[ToolName])] =
      workspace.flatMap(_.service).toVector.map((_, TurnShape.Via.Workspace, names)) ++
        reaching.map((service, set) => (service, TurnShape.Via.Reached, set.tools.map(_.name)))
    val answers = weighed.collect { case Tags.Weighed(answers, _, _) => answers }
    // decide gives one verdict per service, in order.
    Offering
      .decide(offering, knowledge.supplied, from.map(_._1), answers)
      .zip(from)
      .map((offer: ServiceOffer, f: (Service, TurnShape.Via, Vector[ToolName])) =>
        TurnShape.Took(offer, f._2, f._3)
      )
  }

  /** Whether a turn rooted at `root` from `origin` is offered its tooling's administering tools:
    * one a person put to grit, in a room an edge holds with colleagues.
    */
  private def administering(root: Root, origin: Origin): Boolean =
    (root match {
      case Root.Addressed | Root.ByName => true
      case Root.Heard | Root.Named | Root.Occasion | Root.Spawned(_) => false
    }) && (origin.audience match {
      case Audience.Colleagues => true
      case Audience.Operator | Audience.Nobody | Audience.Person => false
    })

  /** The `delegate` tool a turn rooted at `root`, whose first entry is `first`, from `origin`, is
    * offered over `tooling`'s subagents ([[TurnDelegate.tool]]): only when it declares some, the
    * turn is put to or heard by grit (never an occasion's, nor a spawned child's), its room is no
    * direct message's, and a person's account wrote its first entry, as
    * [[grit.core.inbox.SpawnInbox.spawned]] requires; that last read only when the rest hold.
    */
  private def delegating[C^](
      tooling: TurnTooling[C]^,
      root: Root,
      origin: Origin,
      first: Option[grit.core.store.Entry],
      principals: Principals
  )(using Tx^): Either[StoreError, Option[Tool.Offered]] = {
    val rooted = root match {
      case Root.Addressed | Root.ByName | Root.Heard | Root.Named => true
      case Root.Occasion | Root.Spawned(_) => false
    }
    (TurnDelegate.tool(tooling.subagents), first) match {
      case (Some(tool), Some(entry)) if rooted && !origin.room.direct =>
        principals.authors(Vector(entry.id)).map(by => Option.when(by.contains(entry.id))(tool))
      case _ => Right(None)
    }
  }

  /** The hosted tools of a turn from `origin` as a set, and its whole set: `hosted`, then the
    * tools of `reaching` that [[Hosted.advertised]] offers, then `tooling`'s conversing tools
    * unless its recipe briefs the turn for one task, then its own, then `delegate`, then its
    * operator tools for the operator, then its administering tools when `administers`. Why not,
    * naming a name two of them share.
    */
  private def setOf[C^](
      tooling: TurnTooling[C]^,
      origin: Origin,
      administers: Boolean,
      delegate: Option[Tool.Offered],
      hosted: Vector[Tool.Offered],
      reaching: Vector[(Service, ToolSet)]
  ): Either[StoreError, (ToolSet, ToolSet)] =
    Toolbox
      .of[{}](hosted*)
      .map(_.set)
      .flatMap(h =>
        (tooling.recipe.briefing match {
          case Briefing.Conversing => Toolbox.joined(tooling.conversing, tooling.tools)
          case Briefing.Tasked => Right(tooling.tools)
        })
          .flatMap(own => Toolbox.of[{}](delegate.toVector*).flatMap(d => Toolbox.joined(own, d)))
          .flatMap(every =>
            if (origin.audience.operator) Toolbox.joined(every, tooling.operator) else Right(every)
          )
          .flatMap(own =>
            if (administers) Toolbox.joined(own, tooling.administering) else Right(own)
          )
          .flatMap(_.preceded(hosted ++ reaching.flatMap(_._2.tools).flatMap(Hosted.advertised)))
          .map(all => (h, all.set))
      )
      .left
      .map(refused => StoreError.Invalid(refused.message))

  /** The offer `recorded` names, its tool set read from `toolSets` and its prompt from
    * `prompts` by id. Both are kept by content hash, written once and never changed, so every
    * run reads the same offer for the same ids: the read needs no recording of its own, and a
    * step's body may make it each time it runs. `StoreError.Invalid` naming the set, or the
    * first fragment, not kept.
    */
  def load(toolSets: ToolSets, prompts: PromptStore, recorded: Recorded)(using
      Tx^
  ): Either[StoreError, TurnOffer] =
    for {
      set <- toolSets.get(recorded.tools)
      prompt <- prompts.prompt(recorded.prompt)
    } yield TurnOffer(
      recorded.workspace,
      set,
      prompt,
      recorded.root,
      recorded.advertised,
      recorded.reached,
      recorded.width,
      recorded.zoned
    )

  /** The tools `offer`'s set names, in its order: each conversing tool, own tool, operator tool
    * or administering tool of `whole` as `offer`'s root takes it ([[TurnTooling.at]]: a spawned
    * child's type's, never `whole`'s own), else its hosted one, else, for a name `offer` took
    * from an advert, its workspace's or a reached service's, that tool as
    * [[grit.core.tool.Hosted.advertised]] makes it from the set's entry, else a stand-in for
    * a tool this build no longer has ([[Tool.gone]]).
    */
  def toolbox[C^](whole: TurnTooling[C]^, offer: TurnOffer): Toolbox[C] = {
    val tooling = TurnTooling.at(whole, offer.root)
    val chosen: Vector[Tool.Offered^{C}] = offer.tools.tools.map { entry =>
      tooling.conversing
        .tool(entry.name)
        .orElse(tooling.tools.tool(entry.name))
        .orElse(tooling.operator.tool(entry.name))
        .orElse(tooling.administering.tool(entry.name))
        .orElse[Tool.Offered^{C}](
          Option
            .when(entry.name == TurnDelegate.Name)(())
            .flatMap(_ => TurnDelegate.tool(tooling.subagents))
        ) match {
        case Some(own) => own
        case None =>
          tooling.hosted.find(_.name == entry.name) match {
            case Some(hosted) => hosted
            case None =>
              Option
                .when(offer.advertised.contains(entry.name) || offer.reached.contains(entry.name))(
                  entry
                )
                .flatMap(Hosted.advertised)
                .getOrElse(Tool.gone(entry))
          }
      }
    }
    // The set's names are distinct (ToolSet.of), and so are these.
    Toolbox.of[C](chosen*).getOrElse(tooling.tools)
  }

  /** Whether an addressed turn from `origin` would read its root's answers: some service its
    * conversation links (its workspace's, [[workspaceOf]], or one it reaches,
    * [[grit.core.place.Reaches.of]]), whether or not an edge serves it now, is offered by
    * `tooling.recipe`'s addressed offering through a gate on a source `tooling.knowledge` has
    * covering its place. Under [[grit.core.recipe.Offering.All]], never.
    */
  def weighs[C^](tooling: TurnTooling[C]^, origin: Origin): Boolean = {
    val place = origin.place
    val linked = workspaceOf(origin, tooling.worksIn).flatMap(_.service).toVector ++
      Reaches.of(tooling.reaches, place)
    val covering = tooling.knowledge.at(place).supplied
    val offering = tooling.recipe.at(Rooted.Addressed).offering
    linked.exists(s => offering.gate(covering.getOrElse(s, Vector.empty)).nonEmpty)
  }

  /** Where a conversation from `origin` works: a TUI session's directory; a run of work's
    * repository ([[Origin.Work]]); else the service the first of `links` holding its place names
    * ([[WorksIn.of]]); else none.
    */
  def workspaceOf(origin: Origin, links: Vector[WorksIn]): Option[Place] = origin match {
    case Origin.Tui(dir, _) => Some(Place.of(dir))
    case Origin.Work(repository, _) => Some(repository.place)
    case other => WorksIn.of(links, other.place).map(_.place)
  }

  /** Each of `services` with the entries its live edge advertises that
    * [[Hosted.advertised]] offers, that are [[ToolSet.Entry.readOnly]] when `readOnly`, and
    * whose name neither `taken` nor an earlier service's has, and the Place fragments its edge
    * declared there. A service no live edge serves has none of either.
    */
  private def reachedFrom(
      hosting: TurnHosting,
      services: Vector[Service],
      taken: Set[ToolName],
      at: Classification,
      readOnly: Boolean
  )(using Tx^): Either[StoreError, Vector[(Service, ToolSet, Vector[FragmentId])]] =
    services
      .foldLeft[
        Either[StoreError, (Vector[(Service, ToolSet, Vector[FragmentId])], Set[ToolName])]
      ](
        Right((Vector.empty, taken))
      ) { (acc, service) =>
        for {
          done <- acc
          // A service the turn does not read from is as if no edge served it.
          advert <-
            if (Tx.readsFrom(service.place)) hosting.edges.serving(service.place)
            else Right(None)
          set <- advert.fold[Either[StoreError, ToolSet]](Right(ToolSet.Empty))(a =>
            hosting.toolSets.get(a.tools)
          )
          sends = Tx.sendsTo(service, at)
          entries = set.tools
            .filter(e => !done._2.contains(e.name) && (!readOnly || e.readOnly))
            .flatMap(_.offerable(sends, at))
            .filter(Hosted.advertised(_).nonEmpty)
          // A ToolSet's entries have distinct names, so a subset's do too.
          offered = ToolSet.of(entries).getOrElse(ToolSet.Empty)
        } yield (
          done._1 :+ (service, offered, advert.fold(Vector.empty[FragmentId])(_.instructions)),
          done._2 ++ entries.map(_.name)
        )
      }
      .map(_._1)
}
