package grit.turn

import java.time.Instant

import grit.act.phase.Gated as CallGate
import grit.act.phase.{Asking, Calling, Shaped, Shaping, SpawnEnv, Spawning}
import grit.core.act.{Allowance, Delegated, Extraction, Posed}
import grit.core.approval.Approval
import grit.core.context.{CarriedWindow, Window}
import grit.core.durable.StreamWriter
import grit.core.flow.{Extracted, Shape, Trusted}
import grit.core.id.{CallSlot, EntryId, EntrySeq, TurnRef, TurnSeq}
import grit.core.message.Message
import grit.core.model.{Pinned, StrictSchemas}
import grit.core.place.Place
import grit.core.provider.ModelRequest
import grit.core.store.{Entry, Jot, Keeps, Origin, Payload, Reads, StoreError, Tx}
import grit.core.tool.{Bound, Delegate, Outcome, Repairs, ToolSet, Toolbox}
import grit.core.visibility.{Integrity, Subject}

import TurnLoop.{Pending, Round}
import TurnBasis.Why
import TurnShown.{gateNotes, gatedOffer, loopShape, shown, stubsAt}

/** What a turn's rounds act through ([[TurnRound.Env]]), over `env` and `tooling`: its model
  * told through `heard`, offered the tools its offer chose of `tooling`'s, their results kept
  * through its `jot`. What each round runs under is on the wire ([[TurnRound.Looping]]), so a
  * member finds the round's tools again from it, every time it is called.
  */
private[turn] final class Rounding[C^](
    heard: StreamWriter^,
    env: TurnEnv^,
    tooling: TurnTooling[C]^
) extends TurnRound.Env {

  def gate(at: TurnRound.Progress): Either[TurnFailure, Gated] =
    tools(at).flatMap { tools =>
      val l = at.looping
      // Each item hidden so far, as its round hid it: it stays so for the whole turn.
      val named = at.gates.values.flatMap(_.hidden.map((item, h) => item.ref -> h)).toMap
      val prior = Option.when(at.round.index != Round.First.index)(at.level)
      Rounding.gateOf(env, l.turn, l.seen, l.offer.root, tools.set, prior, named)(using l.routed)
    }

  def call(at: TurnRound.Progress): Either[TurnFailure, Message.Assistant] =
    for {
      offer <- offered(at)
      pins <- at.looping.routed.picked(env)
      tools <- Rounding.tools(tooling, offer, at.looping.asked)
      l = at.looping
      stubs = stubsAt(at.gates, at.round, tools.set, l.offer.hiding)
      reply <- Rounding.callShaped(
        heard,
        l.turn,
        l.seen,
        stubs,
        Rounding.shapeAs(at, tools, pins)
      )(using env, pins, offer)
    } yield reply

  def record(at: TurnRound.Progress, reply: Message.Assistant, calls: Vector[Pending])(using
      Tx^
  ): Either[TurnFailure, TurnRound.Kept] =
    for {
      offer <- env.hosting.offered(at.looping.offer)
      pins <- at.looping.routed.pickedIn(env.records.profiles)
      tools <- Rounding.tools(tooling, offer, at.looping.asked)
      l = at.looping
      kinds = {
        val bind = binding(at, tools, pins)
        calls.map(p =>
          TurnTools.Kind.of(bind.bound(p, Extract.Unasked), tool => offer.placeOf(tool))
        )
      }
      (stubs, shape) <- Rounding.sent(tooling, at, offer, pins)
      place <- TurnShown.placeOf(env.hosting.conversations, l.turn).left.map(TurnFailure.ofStore)
      kept <- Rounding.recordCall(
        offer,
        place,
        env.records,
        l.turn,
        l.seen,
        stubs,
        at.round,
        reply,
        pins.turn,
        shape,
        Some(at.level),
        env.clock.now()
      )
    } yield TurnRound.Kept(kept, kinds)

  def hosted(
      at: TurnRound.Progress,
      slot: TurnTools.Slot,
      pending: Pending
  ): Either[TurnFailure, Bound.Hosted] =
    rebinding(at).flatMap(_.rebind(slot, pending, Extract.Unasked) {
      case Right(hosted: Bound.Hosted) => Some(hosted)
      case _ => None
    })

  def asked(call: TurnRound.Call): Either[TurnFailure, CallGate.Ask] = {
    val gates = call.at.looping.gates
    rebinding(call.at).flatMap(_.rebind(call.slot, call.pending, Extract.Unasked) {
      case Right(gated: Bound.Gated) => asking(Calling.gate(gates, gated))
      case Right(hosted: Bound.Hosted) => asking(Calling.gate(gates, hosted))
      case _ => None
    })
  }

  private def asking(gated: CallGate): Option[CallGate.Ask] = gated match {
    case ask: CallGate.Ask => Some(ask)
    case CallGate.Free | CallGate.Refused(_) => None
  }

  // A call refused, or one that does not bind, is answered at the turn's level: grit's text
  // and what the call sent.
  def settle(
      call: TurnRound.Call,
      raise: Extraction.Raising^
  ): Either[TurnFailure, TurnTools.Settled] = {
    val (slot, id, level) = (call.slot, call.id, call.at.level)
    rebinding(call.at).flatMap(b =>
      b.rebind(slot, call.pending, b.extracting(raise)) {
        case Left(outcome) =>
          Some(
            settling.answer(
              slot,
              id,
              call.pending.call.name,
              outcome,
              TurnTools.Answered.Grit(level),
              now()
            )
          )
        case Right(free: Bound.Free) => Some(settling.run(slot, id, free, level, now()))
        case Right(keeping: Bound.Keeping) =>
          Some(b.keepFrom(slot, id, keeping, level))
        case _ => None
      }.flatten
    )
  }

  def decide(call: TurnRound.Call, approval: Approval): Either[TurnFailure, TurnTools.Settled] =
    rebinding(call.at).flatMap(_.rebind(call.slot, call.pending, Extract.Unasked) {
      case Right(gated: Bound.Gated) =>
        Some(settling.decide(call.slot, call.id, gated, approval, call.at.level, now()))
      case _ => None
    }.flatten)

  def spawning: SpawnEnv^{this} =
    SpawnEnv(
      env.spawns,
      tooling.subagents.declared,
      env.hosting.conversations,
      tooling.subagents.hosts,
      env.hosting.requests
    )

  // Answered from what the round recorded, never the call bound again: a type the deployment
  // drops while the parent waits leaves the child's spend and reply to be kept, not a failure.
  def delegated(
      asked: TurnRound.Delegation,
      came: Delegated
  ): Either[TurnFailure, TurnTools.Settled] = {
    val call = asked.call
    val outcome = asked.asked match {
      case Delegate.Start(agent, _) => Delegated.said(agent, Spawning.named(call.slot.call), came)
      case Delegate.SendBack(run, _) => Delegated.continued(run, came)
    }
    settling.answer(
      call.slot,
      call.id,
      TurnDelegate.shown(asked.asked),
      outcome,
      TurnTools.Answered.Grit(TurnDelegate.believed(came, call.at.level)),
      now()
    )
  }

  def settling: TurnTools.Settling^{this} =
    new TurnTools.Settling(
      tooling.jot,
      env.records.entries,
      env.records.sessions,
      env.hosting.conversations,
      env.hosting.askers
    )

  def now(): Instant = env.clock.now()

  def hosting: TurnHosting = env.hosting

  private def tools(at: TurnRound.Progress): Either[TurnFailure, Toolbox[C]] =
    offered(at).flatMap(Rounding.tools(tooling, _, at.looping.asked))

  // What round `at`'s offer names (TurnOffer.load says why a member may read it each time it
  // runs, unrecorded). Read as public, not bounded as the turn was routed: the rows are the
  // turn's own offer, kept by content id, and a clearance risen since must fail what the
  // turn reads of the store, not the offer it was already made.
  // Tool sets and prompt fragments are configuration, carrying no label, as profiles are.
  private def offered(at: TurnRound.Progress): Either[TurnFailure, TurnOffer] =
    env.db
      .read(Subject.Public)(
        TurnOffer.load(env.hosting.toolSets, env.hosting.prompts, at.looping.offer)
      )
      .left
      .map(TurnFailure.ofStore)

  // What round `at.round`'s calls bind against again inside a step's body, once per body.
  private def rebinding(at: TurnRound.Progress): Either[TurnFailure, Binding^{this}] =
    for {
      tools <- tools(at)
      pins <- at.looping.routed.picked(env)
    } yield binding(at, tools, pins)

  // What round `at.round`'s calls bind against, offered `tools` under `pins`, a tool that
  // reads the store reading as the turn's route bound it.
  private def binding(
      at: TurnRound.Progress,
      tools: Toolbox[C],
      pins: Turn.Picked
  ): Binding^{this} = {
    val turn = Subject.Turn(at.looping.turn)
    val routed = at.looping.routed
    new Binding(at, tools, pins, routed.reads(env.db).as(turn), routed.keeps(tooling.jot).as(turn))
  }

  // A round's calls read against what round `at.round` offers: `tools`, after read_hidden and
  // extract over the items the round's gate hid when the round offers them (their names are
  // free: offered checked them), stamped at the turn's level, repaired as `pins`' turn pin
  // says, a tool that reads the store reading through `reads`. An ungated turn's stays at
  // Authority, so its calls bind to any tool whose requirement names no compartment, as every
  // turn's did before calls were stamped.
  private final class Binding(
      at: TurnRound.Progress,
      tools: Toolbox[C],
      pins: Turn.Picked,
      reads: Reads^,
      keeps: Keeps^
  ) {

    /** `keeping`, the call at `slot` named `id`, run and settled through this round's keeps. */
    def keepFrom(
        slot: TurnTools.Slot,
        id: grit.core.id.ToolCallId,
        keeping: Bound.Keeping^,
        level: Integrity
    ): Either[TurnFailure, TurnTools.Settled] =
      settling.keepFrom(slot, id, keeping, keeps, level, now())

    // `pending`, the call at `slot`, bound again, taken as `as` takes it. Its kind was
    // recorded with its round, in this run or one before it; a binding `as` does not take
    // means the call's tools changed between those runs, which a redeploy can do, since what
    // a call binds to is the deployment's, not the history's.
    // A call that hands its task to a run is never bound again: its round recorded its run's
    // type and task, and what that run came to is answered from them (delegated).
    def rebind[A, X^](slot: TurnTools.Slot, pending: Pending, answer: Extract.Answer^{X})(
        as: Either[
          Outcome,
          (Bound.Runs | Bound.Hosted | Bound.Keeping)^{C, env, tooling, reads, X}
        ] ->{Rounding.this} Option[A]
    ): Either[TurnFailure, A] = {
      val taken = bound[X](pending, answer) match {
        case Left(outcome) => as(Left(outcome))
        case Right(runs: Bound.Runs) => as(Right(runs))
        case Right(hosted: Bound.Hosted) => as(Right(hosted))
        case Right(keeping: Bound.Keeping) => as(Right(keeping))
        case Right(_: Bound.Delegating) => None
      }
      taken.toRight(
        TurnFailure.ToolsChanged(
          s"the call at round ${slot.round.index}, index ${slot.index}, binds otherwise than " +
            "its round recorded: its tools changed between runs"
        )
      )
    }

    // `pending` bound to the round's tools, extract's questions put to `answer`. Under closed
    // gates (a spawned child's: TurnRound.Looping.gates) a call whose tool asks a person first
    // binds to its refusal (Calling.gate), so the round records it refused and its own step
    // answers it at once: this is the one place a call is refused for its gates.
    def bound[X^](
        pending: Pending,
        answer: Extract.Answer^{X}
    ): Either[
      Outcome,
      (Bound.Runs | Bound.Hosted | Bound.Keeping | Bound.Delegating)^{C, env, tooling, reads, X}
    ] =
      read[X](pending, answer) match {
        // Unreachable today: closed gates are a child's, whose own toolbox is Toolbox.Empty
        // (TurnTooling.at), so only its hosted tools can ask. Kept so a local tool that asks
        // fails closed should a child ever be given one.
        case Right(asks: Bound.Gated) => gated(asks).toLeft(asks)
        case Right(asks: Bound.Hosted) => gated(asks).toLeft(asks)
        case other => other
      }

    // What closed gates answer `asks` with; `None` when its gates let it be asked or sent.
    private def gated(asks: (Bound.Gated | Bound.Hosted)^): Option[Outcome] =
      Calling.gate(at.looping.gates, asks) match {
        case CallGate.Refused(outcome) => Some(outcome)
        case CallGate.Free | CallGate.Ask(_, _) => None
      }

    // `pending` read against the round's tools, its gates not yet applied.
    private def read[X^](
        pending: Pending,
        answer: Extract.Answer^{X}
    ): Either[
      Outcome,
      (Bound.Runs | Bound.Hosted | Bound.Keeping | Bound.Delegating)^{C, env, tooling, reads, X}
    ] = {
      // Read from the offer as recorded, never from the type as declared now.
      val hiding = at.looping.offer.hiding
      val box: Toolbox[caps.CapSet^{C, env, X}] =
        if (!tools.set.mayGate || !hiding.asks) tools
        else {
          val g = at.gates.get(at.round.index)
          val text = Rounding.itemText(env, at.looping.turn, at.looping.seen)(using pins)
          val hidden =
            if (hiding.reads)
              Toolbox.of[caps.CapSet^{env, X}](ReadHidden.tool(g, text), Extract.tool(g, answer))
            else Toolbox.of[caps.CapSet^{env, X}](Extract.tool(g, answer))
          hidden
            .flatMap(hidden => Toolbox.joined[caps.CapSet^{C, env, X}](hidden, tools))
            .getOrElse(tools)
        }
      val settings = pins.turn.settings
      TurnTools.read(box, pending, Repairs(settings.names, settings.repairs), reads, at.level)
    }

    // Extract's answers for a call this round settles, made through `raise`.
    def extracting(raise: Extraction.Raising^): Extract.Answer^{env, tooling, raise} = {
      val l = at.looping
      val level = Extract.level(at.gates.get(at.round.index))
      Rounding.extraction(env, tooling.jot, l.turn, l.seen, raise, level)(using pins)
    }
  }
}

private[turn] object Rounding {

  /** Why a spawn-rooted run's round is refused when its first turn's spend cap cannot be read. */
  val CapUnread: String = "a spawn-rooted run's spend cap could not be read from its first turn"

  /** What round `at.round`'s request, offered as `offer` under `pins`, was sent: the stub of
    * each item its gate hid, by the item's ref, and how it is shaped from the plain request.
    * Fails as [[TurnRound.Env.record]] does.
    */
  def sent[C^](
      tooling: TurnTooling[C]^,
      at: TurnRound.Progress,
      offer: TurnOffer,
      pins: Turn.Picked
  ): Either[TurnFailure, (Map[ItemRef, String], ModelRequest -> ModelRequest)] =
    tools(tooling, offer, at.looping.asked).map(tools =>
      (
        stubsAt(at.gates, at.round, tools.set, at.looping.offer.hiding),
        shapeAs(at, tools, pins)
      )
    )

  /** The tools a round offered as `offer` offers: `tooling`'s, as `offer` chose them, after
    * `topic` when its model is asked about `asked` ([[TurnShown.offered]]).
    */
  private def tools[C^](
      tooling: TurnTooling[C]^,
      offer: TurnOffer,
      asked: Option[TurnAgenda.Classification]
  ): Either[TurnFailure, Toolbox[C]] =
    TurnShown.offered(TurnOffer.toolbox(tooling, offer), asked, offer.root)

  /** Round `at.round`'s request from the plain one, offering `tools` as every call of its turn
    * does ([[TurnLoop.offered]]), their schemas strict when `pins`' turn pair is known to
    * enforce them, and told and guided as that pair is.
    */
  private def shapeAs[C^](
      at: TurnRound.Progress,
      tools: Toolbox[C],
      pins: Turn.Picked
  ): ModelRequest -> ModelRequest = {
    val settings = pins.turn.settings
    val strict = settings.strict == StrictSchemas.Enforced
    val handoff = at.looping.offer.handoff
    loopShape(
      at.looping.asked,
      TurnLoop.offered(
        handoff,
        gatedOffer(tools.set, at.looping.offer.hiding, tools.schemas(strict), strict),
        strict
      ),
      settings.afterResult,
      settings.guidance,
      gateNotes(at.gates, at.round, tools.set, at.looping.offer.hiding) ++ TurnLoop.notes(
        at.budget,
        handoff,
        at.round
      ) ++
        TurnLoop.readingNote(at.looping.budget, handoff, tools.set, at.replies, at.round)
    )
  }

  /** The `gate:n` step: what a request for `turn` over `window` shows, read through `env`'s
    * `db` as `pins` bound it ([[TurnShown.shown]]), each item as its row is believed
    * ([[TurnShown.itemsOf]]), decided by [[TurnGate.decide]] over `offered` from `prior`, else
    * from the turn's start, each item hidden so far kept as `named` recorded it, and each
    * answer of read_hidden read ([[ReadHidden.answers]]). The start is its root's
    * integrity, met with [[Integrity.Outside]] when `root` is a heard message grit was not
    * addressed in ([[TurnOffer.Root.Heard]], [[TurnOffer.Root.Named]]). A spawn-rooted run's
    * refusal in its place, once its spend cap refuses an ask or cannot be read ([[overCap]]).
    */
  private def gateOf(
      env: TurnEnv^,
      turn: TurnRef,
      seen: TurnShown.Seen,
      root: TurnOffer.Root,
      offered: ToolSet,
      prior: Option[Integrity],
      named: Map[ItemRef, Fate.Hidden]
  )(using pins: Turn.Bounded): Either[TurnFailure, Gated] =
    pins
      .reads(env.db)
      .read(Subject.Turn(turn))(for {
        showing <- shown(env.records, turn, seen)
        over <- overCap(env, turn, showing.mine)
      } yield (showing, over))
      .left
      .map(TurnFailure.ofStore)
      .flatMap { (showing, over) =>
        over.toLeft {
          val start = prior.getOrElse(startOf(showing.mine, root))
          TurnGate.decide(
            start,
            offered,
            TurnShown.itemsOf(showing),
            ReadHidden.answers(showing.mine),
            named
          )
        }
      }

  /** Why round `turn`'s ask is refused when its conversation is spawn-rooted ([[SpawnNote]]),
    * whatever its origin: [[TurnFailure.OverCap]] once what the conversation's recorded calls
    * cost no longer admits an ask under its note's cap ([[Asking.admits]]). [[TurnFailure.Store]]
    * saying [[CapUnread]] when no note is read and either the conversation is a spawned child's
    * ([[Origin.Spawned]]), or the turn reads none of its own entries (`mine`), so a note may be
    * hidden from it. `None` while the cap admits it, and for any other conversation.
    */
  private def overCap(env: TurnEnv^, turn: TurnRef, mine: Vector[Entry])(using
      Tx^
  ): Either[StoreError, Option[TurnFailure]] =
    for {
      found <- env.hosting.conversations.get(turn.conversationId)
      note <-
        if (turn.turnSeq == TurnSeq.First) Right(SpawnNote.of(mine))
        else SpawnNote.read(env.records.entries, turn.conversationId)
      over <- note match {
        case Some(Payload.Spawn(_, _, cap, _)) =>
          Asking
            .admits(
              Allowance.Capped(cap),
              turn.conversationId,
              env.moveRecords.spending,
              env.clock.now()
            )
            .map(admitted => Option.when(!admitted)(TurnFailure.OverCap(cap)))
        // A turn reads its own entries at its conversation's label, as every entry is kept: one
        // that reads none of them cannot tell whether a note begins its conversation.
        case None if mine.isEmpty || found.exists(_.origin.isInstanceOf[Origin.Spawned]) =>
          Right(Some(TurnFailure.Store(CapUnread)))
        case None => Right(None)
      }
    } yield over

  /** Where a turn's first gate starts, its own entries `mine`: its root's integrity, met with
    * [[Integrity.Outside]] when `root` is a heard message grit was not addressed in.
    */
  private def startOf(mine: Vector[Entry], root: TurnOffer.Root): Integrity = {
    val rooted =
      mine.minByOption(e => EntrySeq.value(e.seq)).fold(Integrity.Untrusted)(_.integrity)
    root match {
      case TurnOffer.Root.Heard | TurnOffer.Root.Named | TurnOffer.Root.Occasion =>
        rooted.meet(Integrity.Outside)
      case TurnOffer.Root.Addressed | TurnOffer.Root.ByName | TurnOffer.Root.Spawned(_) => rooted
    }
  }

  /** [[TurnSteps.Env.carried]], for `turn` offered as `recorded` from `tooling`'s tools, its
    * model asked about `asked`, read as `routed` bounds it: the conversation's newest window
    * record of an earlier turn whose chain is read whole and after which no period of the
    * conversation closed ([[Payload.Closed]]), when the request `turn` would send of
    * that window alone, offered as its calls are ([[TurnLoop.offered]]), goes to the pair
    * that turn's [[Payload.Prefix]] names and repeats it byte for byte
    * ([[TurnShown.prefixOf]]), and its first gate, decided over what it carries
    * ([[TurnGate.decide]], from [[startOf]]), hides none of it; else why not, the first of
    * those that fails, a hidden item named before a pair that differs, and that before a
    * prefix that differs.
    */
  def carried[C^](
      env: TurnEnv^,
      tooling: TurnTooling[C]^,
      turn: TurnRef,
      recorded: TurnOffer.Recorded,
      routed: Turn.Routed,
      asked: Option[TurnAgenda.Classification]
  ): Either[TurnFailure, TurnBasis] =
    for {
      pins <- routed.picked(env)
      offer <- env.db
        .read(Subject.Public)(TurnOffer.load(env.hosting.toolSets, env.hosting.prompts, recorded))
        .left
        .map(TurnFailure.ofStore)
      tools <- Rounding.tools(tooling, offer, asked)
      found <- pins
        .reads(env.db)
        .read(Subject.Turn(turn)) {
          for {
            all <- env.records.entries.list(turn.conversationId)
            earlier = all.filter(e => TurnSeq.value(e.turnSeq) < TurnSeq.value(turn.turnSeq))
            head = earlier
              .filter(_.payload match {
                case _: Payload.Window => true
                case _ => false
              })
              .maxByOption(e => EntrySeq.value(e.seq))
            chain <- head.fold[Either[StoreError, Vector[CarriedWindow.Record]]](
              Right(Vector.empty)
            )(h => CarriedWindow.chain(h.id)(env.records.entries.get))
            read <- (head, chain.lastOption) match {
              case (None, _) => Right(Left(Why.NoWindow))
              case (Some(h), None) =>
                Right(Left(h.payload match {
                  case w: Payload.Window if w.carry.isEmpty => Why.NoCarry
                  case _ => Why.Unchained
                }))
              case (Some(h), Some(_))
                  if earlier.exists(e =>
                    EntrySeq.value(e.seq) > EntrySeq.value(h.seq) && (e.payload match {
                      case _: Payload.Closed => true
                      case _ => false
                    })
                  ) =>
                Right(Left(Why.Boundary))
              case (Some(h), Some(last)) =>
                earlier.collectFirst {
                  case Entry(_, _, t, _, _, p: Payload.Prefix, _, _) if t == last.turn => p
                } match {
                  case None => Right(Left(Why.NoPrefix))
                  case Some(prefix) =>
                    for {
                      showing <- shown(
                        env.records,
                        turn,
                        TurnShown.Seen(Some(h.id), Window(Vector.empty))
                      )
                      place <- TurnShown.placeOf(env.hosting.conversations, turn)
                    } yield Right((h.id, showing, place, prefix))
                }
            }
          } yield read
        }
        .left
        .map(TurnFailure.ofStore)
    } yield found.fold(
      TurnBasis.Afresh(_),
      { (head, showing, place, prefix) =>
        val carrying = showing.copy(mine = Vector.empty)
        val first = TurnGate.decide(
          startOf(showing.mine, recorded.root),
          tools.set,
          TurnShown.itemsOf(showing),
          Map.empty,
          Map.empty
        )
        val held = TurnShown.itemsOf(carrying).map(_.ref).toSet
        val settings = pins.turn.settings
        val strict = settings.strict == StrictSchemas.Enforced
        val shape =
          loopShape(
            None,
            TurnLoop.offered(
              recorded.handoff,
              gatedOffer(tools.set, recorded.hiding, tools.schemas(strict), strict),
              strict
            ),
            settings.afterResult,
            settings.guidance,
            Vector.empty
          )
        TurnShown.requestOf(offer.system, carrying, turn, Map.empty, offer.zoned, place) match {
          case Left(_) => TurnBasis.Afresh(Why.Unrendered)
          case Right(unshaped) =>
            val r = unshaped.shaped(shape)
            // A carried item the first gate would hide rules the window out whatever its bytes,
            // so it is named before them.
            if (first.hidden.exists((item, _) => held.contains(item.ref)))
              TurnBasis.Afresh(Why.Hidden)
            else if (!prefix.pair.contains(pins.turn.assignment.ref))
              TurnBasis.Afresh(Why.PairDiffers)
            else if (
              TurnShown
                .prefixOf(r.copy(messages = r.messages.take(prefix.messages)))
                .copy(pair = prefix.pair) != prefix
            )
              TurnBasis.Afresh(Why.PrefixDiffers)
            else TurnBasis.Against(head)
        }
      }
    )

  /** What a request over `window` would show of `turn`'s `item` in full
    * ([[TurnShown.textOf]]), read through `env`'s `db` as `pins` bound it; why not: the store
    * unreadable, or the item no longer kept.
    */
  private def itemText(env: TurnEnv^, turn: TurnRef, seen: TurnShown.Seen)(using
      pins: Turn.Picked
  ): Item ->{env} Either[String, String] =
    item =>
      pins
        .reads(env.db)
        .read(Subject.Turn(turn))(shown(env.records, turn, seen))
        .left
        .map(_.described)
        .flatMap(TurnShown.textOf(_, item.ref).toRight("the item is no longer kept"))

  /** How extract puts a question of an item a request over `window` shows of `turn`
    * ([[Extract.Answer]]): to the summary's pin as `pins` cleared it, a quarantined JSON ask
    * ([[Extract.request]]) shown the item as the model would be shown it in full
    * ([[TurnShown.textOf]]), read through `env`'s `db` as `pins` bound it, and the question;
    * each of its model calls kept in the usage ledger through `jot` under [[Extract.costId]]
    * (one a rerun already kept is left as kept); its answer trusted through `raise` at `level`
    * ([[Extraction.Node]]). Why no answer: no summary pin cleared, the
    * item no longer kept, the store unreadable, the ask's provider failing or its reply not
    * reading after its repair.
    */
  private def extraction(
      env: TurnEnv^,
      jot: Jot^,
      turn: TurnRef,
      seen: TurnShown.Seen,
      raise: Extraction.Raising^,
      level: Integrity
  )(using
      pins: Turn.Picked
  ): (Item, String, Shape, CallSlot) ->{env, jot, raise} Either[String, Trusted[
    Option[Extracted]
  ]] =
    (item, question, shape, slot) =>
      for {
        pin <- pins.summary.left.map(_ => "no summary model is cleared for this turn")
        text <- itemText(env, turn, seen)(item)
        request <- Extract.request(text, question, shape, pin.settings.strict)
        typed <- Extraction.reply(shape)
        shaped = Shaping.shaped(
          env.models.provider(pin),
          request,
          Posed.ReplyTool,
          typed,
          pin.settings.names,
          pin.settings.repairs,
          Posed.Json.Repairs,
          env.clock
        )
        calls = shaped match {
          case Shaped.Read(_, _, calls) => calls
          case Shaped.Unread(_, calls) => calls
          case Shaped.Failed(_, calls) => calls
        }
        _ <- calls.zipWithIndex.foldLeft[Either[String, Unit]](Right(())) { case (acc, (c, k)) =>
          acc.flatMap { _ =>
            val (ledger, estimate) =
              (env.records.ledger, env.records.estimator.withSettings(pin.settings).request(c.sent))
            jot.write(Subject.Turn(turn))(
              ledger.record(
                Extract.costId(slot, k),
                turn,
                turn.workflowId,
                c.answer.model,
                c.answer.upstream,
                Some(pin.grade),
                c.answer.usage,
                estimate
              )
            ) match {
              case Right(()) | Left(StoreError.DuplicateId(_)) => Right(())
              case Left(error) => Left(error.described)
            }
          }
        }
        answer <- shaped match {
          case Shaped.Read(_, value, _) => Right(value)
          case Shaped.Unread(why, _) => Left(why)
          case Shaped.Failed(why, _) => Left(why)
        }
      } yield raise((answer = answer, level = level))

  /** The `ask:n:record` step: `reply`, the reply to `round` that called tools, kept as
    * [[TurnTools.callId]] dated `at` after everything in the conversation, believed as
    * [[TurnRound.believedAt]] says of `believed`, and what it cost in the ledger at `pin`'s
    * grade beside the estimate of its request at `pin`'s settings
    * ([[grit.core.provider.TokenEstimator.withSettings]]), rebuilt by `shape` from the same
    * window and entries under
    * `offer`'s system prompt, its message dated as `offer` and `place` say
    * ([[TurnShown.requestOf]]), each item `stubs` names shown as its stub.
    */
  private def recordCall(
      offer: TurnOffer,
      place: Place,
      records: TurnRecords,
      turn: TurnRef,
      seen: TurnShown.Seen,
      stubs: Map[ItemRef, String],
      round: Round,
      reply: Message.Assistant,
      pin: Pinned,
      shape: ModelRequest -> ModelRequest,
      believed: Option[Integrity],
      at: Instant
  )(using Tx^): Either[TurnFailure, EntryId] = {
    val TurnRecords(entries, ledger, estimator, _, _, _, _, _) = records
    val id = TurnTools.callId(turn, round)
    for {
      next <- entries.lockNext(turn.conversationId).left.map(TurnFailure.ofStore)
      level <- TurnRound.believedAt(entries, turn, believed)
      showing <- shown(records, turn, seen).left.map(TurnFailure.ofStore)
      sent <- TurnShown
        .requestOf(offer.system, showing, turn, stubs, offer.zoned, place)
        .map(_.shaped(shape))
      _ <- entries
        .insert(
          Entry(
            id,
            turn.conversationId,
            turn.turnSeq,
            None,
            next.seq,
            Payload.Exchange(reply),
            at,
            level
          )
        )
        .left
        .map(TurnFailure.ofStore)
      _ <- Asking
        .spent(
          ledger,
          id,
          turn,
          reply,
          Some(pin.grade),
          estimator.withSettings(pin.settings).request(sent)
        )
        .left
        .map(TurnFailure.ofStore)
    } yield id
  }

  /** The request built from `turn`'s `window`, each item `stubs` names shown as its stub, and
    * shaped by `shape`, sent to the provider, whose reply is told to edges as it arrives, asked
    * as [[Asking.reply]] says: each try a fresh attempt on the stream
    * ([[TurnStream.hearing]]), so a rerun's chunks follow a crashed run's; its failure fails
    * the call.
    */
  private def callShaped(
      heard: StreamWriter^,
      turn: TurnRef,
      seen: TurnShown.Seen,
      stubs: Map[ItemRef, String],
      shape: ModelRequest -> ModelRequest
  )(using
      env: TurnEnv^,
      pins: Turn.Picked,
      offer: TurnOffer
  ): Either[TurnFailure, Message.Assistant] =
    TurnShown.request(env, offer.system, turn, seen, stubs, offer.zoned).flatMap { req =>
      val hearing = TurnStream.hearing(heard, env.fresh, env.clock)
      Asking
        .reply(env.models.provider(pins.turn), req.shaped(shape), hearing, env.clock)
        .left
        .map(TurnFailure.Model(_))
    }
}
