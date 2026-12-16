package grit.act.phase

import scala.concurrent.duration.*

import grit.core.act.{Acting, Delegated, Delegation}
import grit.core.agent.{BranchState, Subagent, Subagents, WorkBrief}
import grit.core.durable.{Flow, Journaled, Step, StepName}
import grit.core.edge.{BranchRequest, EdgeSpawns, ToolRequests}
import grit.core.flow.Mint
import grit.core.id.{AgentType, CallSlot, ConversationId, Sha256, TurnRef, TurnSeq}
import grit.core.identity.Account
import grit.core.inbox.{InboxError, NextTurn, SpawnInbox, SpawnReply, TurnEnding}
import grit.core.json.Fields
import grit.core.message.{Cost, SpendCap}
import grit.core.place.{Place, Repository, WorkName}
import grit.core.store.{ConversationStore, Origin, PayloadJson, Tx, WentOn}
import grit.core.visibility.{Classification, Integrity, Label}
import grit.std.either.Proven

/** What a spawn's steps act through: `spawns`, where its child is recorded, started, ended and
  * read; `subagents`, the types a request may name; `conversations`, where its parent's origin
  * and its child's room are read; `hosts`, the repositories this process's edges serve a coding
  * child in; `requests`, where a coding child's branch is read once it ends ([[BranchRequest]]).
  */
final case class SpawnEnv(
    spawns: SpawnInbox^,
    subagents: Subagents,
    conversations: ConversationStore,
    hosts: Set[Repository],
    requests: ToolRequests
)

/** What a spawn's steps are recorded as. */
final case class SpawnSteps[I](
    narrow: StepName[I],
    spawn: StepName[I],
    await: StepName[I],
    ended: StepName[I],
    read: StepName[I]
)

/** The steps a call that sends findings back to a run ([[Spawning.sendBack]]) is recorded by. */
final case class SendBackSteps[I](
    narrow: StepName[I],
    next: StepName[I],
    await: StepName[I],
    read: StepName[I]
)

/** The steps that make a child turn and wait for its reply, over the [[SpawnInbox]] a run hands
  * them, which the turn and a rehearsal share. Their records are in this object's forms alone:
  * no caller has a failure form of its own to record, as [[Calling]]'s have.
  */
object Spawning {

  /** How long each wait for a child's ring lasts before its end is read: 5 min. */
  val Every: FiniteDuration = 5.minutes

  /** How long a parent waits for its child in all: 30 min, six of [[Every]]. */
  val Within: FiniteDuration = 30.minutes

  /** The most children one turn spawns: 2. */
  val PerTurn: Int = 2

  private val Rungs: Int = (Within / Every).toInt

  /** A child of type `agent`, asked for at `call` by the parent acting as `parent`, briefed with
    * `brief`, believed at `briefed`, and read within `bound`. Its type
    * and its parent's conversation are read in the parent's transaction ([[spawn]]), never
    * taken from the request.
    */
  final case class Request private (
      call: CallSlot,
      parent: Acting,
      agent: AgentType,
      brief: String,
      briefed: Integrity,
      bound: Option[Label]
  ) extends caps.Pure

  object Request {

    /** The request, or `None` when `call` is not of `parent`'s turn. */
    def of(
        call: CallSlot,
        parent: Acting,
        agent: AgentType,
        brief: String,
        briefed: Integrity,
        bound: Option[Label]
    ): Option[Request] =
      Option.when(call.turn == parent.turn)(
        new Request(call, parent, agent, brief, briefed, bound)
      )
  }

  /** Findings sent back to the run `name` of this conversation, asked for at `call` by the parent
    * acting as `parent`, believed at `briefed`, and read within `bound`.
    */
  final case class SentBack private (
      call: CallSlot,
      parent: Acting,
      name: WorkName,
      findings: WentOn.Findings,
      briefed: Integrity,
      bound: Option[Label]
  ) extends caps.Pure

  object SentBack {

    /** The ask, or `None` when `call` is not of `parent`'s turn. */
    def of(
        call: CallSlot,
        parent: Acting,
        name: WorkName,
        findings: WentOn.Findings,
        briefed: Integrity,
        bound: Option[Label]
    ): Option[SentBack] =
      Option.when(call.turn == parent.turn)(
        new SentBack(call, parent, name, findings, briefed, bound)
      )
  }

  /** `asked`'s child, made in its parent's room (a coding type's, its repository) and waited for.
    * In the parent's transaction, its type is read from the env's `subagents` and its parent's
    * origin from its own conversation (`Unspawned` when either is not there), and it is refused
    * `Direct` when that room is a direct message's, then `OverLimit`, or as
    * [[Delegation.narrowed]] refuses it, at what the parent's model has read (the transaction's
    * floor joined with `bound`), its spend counting the caps its earlier children were granted;
    * the room and the type's cap read there are the ones the later steps use, however the
    * deployment changes after. It is made and started once however often it is rerun; its end
    * taken from its ring ([[SpawnInbox.returned]]), else read after each [[Every]] that passes
    * without one, up to [[Within]]; its reply and spend read in the parent's transaction. At most
    * 21 steps. In a rehearsal, whose waits return at once and whose children run only after it
    * returns, `Unanswered`. [[PerTurn]] and the cap hold only when one turn's spawns run one
    * after another, not when two run at once. A run is given at most [[SpawnInbox.Turns]] turns,
    * so a parent turn's children have at most `Turns - 1` next turns each.
    */
  def spawn[I](steps: SpawnSteps[I], asked: I -> Request): Flow[SpawnEnv, I, Nothing, Delegated] = {
    val narrow =
      Step.transact[SpawnEnv, I, Narrowing](steps.narrow, i => asked(i).parent.subject)(env =>
        i => narrowing(env, asked(i))
      )
    // The cap is counted in this step and the child made in it, so a second spawn that runs at
    // the same time counts the child this one is about to make ([[PerTurn]], and the spend cap).
    val made = Step[SpawnEnv, Narrowed[I], Made](steps.spawn.on(_.in))(env =>
      n => making(env.spawns, asked(n.in), n)
    )
    val ended = endedOf[Child[I]](steps.ended.on(_.in), _.child)
    val unrung: Flow[SpawnEnv, Child[I], Ended[I], Child[I]] =
      Flow.decide(ended) {
        case (c, Right(Some(ending))) => Left(Ended(c.in, c.child, c.cap, ending))
        case (c, _) => Right(c)
      }
    // A ring carries the child's ending, sent from inside its workflow before that workflow's
    // status says it ended, so `ended` is read only when the wait timed out or its message is
    // no ending.
    val rung: Flow[SpawnEnv, Child[I], Ended[I], Child[I]] =
      Flow
        .recv[Child[I]](steps.await.on(_.in), c => SpawnInbox.topic(c.child), _ => Every)
        .keeping
        .andThen(
          Flow.branch((at: (Child[I], Option[String])) =>
            at._2
              .flatMap(TurnEnding.read)
              .map(Ended(at._1.in, at._1.child, at._1.cap, _))
              .toLeft(at._1)
          )(Flow.fromEither[Ended[I], Ended[I], Child[I]](Left(_)), unrung)
        )
    val waited: Flow[SpawnEnv, Child[I], Ended[I], Delegated] =
      (1 until Rungs)
        .foldLeft(rung)((f, _) => f.andThen(rung))
        .map(c => Delegated.Unanswered(c.child))
    val answered = answer[I](steps.read, asked(_).parent, asked(_).bound)
    val whole: Flow[SpawnEnv, I, Delegated, Delegated] =
      Flow
        .decide(narrow) {
          case (i, Narrowing.Go(at, within, cap)) => Right(Narrowed(i, at, within, cap))
          case (_, Narrowing.Refused(why)) => Left(Delegated.Refused(why))
          case (_, Narrowing.OverLimit(most)) => Left(Delegated.OverLimit(most))
          case (_, Narrowing.Failed(why)) => Left(Delegated.Unspawned(why))
        }
        .andThen(Flow.decide(made) {
          case (n, Made.Child(child)) => Right(Child(n.in, child, n.cap))
          case (_, Made.Above(why)) => Left(Delegated.Refused(why))
          case (_, Made.OverDailyCap(_)) => Left(Delegated.OverDailyCap)
          case (_, Made.Unmade(why)) => Left(Delegated.Unspawned(why))
        })
        .andThen(Flow.attempt(waited))
        .andThen(Flow.either(answered, Flow.pass[Delegated]))
    Flow.attempt(whole).map(_.merge)
  }

  /** `asked`'s findings sent back to the run it names, one a turn of this conversation spawned,
    * that run's next turn begun and waited for. `Unspawned` when no turn of this conversation
    * spawned one of that name, or in a rehearsal; `Unanswered` for a run still working, and for
    * one whose wait lapses; `OverLimit` for one that has had its turns; `Failed` when its ring's
    * word names no ending.
    */
  def sendBack[I](
      steps: SendBackSteps[I],
      asked: I -> SentBack
  ): Flow[SpawnEnv, I, Nothing, Delegated] = {
    val narrow = Step.transact[SpawnEnv, I, Label](steps.narrow, i => asked(i).parent.subject)(_ =>
      i => readAt(asked(i).bound)
    )
    val next = Step[SpawnEnv, Classified[I], Nexted](steps.next.on(_.in))(env =>
      c => nexting(env.spawns, env.subagents, asked(c.in), c.at)
    )
    val waited: Flow[SpawnEnv, Child[I], Delegated, Ended[I]] =
      Flow.mayEnd(
        Flow
          .pass[Child[I]]
          .map(c => Waiting(c, Rungs))
          .andThen(
            Flow.loop[SpawnEnv, Waiting[I], Nothing, Either[Delegated, Ended[I]]](
              Flow
                .recv[Waiting[I]](
                  steps.await.on(w => w.child.in),
                  w => SpawnInbox.topic(w.child.child),
                  _ => Every
                )
                .keeping
                .decided { (_, at) =>
                  at match {
                    case (w, None) =>
                      if (w.rungs > 1) Right(Left(Waiting(w.child, w.rungs - 1)))
                      else Right(Right(Left(Delegated.Unanswered(w.child.child))))
                    case (w, Some(word)) =>
                      TurnEnding.read(word) match {
                        case Some(ending) =>
                          Right(
                            Right(Right(Ended(w.child.in, w.child.child, w.child.cap, ending)))
                          )
                        case None =>
                          Right(
                            Right(Left(Delegated.Failed(w.child.child, None)))
                          )
                      }
                  }
                }
            )
          )
      )
    val read = Step.transact[SpawnEnv, Ended[I], Read](
      steps.read.on(_.in),
      e => asked(e.in).parent.subject
    )(env => e => reading(env, asked(e.in).bound, e.child))
    val answered: Flow[SpawnEnv, Ended[I], Delegated, Delegated] =
      Flow.decide(read)((e, r) => Right(came(e, r)))
    val whole: Flow[SpawnEnv, I, Delegated, Delegated] =
      Flow
        .decide(narrow)((i, at) => Right(Classified(i, at)))
        .andThen(Flow.decide(next) {
          case (c, Nexted.Started(child, cap)) => Right(Child(c.in, child, cap))
          case (_, Nexted.Refused(why)) => Left(Delegated.Refused(why))
          case (_, Nexted.Unspawned(why)) => Left(Delegated.Unspawned(why))
          case (_, Nexted.Running(at)) => Left(Delegated.Unanswered(at))
          case (_, Nexted.Spent(turns)) => Left(Delegated.OverLimit(turns))
        })
        .andThen(waited)
        .andThen(answered)
    Flow.attempt(whole).map(_.merge)
  }

  /** Why a review answers that no run was found: the same words a status does
    * ([[EdgeSpawns.NoRun]]), so they never say who holds a run.
    */
  private val NoRun: String = EdgeSpawns.NoRun

  /** What the parent's model has read in this transaction, routed for `bound`. */
  private def readAt(bound: Option[Label])(using Tx^): Label =
    bound.fold(Tx.classification.label)(Tx.locked(_).label)

  /** `r`'s run's next turn begun, as `child` and its `cap`, or why not, as
    * [[SpawnInbox.sentBack]] answered, refused above `at`; each read in the inbox's own
    * transaction.
    */
  private def nexting(inbox: SpawnInbox^, subagents: Subagents, r: SentBack, at: Label): Nexted = {
    val believed = Delegation.believed(r.parent, r.briefed)
    inbox.child(r.parent.turn.conversationId, r.name) match {
      case Left(e) => Nexted.Unspawned(InboxError.told(e))
      case Right(None) => Nexted.Unspawned(NoRun)
      case Right(Some(child)) =>
        subagents(child.agent) match {
          case None => Nexted.Unspawned(undeclared(child.agent))
          case Some(as) =>
            Delegation.below(as, believed) match {
              case Left(why) => Nexted.Refused(why)
              case Right(()) =>
                // This conversation spawned it, which authorises the review; its spawn note's
                // writer keeps `sentBack`'s own check of who asks true.
                inbox.sentBack(
                  child.turn,
                  r.findings,
                  child.by,
                  believed,
                  at,
                  Some(r.parent.turn)
                ) match {
                  case Right(NextTurn.Started(turn)) => Nexted.Started(turn, child.cap)
                  case Right(NextTurn.Running) => Nexted.Running(child.turn)
                  case Right(NextTurn.Spent(turns)) => Nexted.Spent(turns)
                  case Left(InboxError.Above(why)) => Nexted.Refused(why)
                  case Left(e) => Nexted.Unspawned(InboxError.told(e))
                }
            }
        }
    }
  }

  /** The room a child of `as` is made in: its repository, or its parent's room, as `origin` says. */
  private def roomOf(as: Subagent, origin: Origin): Place = as.tools match {
    case Subagent.Tools.Coding(_, repository, _) => repository.place
    case Subagent.Tools.Services(_) => origin.room
  }

  /** Why a spawn is not made when its parent's conversation is gone. */
  private val Gone = "its parent's conversation is gone"

  /** Why a spawn is not made when its type is not among the env's subagents. */
  private def undeclared(agent: AgentType): String =
    s"no subagent of the type ${AgentType.value(agent)} is declared"

  /** A run of work's newest turn `child`, capped at `cap`, read as `reader` reads it. */
  final case class Stand(child: TurnRef, cap: SpendCap, reader: Acting) extends caps.Pure

  /** How `asked`'s run stands now, never waited for: its newest turn's ending, then, once ended,
    * its reply, spend and branch, read in one transaction for its reader and recorded under
    * `ended` and `read`; `Unanswered` while it runs.
    */
  def stands[I](
      ended: StepName[I],
      read: StepName[I],
      asked: I -> Stand
  ): Flow[SpawnEnv, I, Nothing, Delegated] = {
    val reached: Flow[SpawnEnv, I, Delegated, Ended[I]] =
      Flow.decide(endedOf[I](ended, asked(_).child)) {
        case (i, Right(Some(ending))) => Right(Ended(i, asked(i).child, asked(i).cap, ending))
        case (i, Right(None)) => Left(Delegated.Unanswered(asked(i).child))
        case (i, Left(_)) =>
          Left(Delegated.Failed(asked(i).child, None))
      }
    Flow.attempt(reached.andThen(answer[I](read, asked(_).reader, _ => None))).map(_.merge)
  }

  /** The step reading how `child` ended, from its workflow alone. */
  private def endedOf[J](
      name: StepName[J],
      child: J -> TurnRef
  ): Step[SpawnEnv, J, Either[String, Option[TurnEnding]]] =
    Step[SpawnEnv, J, Either[String, Option[TurnEnding]]](name)(env =>
      j => env.spawns.ended(child(j)).left.map(e => InboxError.told(e))
    )

  /** An ended child's reply, spend and branch, read in one transaction for `reader` within
    * `bound`, recorded under `name`; and what they come to.
    */
  private def answer[I](
      name: StepName[I],
      reader: I -> Acting,
      bound: I -> Option[Label]
  ): Flow[SpawnEnv, Ended[I], Nothing, Delegated] =
    Flow.decide(
      Step.transact[SpawnEnv, Ended[I], Read](name.on(_.in), e => reader(e.in).subject)(env =>
        e => reading(env, bound(e.in), e.child)
      )
    )((e, r) => Right(came(e, r)))

  /** `asked` begun as grit's own through `env`'s inbox, believed at `believed`, started from
    * what is classified `from` ([[SpawnInbox.started]]), recorded under `digest`.
    */
  private[act] def begin(
      env: SpawnEnv^,
      digest: String,
      believed: Integrity,
      asked: WorkBrief,
      from: Classification
  ): Begun =
    Begun(
      digest,
      SpawnInbox
        .runOf(env.subagents, env.hosts, believed, asked)
        .flatMap(SpawnInbox.started(env.spawns, _, Account.Grit, from))
        .fold(Began.Unstarted(_), s => Began.Started(s.turn, s.as.spendCap))
    )

  /** What a run of work's start recorded ([[grit.core.act.Moves.delegate]]): `digest`, of what
    * it was asked, beside what came of it.
    */
  private[act] final case class Begun(digest: String, came: Began) extends caps.Pure

  /** A run of work's start: its first turn and its type's cap, or why no run was made; `Unreadable`
    * when what it is started from could not be read.
    */
  private[act] enum Began extends caps.Pure {
    case Started(child: TurnRef, cap: SpendCap)
    case Unstarted(why: Delegated & Delegated.Unstarted)
    case Unreadable(why: String)
  }

  /** The name of the run a call at `call` spawns: `s{round}-{index}-{h}`, `h` the first 16 hex
    * digits of the SHA-256 of the parent turn's `conversation:seq`, so unique across parents.
    */
  def named(call: CallSlot): WorkName = {
    val turn = call.turn
    val hash = Sha256
      .text(s"${ConversationId.value(turn.conversationId)}:${TurnSeq.value(turn.turnSeq)}")
      .hex
      .take(16)
    // `s`, two non-negative Ints of at most 10 digits each, two `-` and 16 hex digits: at most
    // 39 lowercase letters, digits or `-`, starting with a letter.
    Proven.right(WorkName.of(s"s${call.round}-${call.index}-$hash"))
  }

  /** What the parent's transaction decides of `r`. */
  private def narrowing(env: SpawnEnv^, r: Request)(using Tx^): Narrowing = {
    val at = readAt(r.bound)
    val parent = r.call.turn
    val read = for {
      conversation <- env.conversations.get(parent.conversationId)
      own <- env.spawns.spent(parent)
      caps <- env.spawns.granted(parent)
    } yield (conversation, own, caps)
    (env.subagents(r.agent), read) match {
      case (None, _) => Narrowing.Failed(undeclared(r.agent))
      case (_, Left(e)) => Narrowing.Failed(e.described)
      case (_, Right((None, _, _))) => Narrowing.Failed(Gone)
      case (Some(as), Right((Some(conversation), own, caps))) =>
        val origin = conversation.origin
        val room = roomOf(as, origin)
        // A coding child's room is its repository's, never direct: its parent's is read too.
        Vector(origin.room, room).find(_.direct) match {
          case Some(direct) => Narrowing.Refused(Delegation.Refused.Direct(direct))
          case None if caps.size >= PerTurn => Narrowing.OverLimit(PerTurn)
          case None =>
            Delegation
              .narrowed(
                r.parent,
                as,
                r.briefed,
                parentAt = at,
                room = Tx.roomLabel(room),
                served = Delegation.served(origin, env.hosts),
                spent = caps.foldLeft(own)((c, cap) => c + Cost.Exact(cap.usd))
              )
              .fold(Narrowing.Refused(_), _ => Narrowing.Go(at, room, as.spendCap))
        }
    }
  }

  /** `r`'s child recorded and started as `n` decided: classified `n.at`, in `n.within`, capped
    * at `n.cap`.
    */
  private def making(inbox: SpawnInbox^, r: Request, n: Narrowed[?]): Made =
    inbox.spawned(
      new Origin.Spawned(r.call.turn, named(r.call), n.within),
      r.agent,
      r.brief,
      n.cap,
      Delegation.believed(r.parent, r.briefed),
      n.at
    ) match {
      case Right(child) => Made.Child(child)
      case Left(InboxError.Above(why)) => Made.Above(why)
      case Left(e: InboxError.OverDailyCap) => Made.OverDailyCap(InboxError.told(e))
      case Left(e) => Made.Unmade(InboxError.told(e))
    }

  /** `child`'s reply, spend and branch, read in this transaction within `bound`: its branch as
    * [[BranchRequest.read]] reads it in its own conversation, none when that is gone.
    */
  private def reading(env: SpawnEnv^, bound: Option[Label], child: TurnRef)(using Tx^): Read =
    Calling.bounded(bound) match {
      case Left(e) => Read.Beyond(e.described)
      case Right(()) =>
        (for {
          reply <- env.spawns.reply(child)
          spent <- env.spawns.spent(child)
          in <- env.conversations.get(child.conversationId)
          branch <- in.fold(Right(None))(BranchRequest.read(env.requests, _, child.turnSeq))
        } yield Read.Kept(reply, spent, branch)).fold(e => Read.Failed(e.described), identity)
    }

  /** What a child ended as `e`, capped at `e.cap`, comes to, its reply and spend `r`. */
  private def came(e: Ended[?], r: Read): Delegated = r match {
    case Read.Beyond(_) => Delegated.Unread(e.child)
    case Read.Failed(_) => Delegated.Failed(e.child, None)
    case Read.Kept(reply, spent, branch) =>
      delegated(e.child, e.cap, e.ending, reply, spent, branch)
  }

  /** What `child`, capped at `cap`, that ended as `ending` comes to, its reply, spend and branch
    * as one transaction read them: `Unread` for a reply above it; `Replied` when it answered
    * with one; `Limited` at its limit or past its cap; else `Failed`, of its kind when its turn
    * failed ([[TurnEnding.Failed]]).
    * A reply is believed as its entry was written.
    */
  def delegated(
      child: TurnRef,
      cap: SpendCap,
      ending: TurnEnding,
      reply: SpawnReply,
      spent: Cost,
      branch: Option[BranchState]
  ): Delegated = {
    val said = reply match {
      case SpawnReply.Said(text, believed) => Some(Mint.tainted(text, believed))
      case SpawnReply.Silent | SpawnReply.Unread => None
    }
    (reply, ending, said) match {
      case (SpawnReply.Unread, _, _) => Delegated.Unread(child)
      case (_, TurnEnding.Answered, Some(text)) => Delegated.Replied(child, text, spent, branch)
      case (_, TurnEnding.AtLimit, _) => Delegated.Limited(child, said, spent, branch)
      case (_, _, _) if !cap.admits(spent) => Delegated.Limited(child, said, spent, branch)
      case (_, TurnEnding.Failed(kind), _) => Delegated.Failed(child, Some(kind))
      case (_, TurnEnding.Answered | TurnEnding.Otherwise, _) => Delegated.Failed(child, None)
    }
  }

  private final case class Narrowed[I](in: I, at: Label, within: Place, cap: SpendCap)
  private final case class Child[I](in: I, child: TurnRef, cap: SpendCap)
  private final case class Ended[I](in: I, child: TurnRef, cap: SpendCap, ending: TurnEnding)
  private final case class Waiting[I](child: Child[I], rungs: Int)
  private final case class Classified[I](in: I, at: Label)

  /** What a review's `next` step came to: the run's next turn begun as `child`, capped at `cap`;
    * or why not, `Running` naming the run's newest turn when it still works.
    */
  private enum Nexted extends caps.Pure {
    case Started(child: TurnRef, cap: SpendCap)
    case Refused(why: Delegation.Refused)
    case Unspawned(why: String)
    case Running(at: TurnRef)
    case Spent(turns: Int)
  }

  /** What the parent's transaction decided: go, at what its model has read, in the room
    * `within`, capped at its type's `cap`; or why not.
    */
  private enum Narrowing extends caps.Pure {
    case Go(at: Label, within: Place, cap: SpendCap)
    case Refused(why: Delegation.Refused)
    case OverLimit(most: Int)
    case Failed(why: String)
  }

  /** What became of the child's record and start. */
  private enum Made extends caps.Pure {
    case Child(child: TurnRef)
    case Above(why: Delegation.Refused.Above)
    case OverDailyCap(why: String)
    case Unmade(why: String)
  }

  /** The branch a `delegate` call's `read` step, a spawn's or a send-back's, recorded in `output`;
    * `None` when it recorded none. Why not: `output` is no such step's.
    */
  def recordedBranch(output: String): Either[String, Option[BranchState]] =
    summon[Journaled[Read]].decode(output).map {
      case Read.Kept(_, _, branch) => branch
      case Read.Beyond(_) | Read.Failed(_) => None
    }

  /** What the parent's transaction read of the child once it ended. */
  private enum Read extends caps.Pure {
    case Kept(reply: SpawnReply, spent: Cost, branch: Option[BranchState])
    case Beyond(why: String)
    case Failed(why: String)
  }

  // The recorded forms. A run in flight reads back what an earlier build wrote, so a form here is
  // never changed, only added to. SpawningTests pins each form its runs reach, and replays it;
  // none reaches a read's `store` or `beyond`, a spawn's `unspawned` or `overDailyCap`, or a
  // `notWorking` refusal, which are unpinned.

  private def cost(c: Cost): ujson.Value = c match {
    case Cost.Exact(usd) => ujson.Obj("exact" -> usd.bigDecimal.toPlainString)
    case Cost.AtLeast(usd) => ujson.Obj("atLeast" -> usd.bigDecimal.toPlainString)
  }

  private def costOf(v: ujson.Value): Either[String, Cost] = {
    val f = Fields("a cost", v)
    f.decimal("exact")
      .map(Cost.Exact(_))
      .orElse(f.decimal("atLeast").map(Cost.AtLeast(_)))
  }

  private def capOf(f: Fields, k: String): Either[String, SpendCap] =
    f.decimal(k).flatMap(SpendCap.of)

  private def turn(t: TurnRef): ujson.Value =
    ujson.Obj(
      "conversation" -> ConversationId.value(t.conversationId),
      "turn" -> ujson.Num(TurnSeq.value(t.turnSeq).toDouble)
    )

  private def turnOf(v: ujson.Value): Either[String, TurnRef] = {
    val f = Fields("a turn", v)
    for {
      c <- f.str("conversation")
      s <- f.long("turn")
    } yield TurnRef(ConversationId(c), TurnSeq(s))
  }

  private def label(f: Fields, k: String): Either[String, Label] = f.str(k).flatMap(Label.read)
  private def integrity(f: Fields, k: String): Either[String, Integrity] =
    f.str(k).flatMap(Integrity.read)

  private def refused(r: Delegation.Refused): ujson.Value = r match {
    case Delegation.Refused.Below(needs, has) =>
      ujson.Obj(
        "below" -> ujson.Obj(
          "needs" -> Integrity.written(needs),
          "has" -> Integrity.written(has)
        )
      )
    case Delegation.Refused.Above(classification, room) =>
      ujson.Obj(
        "above" -> ujson.Obj(
          "classification" -> Label.written(classification),
          "room" -> Label.written(room)
        )
      )
    case Delegation.Refused.NotWorking(repository) =>
      ujson.Obj("notWorking" -> repository.name)
    case Delegation.Refused.OverCap(asked, cap, spent) =>
      ujson.Obj(
        "overCap" -> ujson.Obj(
          "asked" -> asked.usd.bigDecimal.toPlainString,
          "cap" -> cap.usd.bigDecimal.toPlainString,
          "spent" -> cost(spent)
        )
      )
    case Delegation.Refused.Direct(room) => ujson.Obj("direct" -> room.written)
    case Delegation.Refused.Unlisted(check) => ujson.Obj("unlisted" -> PayloadJson.writeArgv(check))
  }

  private def refusedOf(v: ujson.Value): Either[String, Delegation.Refused] = {
    val f = Fields("a refusal", v)
    def in(k: String) = f.obj(k).map(Fields(k, _))
    in("below")
      .flatMap(o =>
        for {
          needs <- integrity(o, "needs")
          has <- integrity(o, "has")
        } yield Delegation.Refused.Below(needs, has)
      )
      .orElse(
        in("above").flatMap(o =>
          for {
            c <- label(o, "classification")
            r <- label(o, "room")
          } yield Delegation.Refused.Above(c, r)
        )
      )
      .orElse(f.str("notWorking").flatMap(Repository.of).map(Delegation.Refused.NotWorking(_)))
      .orElse(
        in("overCap").flatMap(o =>
          for {
            asked <- capOf(o, "asked")
            cap <- capOf(o, "cap")
            spent <- o.field("spent").flatMap(costOf)
          } yield Delegation.Refused.OverCap(asked, cap, spent)
        )
      )
      .orElse(f.str("direct").flatMap(Place.read).map(Delegation.Refused.Direct(_)))
      .orElse(
        f.field("unlisted").flatMap(PayloadJson.readArgv).map(Delegation.Refused.Unlisted(_))
      )
      .left
      .map(_ => s"recorded: no refusal: $v")
  }

  /** `{"go":{"at":l,"within":p,"cap":c}}`, `{"refused":r}`, `{"overLimit":n}` or
    * `{"store":w}`.
    */
  private given Journaled[Narrowing] = Journaled.json(
    {
      case Narrowing.Go(at, within, cap) =>
        ujson.Obj(
          "go" -> ujson.Obj(
            "at" -> Label.written(at),
            "within" -> within.written,
            "cap" -> cap.usd.bigDecimal.toPlainString
          )
        )
      case Narrowing.Refused(why) => ujson.Obj("refused" -> refused(why))
      case Narrowing.OverLimit(most) => ujson.Obj("overLimit" -> ujson.Num(most.toDouble))
      case Narrowing.Failed(why) => ujson.Obj("store" -> why)
    },
    v => {
      val f = Fields("a spawn's narrowing", v)
      f.obj("go")
        .flatMap { o =>
          val g = Fields("go", o)
          for {
            at <- label(g, "at")
            within <- g.str("within").flatMap(Place.read)
            cap <- capOf(g, "cap")
          } yield Narrowing.Go(at, within, cap)
        }
        .orElse(f.field("refused").flatMap(refusedOf).map(Narrowing.Refused(_)))
        .orElse(f.int("overLimit").map(Narrowing.OverLimit(_)))
        .orElse(f.str("store").map(Narrowing.Failed(_)))
        .left
        .map(_ => s"recorded: no narrowing: $v")
    }
  )

  /** `{"child":t}`, `{"above":{"classification":l,"room":l}}`, `{"overDailyCap":w}` or
    * `{"unspawned":w}`.
    */
  private given Journaled[Made] = Journaled.json(
    {
      case Made.Child(child) => ujson.Obj("child" -> turn(child))
      case Made.Above(why) =>
        ujson.Obj(
          "above" -> ujson.Obj(
            "classification" -> Label.written(why.classification),
            "room" -> Label.written(why.room)
          )
        )
      case Made.OverDailyCap(why) => ujson.Obj("overDailyCap" -> why)
      case Made.Unmade(why) => ujson.Obj("unspawned" -> why)
    },
    v => {
      val f = Fields("a spawn", v)
      f.field("child")
        .flatMap(turnOf)
        .map(Made.Child(_))
        .orElse(
          f.obj("above").flatMap { o =>
            val a = Fields("above", o)
            for {
              c <- label(a, "classification")
              r <- label(a, "room")
            } yield Made.Above(Delegation.Refused.Above(c, r))
          }
        )
        .orElse(f.str("overDailyCap").map(Made.OverDailyCap(_)))
        .orElse(f.str("unspawned").map(Made.Unmade(_)))
        .left
        .map(_ => s"recorded: no spawn: $v")
    }
  )

  /** `{"started":{"turn":t,"cap":c}}`, `{"refused":r}`, `{"unspawned":w}`, `{"running":t}` or
    * `{"spent":n}`.
    */
  /** The label, as [[Label.written]] writes it. */
  private given Journaled[Label] = Journaled.json(
    l => ujson.Str(Label.written(l)),
    v => v.strOpt.toRight(s"recorded: no label: $v").flatMap(Label.read)
  )

  private given Journaled[Nexted] = Journaled.json(
    {
      case Nexted.Started(child, cap) =>
        ujson.Obj(
          "started" -> ujson.Obj(
            "turn" -> turn(child),
            "cap" -> cap.usd.bigDecimal.toPlainString
          )
        )
      case Nexted.Refused(why) => ujson.Obj("refused" -> refused(why))
      case Nexted.Unspawned(why) => ujson.Obj("unspawned" -> why)
      case Nexted.Running(at) => ujson.Obj("running" -> turn(at))
      case Nexted.Spent(turns) => ujson.Obj("spent" -> ujson.Num(turns.toDouble))
    },
    v => {
      val f = Fields("a review", v)
      f.obj("started")
        .flatMap { o =>
          val s = Fields("started", o)
          for {
            child <- s.field("turn").flatMap(turnOf)
            cap <- capOf(s, "cap")
          } yield Nexted.Started(child, cap)
        }
        .orElse(f.field("refused").flatMap(refusedOf).map(Nexted.Refused(_)))
        .orElse(f.str("unspawned").map(Nexted.Unspawned(_)))
        .orElse(f.field("running").flatMap(turnOf).map(Nexted.Running(_)))
        .orElse(f.int("spent").map(Nexted.Spent(_)))
        .left
        .map(_ => s"recorded: no review: $v")
    }
  )

  /** `{"digest":d,"started":{"turn":t,"cap":c}}`, `{"digest":d,"refused":r}`,
    * `{"digest":d,"overLimit":n}`, `{"digest":d,"unspawned":w}`,
    * `{"digest":d,"overDailyCap":true}` or `{"digest":d,"store":w}`.
    */
  private[act] given begun: Journaled[Begun] = Journaled.json(
    b => {
      val came = b.came match {
        case Began.Started(child, cap) =>
          ujson.Obj(
            "started" -> ujson.Obj("turn" -> turn(child), "cap" -> cap.usd.bigDecimal.toPlainString)
          )
        case Began.Unstarted(Delegated.Refused(why)) => ujson.Obj("refused" -> refused(why))
        case Began.Unstarted(Delegated.OverLimit(most)) =>
          ujson.Obj("overLimit" -> ujson.Num(most.toDouble))
        case Began.Unstarted(Delegated.Unspawned(why)) => ujson.Obj("unspawned" -> why)
        case Began.Unstarted(Delegated.OverDailyCap) => ujson.Obj("overDailyCap" -> true)
        case Began.Unreadable(why) => ujson.Obj("store" -> why)
      }
      came("digest") = b.digest
      came
    },
    v => {
      val f = Fields("a run's start", v)
      val came = f
        .obj("started")
        .flatMap { o =>
          val s = Fields("started", o)
          for {
            child <- s.field("turn").flatMap(turnOf)
            cap <- capOf(s, "cap")
          } yield Began.Started(child, cap)
        }
        .orElse(
          f.field("refused").flatMap(refusedOf).map(r => Began.Unstarted(Delegated.Refused(r)))
        )
        .orElse(f.int("overLimit").map(n => Began.Unstarted(Delegated.OverLimit(n))))
        .orElse(f.str("unspawned").map(w => Began.Unstarted(Delegated.Unspawned(w))))
        .orElse(f.bool("overDailyCap").map(_ => Began.Unstarted(Delegated.OverDailyCap)))
        .orElse(f.str("store").map(Began.Unreadable(_)))
        .left
        .map(_ => s"recorded: no run's start: $v")
      for {
        digest <- f.str("digest")
        c <- came
      } yield Begun(digest, c)
    }
  )

  /** How the `ended` step records a child still running. */
  private val Running: String = "running"

  /** `{"ok":e}`, `e` `running` or an ending's [[TurnEnding.word]]; or `{"failed":w}`. */
  private given Journaled[Either[String, Option[TurnEnding]]] = Journaled.outcome(
    e => ujson.Str(e.fold(Running)(TurnEnding.word)),
    v =>
      v.strOpt
        .flatMap(s => if (s == Running) Some(None) else TurnEnding.read(s).map(Some(_)))
        .toRight(s"recorded: no ending: $v")
  )

  /** `{"said":{"text":t,"integrity":i},"spent":c}`, `{"silent":true,"spent":c}`,
    * `{"unread":true,"spent":c}`, `{"beyond":w}` or `{"store":w}`; a kept read's `"branch"`
    * ([[BranchState.json]]) only when it read one, so a read recorded before branches were reads
    * as none, and one with none is written as it was then.
    */
  private given Journaled[Read] = Journaled.json(
    {
      case Read.Kept(reply, spent, branch) =>
        val o = reply match {
          case SpawnReply.Said(text, believed) =>
            ujson.Obj(
              "said" -> ujson.Obj("text" -> text, "integrity" -> Integrity.written(believed)),
              "spent" -> cost(spent)
            )
          case SpawnReply.Silent => ujson.Obj("silent" -> true, "spent" -> cost(spent))
          case SpawnReply.Unread => ujson.Obj("unread" -> true, "spent" -> cost(spent))
        }
        branch.foreach(b => o("branch") = BranchState.json(b))
        o
      case Read.Beyond(why) => ujson.Obj("beyond" -> why)
      case Read.Failed(why) => ujson.Obj("store" -> why)
    },
    v => {
      val f = Fields("a spawn's reply", v)
      def kept(reply: SpawnReply) =
        for {
          spent <- f.field("spent").flatMap(costOf)
          branch <- f.added("branch").flatMap(_.fold(Right(None))(BranchState.read(_).map(Some(_))))
        } yield Read.Kept(reply, spent, branch)
      f.obj("said")
        .flatMap { o =>
          val s = Fields("said", o)
          for {
            text <- s.str("text")
            believed <- integrity(s, "integrity")
          } yield SpawnReply.Said(text, believed)
        }
        .flatMap(kept)
        .orElse(f.bool("silent").flatMap(_ => kept(SpawnReply.Silent)))
        .orElse(f.bool("unread").flatMap(_ => kept(SpawnReply.Unread)))
        .orElse(f.str("beyond").map(Read.Beyond(_)))
        .orElse(f.str("store").map(Read.Failed(_)))
        .left
        .map(_ => s"recorded: no reply read: $v")
    }
  )
}
