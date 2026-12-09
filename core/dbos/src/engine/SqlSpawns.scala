package grit.dbos.engine

import javax.sql.DataSource

import scala.concurrent.duration.*

import grit.core.act.Delegated
import grit.core.agent.{BranchState, Subagents}
import grit.core.clock.Clock
import grit.core.edge.{BranchRequest, EdgeSpawns, EdgeWatch, ToolRequests}
import grit.core.host.Argv
import grit.core.id.{AgentType, TurnRef}
import grit.core.identity.Account
import grit.core.inbox.{InboxError, NextTurn, SpawnReply, TurnEnding}
import grit.core.message.{Cost, SpendCap}
import grit.core.place.{Repository, WorkName}
import grit.core.store.{ConversationStore, Origin, Tx, WentOn}
import grit.core.visibility.{Classification, Integrity, Label, Subject}
import grit.dbos.sql.{Opener, SqlAsking, SqlDb, SqlNotices}

/** [[EdgeSpawns]] over Postgres: a run's start, status and send-back served from the store, and
  * what an ended run comes to left to `delegated`, as only the turn, the moves and the kit may
  * say what a reply is believed at (ADR 0036).
  */
final class SqlSpawns private[dbos] (
    inbox: SqlInbox^,
    watch: SqlWatch,
    dataSource: DataSource,
    opener: Opener,
    clock: Clock^,
    subagents: Subagents,
    hosted: Set[Repository],
    conversations: ConversationStore,
    requests: ToolRequests,
    delegated: (TurnRef, SpendCap, TurnEnding, SpawnReply, Cost, Option[BranchState]) -> Delegated
) extends EdgeSpawns {

  def start(
      by: Account,
      believed: Integrity,
      agent: AgentType,
      brief: String,
      check: Option[Argv],
      run: Option[WorkName]
  ): Either[Delegated, Origin.Work] =
    EdgeSpawns.asked(subagents, hosted, by, believed, agent, brief, check, run).flatMap {
      (origin, as) =>
        roomward(origin).flatMap(
          inbox.spawned(origin, by, agent, brief, check, as.spendCap, believed, _)
        ) match {
          case Right(_) => Right(origin)
          case Left(_: InboxError.OverCap) => Left(Delegated.OverDailyCap)
          case Left(InboxError.Above(at, room)) =>
            Left(Delegated.Refused(grit.core.act.Delegation.Refused.Above(at, room)))
          case Left(InboxError.Invalid(why)) => Left(Delegated.Unspawned(why))
          case Left(e) => Left(Delegated.Unspawned(InboxError.told(e)))
        }
    }

  val coding: Vector[(AgentType, Repository)] = EdgeSpawns.codingOf(subagents, hosted)

  def status(by: Account, run: Origin.Work, within: FiniteDuration): Delegated =
    asPerson(by, run)(_ => Right(())) match {
      case Left(told) => told
      case Right(()) =>
        inbox.run(run, by) match {
          case Left(e) => Delegated.Unspawned(s"the run could not be read: $e")
          case Right(None) => Delegated.Unspawned(EdgeSpawns.NoRun)
          case Right(Some((turn, cap))) => stood(by, run, turn, cap, within)
        }
    }

  def sentBack(
      by: Account,
      believed: Integrity,
      run: Origin.Work,
      findings: WentOn.Findings
  ): Either[InboxError, NextTurn] =
    inbox.run(run, by) match {
      case Left(e) => Left(e)
      case Right(None) => Left(InboxError.NotAsker(by))
      case Right(Some((turn, _))) =>
        SqlAsking
          .read[InboxError, Label](dataSource, opener, by, run.room)(
            _ => InboxError.NotAsker(by),
            why => InboxError.Unavailable(why)
          )((_, tx) => Right(Tx.roomLabel(run.room)(using tx)))
          .flatMap(classification =>
            inbox.sentBack(turn, findings, by, believed, classification, None)
          )
    }

  /** What a run an edge starts is started from: the classification of a transaction opened for
    * its room as the edge acting there ([[Subject.Room]]), which knows only what may be written
    * to that room.
    */
  private def roomward(run: Origin.Work): Either[InboxError, Classification] =
    SqlDb.rolledBack(dataSource)(conn =>
      opener
        .open(Subject.Room(run.room), conn)
        .map(tx => Tx.classification(using tx))
        .left
        .map(InboxError.stored)
    )(e => InboxError.stored(e))

  /** How `turn`, `run`'s newest, capped at `cap`, stands once it ends or `within` passes. */
  private def stood(
      by: Account,
      run: Origin.Work,
      turn: TurnRef,
      cap: SpendCap,
      within: FiniteDuration
  ): Delegated = {
    // The ending a notice told, else the workflow's own: a ring is sent as the turn ends, before
    // DBOS records its workflow ended.
    def ending(heard: Vector[SqlNotices.Heard]): Either[InboxError, Option[TurnEnding]] =
      heard.flatMap(SqlNotices.endingOf(turn.workflowId, _)).headOption match {
        case Some(told) => Right(Some(told))
        case None => inbox.ended(turn)
      }
    watch.waited(
      SqlNotices.endingOf(turn.workflowId, _).nonEmpty,
      EdgeWatch.bounded(within, EdgeSpawns.Longest),
      rereading = true
    )(ending(Vector.empty))(ending) match {
      case Left(e) => Delegated.Failed(turn, s"its status could not be read: $e")
      case Right(Some(ended)) =>
        asPerson(by, run) { tx =>
          (for {
            reply <- inbox.reply(turn)(using tx)
            spent <- inbox.spent(turn)(using tx)
            in <- conversations.get(turn.conversationId)(using tx)
            branch <- in.fold(Right(None))(
              BranchRequest.read(requests, _, turn.turnSeq)(using tx)
            )
          } yield delegated(turn, cap, ended, reply, spent, branch)).left
            .map(e => Delegated.Failed(turn, e.toString))
        }.merge
      case Right(None) =>
        inbox.queued(turn) match {
          case Right(Some(at)) =>
            val waited = java.time.Duration.between(at, clock.now()).toMillis.max(0L)
            Delegated.Waiting(turn, waited.millis)
          case Right(None) | Left(_) => Delegated.Unanswered(turn)
        }
    }
  }

  /** `body` in a read-only transaction opened for the person `by` is linked to, in `run`'s room;
    * `Unspawned` for an account no person is linked to, told as a run that is not theirs is.
    */
  private def asPerson[A](by: Account, run: Origin.Work)(
      body: grit.core.store.Tx^ => Either[Delegated, A]
  ): Either[Delegated, A] =
    SqlAsking.read(dataSource, opener, by, run.room)(
      _ => Delegated.Unspawned(EdgeSpawns.NoRun),
      why => Delegated.Unspawned(s"the run could not be read: $why")
    )((_, tx) => body(tx))
}
