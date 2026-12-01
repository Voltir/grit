package grit.core.edge

import scala.concurrent.duration.*

import grit.core.act.{Delegated, Delegation}
import grit.core.agent.{Subagent, Subagents}
import grit.core.host.Argv
import grit.core.id.AgentType
import grit.core.identity.Account
import grit.core.inbox.{InboxError, NextTurn}
import grit.core.place.{Repository, WorkName}
import grit.core.store.{Origin, WentOn}
import grit.core.visibility.Integrity

/** The coding runs an edge starts for the people it serves: each a run of work of a declared
  * coding type, in the repository that type works in, with no parent turn (ADR 0068). A run is
  * `by`'s when its spawn note was written through `by`, the account itself, not whoever else
  * that account's person is linked to.
  */
trait EdgeSpawns extends caps.SharedCapability {

  /** A run of `agent` on `brief` as `by`, believed at `believed`, named `run` or else
    * [[WorkName.named]] of `by` and `brief`, its acceptance check `check`. Refused, nothing
    * recorded, as [[EdgeSpawns.asked]] refuses, `Unlisted` among them; `Delegated.OverDailyCap`;
    * `Delegated.Unspawned` as [[grit.core.inbox.SpawnInbox.spawned]] fails, a name begun
    * otherwise in the same words whoever holds it. A rerun returns the same run.
    */
  def start(
      by: Account,
      believed: Integrity,
      agent: AgentType,
      brief: String,
      check: Option[Argv],
      run: Option[WorkName]
  ): Either[Delegated, Origin.Work]

  /** How `run` stands as `by`'s person reads it in its repository's room, waited for until its
    * newest turn ends or `within` passes (clamped to [0, [[EdgeSpawns.Longest]]], no transaction
    * held while it waits), woken as that turn ends (ADR 0051): `Waiting` while it is queued
    * unstarted, `Unanswered` while it runs, else how it ended. Answers at once, without waiting,
    * when [[EdgeWatch.Most]] waits are under way. `Unspawned`, in the same words either way, for
    * a run that is not `by`'s or does not exist, and for an account no person is linked to.
    */
  def status(by: Account, run: Origin.Work, within: FiniteDuration): Delegated

  /** [[grit.core.inbox.SpawnInbox.reviewed]] for `run`'s newest turn, as `by` believed at
    * `believed`, classified at the label of the room the run is served in, ringing no one.
    */
  def reviewed(
      by: Account,
      believed: Integrity,
      run: Origin.Work,
      findings: WentOn.Findings
  ): Either[InboxError, NextTurn]

  /** The types a run may be started as, each with the repository it works in, by type: those
    * `start` refuses as neither `Unspawned` nor `NotWorking`.
    */
  def coding: Vector[(AgentType, Repository)]
}

object EdgeSpawns {

  /** What a status or a review says of a run that is not its asker's or does not exist: the
    * same words for each.
    */
  val NoRun: String = "no run of that name is yours"

  /** 50 seconds: the longest a status waits, under the 60 seconds Claude Code waits for an MCP
    * call's first byte before it fails the call.
    */
  val Longest: FiniteDuration = 50.seconds

  /** 45 seconds: a status's wait when none is asked. */
  val Waited: FiniteDuration = 45.seconds

  /** [[EdgeSpawns.coding]] of the types `subagents` declares, `hosted` the repositories a coding
    * run is served in.
    */
  def codingOf(subagents: Subagents, hosted: Set[Repository]): Vector[(AgentType, Repository)] =
    subagents.byType.toVector
      .flatMap((agent, as) =>
        as.tools match {
          case Subagent.Tools.Coding(_, repository, _) if hosted(repository) =>
            Some(agent -> repository)
          case Subagent.Tools.Coding(_, _, _) | Subagent.Tools.Services(_) => None
        }
      )
      .sortBy((agent, _) => AgentType.value(agent))

  /** How long a status given `within` waits: `within` clamped to [0, [[Longest]]]. */
  def bounded(within: FiniteDuration): FiniteDuration = within.max(Duration.Zero).min(Longest)

  /** The run `by` asks of `agent` on `brief`, believed at `believed`, named `run` or else
    * [[WorkName.named]] of `by` and `brief`, its acceptance check `check`, with the type it runs
    * as; or why it is refused before anything is recorded: `Unspawned` for a type `subagents`
    * does not declare, or one that is not a coding type; `Refused` as
    * [[Delegation.unparented]] refuses it, `Unlisted` among them, `hosted` the repositories a
    * coding run is served in.
    */
  def asked(
      subagents: Subagents,
      hosted: Set[Repository],
      by: Account,
      believed: Integrity,
      agent: AgentType,
      brief: String,
      check: Option[Argv],
      run: Option[WorkName]
  ): Either[Delegated, (Origin.Work, Subagent)] =
    subagents(agent) match {
      case None => Left(Delegated.Unspawned(undeclared(agent)))
      case Some(as) =>
        as.tools match {
          case Subagent.Tools.Services(_) => Left(Delegated.Unspawned(uncoding(agent)))
          case Subagent.Tools.Coding(_, repository, _) =>
            Delegation
              .unparented(as, believed, hosted, check)
              .left
              .map(Delegated.Refused(_))
              .map(_ =>
                (
                  new Origin.Work(repository, run.getOrElse(WorkName.named(named(by, brief)))),
                  as
                )
              )
        }
    }

  /** Starts nothing: it lists no coding type, `start` refuses, `status` is `Unspawned` and
    * `reviewed` is `Invalid`, each saying the edge was built without runs.
    */
  def Refusing: EdgeSpawns = new EdgeSpawns {
    def start(
        by: Account,
        believed: Integrity,
        agent: AgentType,
        brief: String,
        check: Option[Argv],
        run: Option[WorkName]
    ): Either[Delegated, Origin.Work] = Left(Delegated.Unspawned(Unbuilt))
    def coding: Vector[(AgentType, Repository)] = Vector.empty
    def status(by: Account, run: Origin.Work, within: FiniteDuration): Delegated =
      Delegated.Unspawned(Unbuilt)
    def reviewed(
        by: Account,
        believed: Integrity,
        run: Origin.Work,
        findings: WentOn.Findings
    ): Either[InboxError, NextTurn] = Left(InboxError.Invalid(Unbuilt))
  }

  /** The text a run is named by when none is: its account's and its brief's. */
  private def named(by: Account, brief: String): String = s"${Account.written(by)}\n$brief"

  private def undeclared(agent: AgentType): String =
    s"no subagent of the type ${AgentType.value(agent)} is declared"

  private def uncoding(agent: AgentType): String =
    s"the type ${AgentType.value(agent)} is not a coding type: an edge starts coding runs alone"

  private val Unbuilt = "this edge was built without runs"
}
