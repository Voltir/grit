package grit.core.edge

import scala.concurrent.duration.*

import grit.core.act.Delegated
import grit.core.agent.{Subagent, Subagents, WorkBrief}
import grit.core.id.AgentType
import grit.core.identity.Account
import grit.core.inbox.{InboxError, NextTurn}
import grit.core.place.Repository
import grit.core.store.{Origin, WentOn}
import grit.core.visibility.Integrity

/** The coding runs an edge starts for the people it serves: each a run of work of a declared
  * coding type, in the repository that type works in, with no parent turn (ADR 0068). A run is
  * `by`'s when its spawn note was written through `by`, the account itself, not whoever else
  * that account's person is linked to.
  */
trait EdgeSpawns extends caps.SharedCapability {

  /** `asked` started as `by`'s, believed at `believed`, as
    * [[grit.core.inbox.SpawnInbox.started]] starts it, from what may be written to its
    * repository's room. A rerun returns the same run.
    */
  def start(
      by: Account,
      believed: Integrity,
      asked: WorkBrief
  ): Either[Delegated & Delegated.Unstarted, Origin.Work]

  /** How `run` stands as `by`'s person reads it in its repository's room, waited for until its
    * newest turn ends or `within` passes (clamped to [0, [[EdgeSpawns.Longest]]], no transaction
    * held while it waits), woken as that turn ends (ADR 0051): `Waiting` while it is queued
    * unstarted, `Unanswered` while it runs, else how it ended. Answers at once, without waiting,
    * when [[EdgeWatch.Most]] waits are under way. `Unspawned`, in the same words either way, for
    * a run that is not `by`'s or does not exist, and for an account no person is linked to.
    */
  def status(by: Account, run: Origin.Work, within: FiniteDuration): Delegated

  /** [[grit.core.inbox.SpawnInbox.sentBack]] for `run`'s newest turn, as `by` believed at
    * `believed`, classified at the label of the room the run is served in, ringing no one.
    */
  def sentBack(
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

  /** What a status or a send-back says of a run that is not its asker's or does not exist: the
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

  /** Starts nothing: it lists no coding type, `start` refuses, `status` is `Unspawned` and
    * `sentBack` is `Invalid`, each saying the edge was built without runs.
    */
  def Refusing: EdgeSpawns = new EdgeSpawns {
    def start(
        by: Account,
        believed: Integrity,
        asked: WorkBrief
    ): Either[Delegated & Delegated.Unstarted, Origin.Work] = Left(new Delegated.Unspawned(Unbuilt))
    def coding: Vector[(AgentType, Repository)] = Vector.empty
    def status(by: Account, run: Origin.Work, within: FiniteDuration): Delegated =
      Delegated.Unspawned(Unbuilt)
    def sentBack(
        by: Account,
        believed: Integrity,
        run: Origin.Work,
        findings: WentOn.Findings
    ): Either[InboxError, NextTurn] = Left(InboxError.Invalid(Unbuilt))
  }

  private val Unbuilt = "this edge was built without runs"
}
