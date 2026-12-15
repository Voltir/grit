package grit.core.act

import scala.concurrent.duration.*

import grit.core.agent.BranchState
import grit.core.flow.{Tainted, Trusted}
import grit.core.id.{AgentType, TurnRef}
import grit.core.message.Cost
import grit.core.place.{Repository, WorkName}
import grit.core.prompt.{Fenced, Tag}
import grit.core.store.{Acceptance, Origin}
import grit.core.tool.Outcome
import grit.core.visibility.Integrity

/** How a run started for one task ended, as whoever started it reads it: a parent turn that
  * spawned it, or an edge that started it for the person it serves.
  */
enum Delegated extends caps.Pure {

  /** It answered; its reply as the reader's transaction read it, and what grit read of its
    * branch as it ended, `None` for a run that codes nowhere or a branch the reader may not read.
    */
  case Replied(child: TurnRef, reply: Tainted[String], spent: Cost, branch: Option[BranchState])
      extends Delegated,
      Delegated.Stands

  /** Ended at its spend cap or its round limit; `reply` is what it said, if anything. */
  case Limited(
      child: TurnRef,
      reply: Option[Tainted[String]],
      spent: Cost,
      branch: Option[BranchState]
  ) extends Delegated, Delegated.Stands

  case Refused(why: Delegation.Refused) extends Delegated, Delegated.Unstarted

  /** Its parent's turn had already spawned `most` children. */
  case OverLimit(most: Int) extends Delegated, Delegated.Unstarted

  /** No run was made, started or found: `why` says so in words a person may be shown. */
  case Unspawned(why: String) extends Delegated, Delegated.Unstarted

  /** No run was made: the deployment's spend today reached its daily cap
    * ([[grit.core.inbox.InboxError.OverCap]]).
    */
  case OverDailyCap extends Delegated, Delegated.Unstarted

  /** Enqueued on its machine's queue and not yet started, for `waited`. Only
    * [[grit.core.edge.EdgeSpawns.status]] answers it.
    */
  case Waiting(child: TurnRef, waited: FiniteDuration) extends Delegated, Delegated.Stands

  /** Not ended within the wait it was given. */
  case Unanswered(child: TurnRef) extends Delegated, Delegated.Stands

  /** Ended, its reply unread: above what the reader's transaction may read, or that transaction
    * knows more than the request's `bound`.
    */
  case Unread(child: TurnRef) extends Delegated, Delegated.Stands

  /** Ended without replying, or its reply could not be read, as `why` says. */
  case Failed(child: TurnRef, why: Delegated.Why) extends Delegated, Delegated.Stands
}

object Delegated {

  /** A case in which no run was made: `Refused`, `OverLimit`, `Unspawned`, `OverDailyCap`. */
  sealed trait Unstarted

  /** Why a run ended with no reply its caller may read: its turn failed as `kind`; it ended
    * otherwise; it replied nothing; its ring named no ending; or its status or reply could not
    * be read.
    */
  enum Why extends caps.Pure {
    case Failed(kind: FailureKind)
    case Unfinished, Silent, Unworded, Unreadable
  }

  /** A case of a run that was made: every case [[Unstarted]] does not hold. */
  sealed trait Stands {
    def child: TurnRef
  }

  /** What a caller is told of a run of `agent` that came to `came`: `Done` holding its reply and
    * what grit read of its branch, believed at [[believedAt]]; `Failed` saying why no reply
    * came, where the caller can act on it.
    */
  def said(agent: AgentType, came: Delegated): Outcome =
    told(s"The ${AgentType.value(agent)} run", came, None)

  /** [[said]] of a run a turn spawned, named `run` once it was made: the name findings are sent
    * back to it by.
    */
  def said(agent: AgentType, run: WorkName, came: Delegated): Outcome = came match {
    case Replied(_, _, _, _) | Limited(_, _, _, _) | Waiting(_, _) | Unanswered(_) | Unread(_) |
        Failed(_, _) =>
      told(s"The ${AgentType.value(agent)} run ${WorkName.value(run)}", came, None)
    case Refused(_) | OverLimit(_) | Unspawned(_) | OverDailyCap => said(agent, came)
  }

  /** [[said]] as a status of `run`, named [[written]]; `Unspawned` says there is no such run to
    * report, and `Failed` names the branch its work would be on.
    */
  def said(run: Origin.Work, came: Delegated): Outcome =
    told(s"The run ${written(run)}", came, Some(run))

  /** `run`, as its caller names it, is still working, so findings are not taken yet. */
  def stillWorking(run: String): String =
    s"$run is still working; send findings once it has replied."

  /** `run`, as its caller names it, has had `turns` turns, so findings are not taken. */
  def hadTurns(run: String, turns: Int): String =
    s"$run has had its $turns turns; it takes no more."

  /** What a caller is told of findings it sent back to the run `name`: what [[said]] tells of
    * `came`, naming that run; a run still working, or one that has had its turns, is told so.
    */
  def continued(name: WorkName, came: Delegated): Outcome = {
    val run = s"The run ${WorkName.value(name)}"
    came match {
      // What `sentBack` answered: its newest turn still runs, or it takes no next one.
      case Unanswered(_) => Outcome.Failed(stillWorking(run))
      case OverLimit(turns) => Outcome.Failed(hadTurns(run, turns))
      case other => told(run, other, None)
    }
  }

  /** A coding type as a tool that starts its runs lists it: `<agent>: writes code in the
    * repository <name>`.
    */
  def codingKind(agent: AgentType, repository: Repository): String =
    s"${AgentType.value(agent)}: writes code in the repository ${repository.name}"

  /** `run` as delegation's tools write it: `<repository>/<run>`. */
  def written(run: Origin.Work): String = s"${run.repository.name}/${WorkName.value(run.work)}"

  /** What [[said]] tells of `came`, the run called `run`, read as a status of `status` when one. */
  private def told(run: String, came: Delegated, status: Option[Origin.Work]): Outcome = {
    // What it spent, when every call of it was priced; nothing, when one was not.
    def priced(spent: Cost, said: String -> String): String = spent match {
      case Cost.Exact(_) => said(spent.inCents)
      case Cost.AtLeast(_) => ""
    }
    def done(text: String, reply: Option[Tainted[String]], branch: Option[BranchState]) =
      Outcome.Done(
        (text +: branch.toVector.map(branched)).mkString("\n"),
        integrity = Some(believedAt(reply, branch))
      )
    came match {
      case Replied(_, reply, spent, branch) =>
        done(
          s"$run replied${priced(spent, s => s", spending $s")}:\n${fenced(reply)}",
          Some(reply),
          branch
        )
      case Limited(_, Some(reply), spent, branch) =>
        done(
          s"$run stopped before finishing, at its spending or step limit" +
            s"${priced(spent, s => s", after spending $s")}. What it handed back:\n" +
            fenced(reply),
          Some(reply),
          branch
        )
      case Limited(_, None, spent, branch) =>
        done(
          s"$run stopped before finishing, at its spending or step limit" +
            s"${priced(spent, s => s", after spending $s")}, and handed back nothing.",
          None,
          branch
        )
      case Refused(Delegation.Refused.Below(_, _)) =>
        Outcome.Failed(
          s"$run was not started: this conversation is not trusted enough to hand it a task."
        )
      case Refused(Delegation.Refused.Above(_, _)) =>
        Outcome.Failed(
          s"$run was not started: this conversation holds material more confidential than " +
            "where it works may receive."
        )
      case Refused(Delegation.Refused.NotWorking(repository)) =>
        Outcome.Failed(
          s"$run was not started: it works in the repository ${repository.name}, which is not " +
            "served to this conversation."
        )
      case Refused(Delegation.Refused.Unlisted(check)) =>
        Outcome.Failed(
          s"$run was not started: its check `${check.written}` is not a command its kind of " +
            "run may run."
        )
      case OverDailyCap =>
        Outcome.Failed(s"$run was not started: today's spending limit is reached.")
      case OverLimit(most) =>
        Outcome.Failed(
          s"No run was started: you have already started $most runs while replying to this " +
            "message, the most allowed."
        )
      // A status of a run that is not the caller's, or not there: told why, in words a person
      // may be shown, as a run of another's and no run at all are told alike.
      case Unspawned(why) if status.nonEmpty =>
        Outcome.Failed(
          s"There is no run ${status.fold("")(written)} to report: $why."
        )
      // A turn is offered no delegate in a direct message's room, nor held to a spend cap;
      // whatever else kept it from starting is journaled, never shown.
      case Refused(Delegation.Refused.Direct(_)) | Refused(Delegation.Refused.OverCap(_, _, _)) |
          Unspawned(_) =>
        Outcome.Failed(
          s"$run could not be started. Do the task yourself, or say it could not be done."
        )
      case Waiting(_, waited) =>
        Outcome.Failed(
          s"$run has not started yet: it has waited ${age(waited)} for its machine. Starting " +
            "it again would start a second run."
        )
      case Unanswered(_) =>
        Outcome.Failed(
          s"$run has not finished yet, so this call has no reply. It may still be working; " +
            "starting it again would start a second run."
        )
      case Failed(_, why) =>
        Outcome.Failed(
          (s"$run ended without a reply${because(why)}." +: status.toVector.map(_ =>
            "If it committed anything, its work so far is on its branch."
          )).mkString(" ")
        )
      case Unread(_) =>
        Outcome.Failed(s"$run ended without a reply.")
    }
  }

  /** What follows "ended without a reply" for `why`: a clause in grit's own words for a turn
    * that failed, nothing for any other.
    */
  private def because(why: Why): String = why match {
    case Why.Failed(kind) =>
      val clause = kind match {
        case FailureKind.Assembly => "grit could not draw its context window"
        case FailureKind.Model => "its model call failed"
        case FailureKind.Store => "grit could not read or write its records"
        case FailureKind.ToolsChanged =>
          "its tools changed while it ran, as a redeploy can change them"
        case FailureKind.Uncleared =>
          "no model this deployment uses is cleared for its conversation"
        case FailureKind.OutOfOutput =>
          "the model's output ran out on thinking. Give it a smaller task; the same brief is " +
            "likely to run out again"
        case FailureKind.Undeclared => "its type is not declared in this deployment"
        case FailureKind.OverCap => "it reached its spend cap"
      }
      s": $clause"
    case Why.Unfinished | Why.Silent | Why.Unworded | Why.Unreadable => ""
  }

  /** `waited` in seconds under two minutes, else in whole minutes. */
  private def age(waited: FiniteDuration): String = {
    def count(n: Long, unit: String) = if (n == 1) s"1 $unit" else s"$n ${unit}s"
    if (waited < 2.minutes) count(waited.toSeconds, "second") else count(waited.toMinutes, "minute")
  }

  /** What a call's result is believed at when its run replied `reply` and grit read `branch`:
    * no higher than the reply, nor than [[Integrity.Member]], as a coding tool's result is,
    * when it holds a branch; [[Integrity.Authority]], grit's own words, when it holds neither.
    */
  def believedAt(reply: Option[Tainted[String]], branch: Option[BranchState]): Integrity =
    reply
      .fold(Integrity.Authority)(_.integrity)
      .meet(if (branch.isEmpty) Integrity.Authority else Integrity.Member)

  /** `reply`, a run's own words, fenced so it cannot close its fence. */
  private def fenced(reply: Tainted[String]): String =
    Fenced.in(Tag.Reply, Trusted.asIs(reply).extract).rendered

  /** What grit read of `b`, each piece from its copy fenced as a tool's output under the
    * command that reads it, then the command that shows its whole change and its check's
    * verdict.
    */
  private def branched(b: BranchState): String = {
    val diff = b.diff.fold(
      Vector(
        s"Its work is on the branch ${b.branch}; how it differs from the default branch could " +
          "not be read."
      )
    ) { d =>
      val stat =
        if (d.stat.isEmpty) Vector(s"No file git tracks differs from ${d.base}.")
        else
          Vector(
            s"How it differs from ${d.base}, committed or not:",
            Fenced.toolOutput(s"git diff --stat ${d.base}...${b.branch}", d.stat).rendered
          )
      val more = if (d.more > 0) Vector(s"… and ${d.more} more") else Vector.empty
      val untracked =
        if (d.untracked.isEmpty) Vector.empty
        else
          Vector(
            "The files git does not track yet:",
            Fenced
              .toolOutput(
                "git ls-files --others --exclude-standard",
                (d.untracked ++ more).mkString("\n")
              )
              .rendered
          )
      (s"Its work is on the branch ${b.branch}." +: stat) ++ untracked :+
        s"See its whole change with `git diff ${d.base}...${b.branch}`."
    }
    (diff ++ b.accepted.toVector.flatMap(verdict)).mkString("\n")
  }

  /** What a check came to, its output fenced under its command when it failed. */
  private def verdict(a: Acceptance): Vector[String] = a match {
    case Acceptance.Passed => Vector("Its check passed.")
    case Acceptance.Failed(f) =>
      val how = f.exit.fold(
        s"Its check `${f.command.text}` ran past ${Acceptance.Longest.toMinutes} minutes and " +
          "was stopped. Its output ends:"
      )(code => s"Its check `${f.command.text}` failed with exit code $code. Its output ends:")
      Vector(how, Fenced.toolOutput(f.command.text, f.tail).rendered)
    case Acceptance.Unrun(why) => Vector(s"Its check was not run: $why")
  }
}
