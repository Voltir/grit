package grit.commands.routes

import scala.concurrent.duration.FiniteDuration

import grit.core.act.Delegated
import grit.core.edge.EdgeSpawns
import grit.core.host.Argv
import grit.core.id.AgentType
import grit.core.identity.Account
import grit.core.inbox.{InboxError, NextTurn}
import grit.core.place.{Repository, WorkName}
import grit.core.store.{Origin, WentOn}
import grit.core.visibility.Integrity

/** [[EdgeSpawns]] listing `coding`, each start answered `onStart`, each status `onStatus` and each
  * review `onReview`, every call recorded as asked. Its answers are the test's to choose, so it is
  * held to no spec.
  */
final class ScriptedSpawns(
    val coding: Vector[(AgentType, Repository)],
    onStart: Either[Delegated, Origin.Work],
    onStatus: Delegated,
    onReview: Either[InboxError, NextTurn] = Right(NextTurn.Running)
) extends EdgeSpawns {
  // Each replaced whole by `start`, `status` or `reviewed`, under this fake's lock, and read
  // whole by `started`, `asked` or `reviewed`; nothing else holds them.
  @caps.unsafe.untrackedCaptures
  private var starts: Vector[ScriptedSpawns.Start] = Vector.empty
  @caps.unsafe.untrackedCaptures
  private var statuses: Vector[(Account, Origin.Work, FiniteDuration)] = Vector.empty
  @caps.unsafe.untrackedCaptures
  private var reviews: Vector[ScriptedSpawns.Review] = Vector.empty

  /** Every start asked, first first. */
  def started: Vector[ScriptedSpawns.Start] = synchronized(starts)

  /** Every status asked, first first. */
  def asked: Vector[(Account, Origin.Work, FiniteDuration)] = synchronized(statuses)

  /** Every review asked, first first. */
  def reviewed: Vector[ScriptedSpawns.Review] = synchronized(reviews)

  def start(
      by: Account,
      believed: Integrity,
      agent: AgentType,
      brief: String,
      check: Option[Argv],
      run: Option[WorkName]
  ): Either[Delegated, Origin.Work] = synchronized {
    starts = starts :+ ScriptedSpawns.Start(by, believed, agent, brief, check, run)
    onStart
  }

  def status(by: Account, run: Origin.Work, within: FiniteDuration): Delegated = synchronized {
    statuses = statuses :+ (by, run, within)
    onStatus
  }

  def sentBack(
      by: Account,
      believed: Integrity,
      run: Origin.Work,
      findings: WentOn.Findings
  ): Either[InboxError, NextTurn] = synchronized {
    reviews = reviews :+ ScriptedSpawns.Review(by, believed, run, findings)
    onReview
  }
}

object ScriptedSpawns {

  /** One start, as it was asked. */
  final case class Start(
      by: Account,
      believed: Integrity,
      agent: AgentType,
      brief: String,
      check: Option[Argv],
      run: Option[WorkName]
  )

  /** One review, as it was asked. */
  final case class Review(
      by: Account,
      believed: Integrity,
      run: Origin.Work,
      findings: WentOn.Findings
  )
}
