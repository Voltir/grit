package grit.core.agent

import grit.core.host.Allowlist
import grit.core.id.AgentType
import grit.core.message.SpendCap
import grit.core.model.Ladder
import grit.core.persona.Persona
import grit.core.place.{Repository, Service}
import grit.core.visibility.Integrity

/** A kind of agent a turn may start for one task: the persona it is told it is, the tools it is
  * offered, the ladder its calls are pinned from by the catalog in force as its turn starts
  * ([[grit.core.model.Catalog.pinned]], met with routing's clearances, ADR 0031), the most one may
  * spend, the least integrity its brief must carry, and the most model calls each of its turns
  * may make. A deployment declares it.
  */
final case class Subagent private (
    agent: AgentType,
    persona: Persona,
    ladder: Ladder,
    tools: Subagent.Tools,
    spendCap: SpendCap,
    requires: Integrity,
    calls: Subagent.CallLimit
) extends caps.Pure

object Subagent {

  /** What it is offered besides `task_status`; never grit's conversing tools (ADR 0056). */
  enum Tools extends caps.Pure {

    /** The services it reaches by name. */
    case Services(services: Vector[Service])

    /** Those, and `repository`, worked in under `allowlist`. */
    case Coding(services: Vector[Service], repository: Repository, allowlist: Allowlist)
  }

  /** This subagent, or why not: `Coding` tools with `requires` short of
    * [[Integrity.WritesOut]].
    */
  def of(
      agent: AgentType,
      persona: Persona,
      ladder: Ladder,
      tools: Tools,
      spendCap: SpendCap,
      requires: Integrity,
      calls: CallLimit = CallLimit.Deployments
  ): Either[String, Subagent] = tools match {
    // A coding type pushes to a forge: its brief must be believed enough to write out of grit.
    case _: Tools.Coding if !requires.mayWriteOut =>
      Left(
        s"the coding subagent ${AgentType.value(agent)} must require at least " +
          s"${Integrity.shown(Integrity.WritesOut)}, not ${Integrity.shown(requires)}"
      )
    case _ => Right(Subagent(agent, persona, ladder, tools, spendCap, requires, calls))
  }

  /** The most model calls each turn of a run of a type may make, before its route's allotment
    * is laid over them.
    */
  sealed trait CallLimit extends caps.Pure derives CanEqual

  object CallLimit {

    /** The deployment's. */
    case object Deployments extends CallLimit

    final case class AtMost private[CallLimit] (calls: Int) extends CallLimit

    /** At most `calls`; `Left` under 2, which leaves no call with tools. */
    def of(calls: Int): Either[String, CallLimit] =
      Either.cond(calls >= 2, AtMost(calls), s"a type's call limit is at least 2 calls, not $calls")
  }
}
