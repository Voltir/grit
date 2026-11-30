package grit.turn

import grit.act.phase.Spawning
import grit.core.act.Delegated
import grit.core.agent.Subagent
import grit.core.id.AgentType
import grit.core.place.Service
import grit.core.tool.{Args, ArgsError, Field, Hosted, Tool, ToolName, ToolSpec}
import grit.core.visibility.Integrity

/** The `delegate` tool, which hands one task to a run of a type the deployment declares, a child
  * turn its turn starts and waits for ([[Spawning.spawn]]). Its words call that child a run, and
  * what it gives back a reply.
  */
object TurnDelegate {

  /** The tool's name. */
  val Name: ToolName = ToolName("delegate")

  /** The tool, offered over `subagents`' types: its `agent` must name one of them and its `task`
    * is not blank, else the call is refused unrun; `None` when `subagents` declares none.
    */
  def tool(subagents: Spawnable): Option[Tool.Offered] =
    spec(subagents).map(s =>
      // Shown as its run's type, after the tool's name: as [[shown]] writes it.
      Hosted.delegating(s, (a: (AgentType, String)) => AgentType.value(a._1))(identity)
    )

  /** A call of the tool handing its task to a run of `agent`, in one line, as a transcript
    * shows it ([[grit.core.tool.Bound.shown]]).
    */
  def shown(agent: AgentType): String = s"${ToolName.value(Name)} ${AgentType.value(agent)}"

  /** The integrity a call's result is kept at when its run came to `came`: what
    * [[Delegated.said]] believes it at, met with `level`, the turn's; `level` when no reply
    * came.
    */
  def believed(came: Delegated, level: Integrity): Integrity =
    came match {
      case Delegated.Replied(_, reply, _, branch) =>
        Delegated.believedAt(Some(reply), branch).meet(level)
      case Delegated.Limited(_, reply, _, branch) => Delegated.believedAt(reply, branch).meet(level)
      case _ => level
    }

  private def spec(subagents: Spawnable): Option[ToolSpec[(AgentType, String)]] = {
    val types = subagents.byType.toVector.sortBy((a, _) => AgentType.value(a))
    types.headOption.map { (first, _) =>
      val kinds = types.map((a, c) => line(a, c.subagent))
      val agent = Field.oneOf(
        ("Which kind of run:" +: kinds).mkString("\n"),
        AgentType.value(first),
        types.drop(1).map((a, _) => AgentType.value(a))*
      )
      val task = Field.text("The task, whole: the run reads nothing else.")
      ToolSpec(
        Name,
        "Start a run of one of the kinds listed under agent on one task, and wait for its " +
          "reply, which comes back as this call's result. The run sees nothing of this " +
          "conversation, only the task you write, so say everything it needs: what to do, " +
          "what to reply with, and what it must know. Its reply comes back inside <reply> " +
          s"tags. You can start at most ${Spawning.PerTurn} runs while replying to one " +
          "message.",
        Args
          .of((agent = agent, task = task))
          .refine(a =>
            for {
              kind <- AgentType.of(a.agent).left.map(ArgsError.Refused("agent", _))
              brief <- Option(a.task.trim)
                .filter(_.nonEmpty)
                .toRight(ArgsError.Missing("task", task.accepts))
            } yield (kind, brief)
          )
      )
    }
  }

  /** What a run of `agent`, typed as `as`, does, in one line. */
  private def line(agent: AgentType, as: Subagent): String = {
    def reads(services: Vector[Service]) =
      if (services.isEmpty) "reads no outside service"
      else s"reads ${services.map(_.name).mkString(", ")}"
    val does = as.tools match {
      case Subagent.Tools.Coding(_, repository, _) =>
        s"writes code in the repository ${repository.name}"
      case Subagent.Tools.Services(services) => reads(services)
    }
    s"${AgentType.value(agent)}: $does"
  }
}
