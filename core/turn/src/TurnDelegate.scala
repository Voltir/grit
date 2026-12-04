package grit.turn

import grit.act.phase.Spawning
import grit.core.act.Delegated
import grit.core.agent.Subagent
import grit.core.id.AgentType
import grit.core.inbox.SpawnInbox
import grit.core.place.{Service, WorkName}
import grit.core.store.WentOn
import grit.core.tool.{Args, ArgsError, Delegate, Field, Hosted, Tool, ToolName, ToolSpec}
import grit.core.visibility.Integrity

/** The `delegate` tool, which hands one task to a run of a type the deployment declares, a child
  * turn its turn starts and waits for ([[Spawning.spawn]]), or sends findings back to a run its
  * conversation started, as that run's next turn ([[Spawning.sendBack]]). Its words call that
  * child a run, and what it gives back a reply.
  */
object TurnDelegate {

  /** The tool's name. */
  val Name: ToolName = ToolName("delegate")

  /** The tool, offered over `subagents`' types; `None` when `subagents` declares none. A call
    * gives an `agent` and a `task`, or a `run` and its `findings`; one giving both, or neither,
    * is refused unrun, as is one whose `agent` names no type of `subagents`, whose `task` is
    * blank, or whose findings [[WentOn.Findings.of]] refuses.
    */
  def tool(subagents: Spawnable): Option[Tool.Offered] =
    spec(subagents).map(s =>
      // Shown as its run's type or name, after the tool's name: as [[shown]] writes it.
      Hosted.delegating(s, (d: Delegate) => shown(d))(identity)
    )

  /** A call of the tool, in one line, as a transcript shows it ([[grit.core.tool.Bound.shown]]):
    * the tool's name, then the type of the run it starts or the name of the run it sends
    * findings back to.
    */
  def shown(asked: Delegate): String = asked match {
    case Delegate.Start(agent, _) => s"${ToolName.value(Name)} ${AgentType.value(agent)}"
    case Delegate.SendBack(run, _) => s"${ToolName.value(Name)} ${WorkName.value(run)}"
  }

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

  private def spec(subagents: Spawnable): Option[ToolSpec[Delegate]] = {
    val types = subagents.byType.toVector.sortBy((a, _) => AgentType.value(a))
    types.headOption.map { (first, _) =>
      val kinds = types.map((a, c) => line(a, c.subagent))
      val agent = Field.oneOf(
        ("Which kind of run:" +: kinds).mkString("\n"),
        AgentType.value(first),
        types.drop(1).map((a, _) => AgentType.value(a))*
      )
      val task = Field.text("The task, whole: the run reads nothing else.")
      val run = Field.text("A run you started in this conversation, by the name its reply gave.")
      val findings =
        Field.text("With `run`: what must change. It goes back to that run as its next turn.")
      ToolSpec(
        Name,
        "Start a run of one of the kinds listed under agent on one task, and wait for its " +
          "reply, which comes back as this call's result. The run sees nothing of this " +
          "conversation, only the task you write, so say everything it needs: what to do, " +
          "what to reply with, and what it must know. Its reply comes back inside <reply> " +
          s"tags. You can start at most ${Spawning.PerTurn} runs while replying to one " +
          "message. To send a run that has replied what must change, give run and findings " +
          "instead of agent and task: it works on them as its next turn, and its reply comes " +
          s"back the same way; a run takes at most ${SpawnInbox.Turns} turns in all.",
        Args
          .of(
            (
              agent = agent.optional,
              task = task.optional,
              run = run.optional,
              findings = findings.optional
            )
          )
          .refine(a => {
            // A blank text is no text given: only the fields of one shape may be filled.
            def filled(text: Option[String]) = text.map(_.trim).filter(_.nonEmpty)
            val starts = a.agent.nonEmpty || filled(a.task).nonEmpty
            val reviews = filled(a.run).nonEmpty || filled(a.findings).nonEmpty
            if (starts == reviews) Left(ArgsError.Refused("run", Shapes))
            else if (starts)
              for {
                name <- a.agent.toRight(ArgsError.Missing("agent", agent.accepts))
                kind <- AgentType.of(name).left.map(ArgsError.Refused("agent", _))
                brief <- filled(a.task).toRight(ArgsError.Missing("task", task.accepts))
              } yield Delegate.Start(kind, brief)
            else
              for {
                name <- filled(a.run).toRight(ArgsError.Missing("run", run.accepts))
                work <- WorkName.of(name).left.map(ArgsError.Refused("run", _))
                text <- a.findings.toRight(ArgsError.Missing("findings", findings.accepts))
                said <- WentOn.Findings.of(text).left.map(ArgsError.Refused("findings", _))
              } yield Delegate.SendBack(work, said)
          })
      )
    }
  }

  /** Why a call giving both shapes, or neither, is refused. */
  private val Shapes: String = "give a run and its findings, or an agent and a task, not both"

  /** What a run of `agent`, typed as `as`, does, in one line. */
  private def line(agent: AgentType, as: Subagent): String = {
    def reads(services: Vector[Service]) =
      if (services.isEmpty) "reads no outside service"
      else s"reads ${services.map(_.name).mkString(", ")}"
    as.tools match {
      case Subagent.Tools.Coding(_, repository, _) => Delegated.codingKind(agent, repository)
      case Subagent.Tools.Services(services) => s"${AgentType.value(agent)}: ${reads(services)}"
    }
  }
}
