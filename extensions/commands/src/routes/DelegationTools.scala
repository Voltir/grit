package grit.commands.routes

import scala.concurrent.duration.*

import grit.commands.caller.Caller
import grit.core.act.Delegated
import grit.core.agent.WorkBrief
import grit.core.edge.{EdgeSpawns, EdgeWatch}
import grit.core.host.Argv
import grit.core.id.AgentType
import grit.core.identity.Account
import grit.core.inbox.{InboxError, NextTurn, SpawnInbox}
import grit.core.place.{Repository, WorkName}
import grit.core.provider.ToolSchema
import grit.core.store.{Origin, PayloadJson, WentOn}
import grit.core.tool.{Outcome, ToolName}
import grit.core.visibility.Integrity
import grit.mcp.wire.{CallResult, McpTool}

/** `/mcp`'s three tools over an edge's coding runs: `delegate` starts one, `delegate_status` tells
  * how one stands, `delegate_findings` sends a reviewer's findings back to one that has ended,
  * each refused to a caller believed below [[Integrity.Member]], as an own command's `least`
  * refuses one.
  */
private[commands] object DelegationTools {

  val Delegate: ToolName = ToolName("delegate")
  val Status: ToolName = ToolName("delegate_status")
  val Findings: ToolName = ToolName("delegate_findings")

  /** All three tools' names, which no offered command may take. */
  val Names: Set[ToolName] = Set(Delegate, Status, Findings)

  /** All three tools as `tools/list` lists them, `delegate_status` alone reading, or why not
    * ([[McpTool.described]]); none when `coding` is empty, as no `agent` could then be named.
    */
  def listed(coding: Vector[(AgentType, Repository)]): Either[String, Vector[ujson.Obj]] =
    if (coding.isEmpty) Right(Vector.empty)
    else
      for {
        delegate <- McpTool.described(
          ToolSchema(ToolName.value(Delegate), Does, delegating(coding)),
          false
        )
        status <- McpTool.described(ToolSchema(ToolName.value(Status), Stands, Standing), true)
        findings <- McpTool.described(
          ToolSchema(ToolName.value(Findings), Sends, Sending),
          false
        )
      } yield Vector(delegate, status, findings)

  /** What `name` came to, called by `caller` with `args` over `spawns`; `None` for a name neither
    * tool has.
    */
  def called(
      spawns: EdgeSpawns,
      caller: Caller,
      name: ToolName,
      args: ujson.Obj
  ): Option[CallResult] =
    Option.when(Names(name)) {
      if (!caller.believed.dominates(Integrity.Member))
        RouteReply.call(RouteReply.below(name, Integrity.Member))
      else if (name == Delegate) delegate(spawns, caller, args)
      else if (name == Status) status(spawns, caller, args)
      else sendBack(spawns, caller, args)
    }

  private def delegate(spawns: EdgeSpawns, caller: Caller, args: ujson.Obj): CallResult =
    (for {
      _ <- only(args, Delegate, Set("agent", "task", "check", "run"))
      agent <- args.value
        .get("agent")
        .flatMap(_.strOpt)
        .toRight("agent: give one of the kinds listed")
        .flatMap(AgentType.of(_).left.map(why => s"agent: $why"))
      task <- args.value
        .get("task")
        .flatMap(_.strOpt)
        .map(_.trim)
        .filter(_.nonEmpty)
        .toRight("task: give the task, not blank")
      check <- args.value.get("check").fold(Right(None))(checkOf(_).map(Some(_)))
      // Unnamed, a run is named by its caller's account and its task: the same task again is
      // the same run.
      run <- args.value
        .get("run")
        .fold(Right(WorkName.named(s"${Account.written(caller.account)}\n$task")))(
          _.strOpt
            .toRight("give the run's name")
            .flatMap(WorkName.of)
            .left
            .map(why => s"run: $why")
        )
    } yield WorkBrief(agent, run, task, check)) match {
      case Left(why) => CallResult.BadArguments(why)
      case Right(asked) =>
        spawns.start(caller.account, caller.believed, asked) match {
          case Right(started) => CallResult.Done(Delegated.written(started))
          case Left(refused) => result(Delegated.said(asked.agent, refused))
        }
    }

  private def status(spawns: EdgeSpawns, caller: Caller, args: ujson.Obj): CallResult =
    (for {
      _ <- only(args, Status, Set("run", "within"))
      written <- args.value
        .get("run")
        .flatMap(_.strOpt)
        .toRight("run: give the run as delegate answered it")
      within <- args.value
        .get("within")
        .fold(Right(EdgeSpawns.Waited))(
          _.numOpt
            .filter(n => n.isWhole)
            .map(n => EdgeWatch.bounded(n.toLong.seconds, EdgeSpawns.Longest))
            .toRight("within: give a whole number of seconds")
        )
    } yield (written, within)) match {
      case Left(why) => CallResult.BadArguments(why)
      case Right((written, within)) =>
        runOf(written) match {
          case None =>
            CallResult.Failed(
              s"`$written` is not a run as delegate answers one, <repository>/<run>."
            )
          case Some(run) => result(Delegated.said(run, spawns.status(caller.account, run, within)))
        }
    }

  private def sendBack(spawns: EdgeSpawns, caller: Caller, args: ujson.Obj): CallResult =
    (for {
      _ <- only(args, Findings, Set("run", "findings"))
      written <- args.value
        .get("run")
        .flatMap(_.strOpt)
        .toRight("run: give the run as delegate answered it")
      found <- args.value
        .get("findings")
        .flatMap(_.strOpt)
        .toRight("findings: give what must change")
        .flatMap(WentOn.Findings.of(_).left.map(why => s"findings: $why"))
    } yield (written, found)) match {
      case Left(why) => CallResult.BadArguments(why)
      case Right((written, found)) =>
        runOf(written) match {
          case None =>
            CallResult.Failed(
              s"`$written` is not a run as delegate answers one, <repository>/<run>."
            )
          case Some(run) =>
            spawns.sentBack(caller.account, caller.believed, run, found) match {
              case Right(NextTurn.Started(_)) =>
                CallResult.Done(
                  s"${Delegated.written(run)} has begun its next turn: delegate_status gives " +
                    "its reply."
                )
              case Right(NextTurn.Running) =>
                CallResult.Failed(Delegated.stillWorking(Delegated.written(run)))
              case Right(NextTurn.Spent(turns)) =>
                CallResult.Failed(Delegated.hadTurns(Delegated.written(run), turns))
              case Left(InboxError.Invalid(why)) => CallResult.Failed(why)
              case Left(InboxError.NotAsker(_)) => CallResult.Failed(EdgeSpawns.NoRun)
              case Left(e) => CallResult.Failed(InboxError.told(e))
            }
        }
    }

  /** `args` when it names no argument outside `known`, else why not. */
  private def only(args: ujson.Obj, tool: ToolName, known: Set[String]): Either[String, Unit] =
    args.value.keys
      .find(k => !known(k))
      .fold(Right(()))(k => Left(s"$k: not an argument of ${ToolName.value(tool)}"))

  /** `words` as a command, read as a stored one is ([[PayloadJson.readArgv]]); `check: ` and why
    * when they are no command's words.
    */
  private def checkOf(words: ujson.Value): Either[String, Argv] =
    PayloadJson.readArgv(words).left.map(why => s"check: $why")

  /** `text` read as `<repository>/<run>`. */
  private def runOf(text: String): Option[Origin.Work] =
    text.split('/') match {
      case Array(repository, work) =>
        for {
          r <- Repository.of(repository).toOption
          w <- WorkName.of(work).toOption
        } yield Origin.Work(r, w)
      case _ => None
    }

  /** `said`'s outcome as a call's result: its text, an error unless it is `Done`. */
  private def result(said: Outcome): CallResult = said match {
    case Outcome.Done(text, _, _, _, _) => CallResult.Done(text)
    case Outcome.Failed(why) => CallResult.Failed(why)
    // `said` tells a run's coming to as `Done` or `Failed` alone.
    case Outcome.Declined(_) | Outcome.Unanswered | Outcome.Interrupted =>
      CallResult.Failed("the run's state could not be told")
  }

  private val Does =
    "Start one of grit's coding runs on a task, in its own copy of the repository and on a " +
      "branch of its own, and answer at once with the run's name. The run sees only the task " +
      "you write, so say everything it needs. Ask delegate_status for its reply."

  private val Stands =
    "How a run stands: waiting for its machine to start it, and for how long; still working; " +
      "or its reply, its branch, how that differs from the default branch, its check's verdict " +
      "and its cost. Read its change with the git command given."

  private val Sends =
    "Send findings to a run that has ended, as its next turn on the same branch and copy; it " +
      "answers at once, and delegate_status gives the new reply. A run takes at most " +
      s"${SpawnInbox.Turns} turns."

  private val Sending: ujson.Obj =
    ujson.Obj(
      "type" -> "object",
      "additionalProperties" -> false,
      "required" -> ujson.Arr("run", "findings"),
      "properties" -> ujson.Obj(
        "run" -> ujson.Obj(
          "type" -> "string",
          "description" -> "The run, as delegate answered it."
        ),
        "findings" -> ujson.Obj(
          "type" -> "string",
          "description" -> ("What must change, each finding specific enough to check: the run " +
            "reads these and nothing else of your review.")
        )
      )
    )

  private def delegating(coding: Vector[(AgentType, Repository)]): ujson.Obj =
    ujson.Obj(
      "type" -> "object",
      "additionalProperties" -> false,
      "required" -> ujson.Arr("agent", "task"),
      "properties" -> ujson.Obj(
        "agent" -> ujson.Obj(
          "type" -> "string",
          "enum" -> ujson.Arr.from(coding.map((a, _) => AgentType.value(a))),
          "description" -> ("Which kind of run:" +: coding.map(Delegated.codingKind))
            .mkString("\n")
        ),
        "task" -> ujson.Obj(
          "type" -> "string",
          "description" -> "The task, whole: the run reads nothing else."
        ),
        "check" -> ujson.Obj(
          "type" -> "array",
          "items" -> ujson.Obj("type" -> "string"),
          "description" -> ("A command, as its words, that grit runs in the run's copy after " +
            "each of its turns, which must pass; it must be one the run's own commands allow.")
        ),
        "run" -> ujson.Obj(
          "type" -> "string",
          "description" -> ("A name for the run, as a branch name's last part: lower-case " +
            "letters, digits and -; by default one is made from the task.")
        )
      )
    )

  private val Standing: ujson.Obj =
    ujson.Obj(
      "type" -> "object",
      "additionalProperties" -> false,
      "required" -> ujson.Arr("run"),
      "properties" -> ujson.Obj(
        "run" -> ujson.Obj(
          "type" -> "string",
          "description" -> "The run, as delegate answered it: <repository>/<run>."
        ),
        "within" -> ujson.Obj(
          "type" -> "integer",
          "minimum" -> 0,
          "maximum" -> ujson.Num(EdgeSpawns.Longest.toSeconds.toDouble),
          "description" -> s"Seconds to wait for its turn to end; ${EdgeSpawns.Waited.toSeconds} when not given."
        )
      )
    )
}
