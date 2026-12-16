package grit.commands.routes

import scala.concurrent.duration.*

import grit.commands.caller.Callers
import grit.commands.declare.OwnCommand
import grit.core.act.{Delegated, Delegation}
import grit.core.agent.WorkBrief
import grit.core.edge.{CommandError, EdgeContracts, ScriptedCommands}
import grit.core.either.Got.got
import grit.core.flow.TestTainted
import grit.core.host.Argv
import grit.core.id.{AgentType, ConversationId, TurnRef, TurnSeq}
import grit.core.inbox.{InboxError, NextTurn}
import grit.core.message.Cost
import grit.core.place.{Repository, WorkName}
import grit.core.plugin.CommandOutcome
import grit.core.store.{Origin, WentOn}
import grit.core.tool.ToolName
import grit.core.visibility.Integrity
import grit.edge.http.Verb

import utest.*
import RouteFixtures.*

/** `POST /mcp`: the offered commands as MCP tools, each call run as `/command` runs it. */
object McpRouteTests extends TestSuite {

  private def answering(name: ToolName, args: ujson.Value) = ToolName.value(name) match {
    case "done" => Right(CommandOutcome.Done(s"did ${args("text").str}"))
    case "look" => Right(CommandOutcome.Done("looked"))
    case _ => Left(CommandError.Unavailable("unreached"))
  }

  private def offered: ScriptedCommands =
    scripted(Vector(listed("done", reads = false), listed("look", reads = true)))(answering)

  /** `method` with `params` posted to `/mcp` in 2025-11-25: the answer's status and JSON body. */
  private def rpc(r: Routes^, method: String, params: ujson.Obj): (Status, ujson.Value) = {
    val body =
      ujson.write(ujson.Obj("jsonrpc" -> "2.0", "id" -> 7, "method" -> method, "params" -> params))
    val headers = Vector(
      "Host" -> "localhost:7317",
      "Content-Type" -> "application/json",
      "MCP-Protocol-Version" -> "2025-11-25"
    )
    val got = r.answer(request(Verb.Post, "/mcp", body, headers))
    (got.status, scala.util.Try(ujson.read(got.body)).getOrElse(ujson.Str(got.body)))
  }

  private type Status = grit.edge.http.Status

  /** A call's result: its text and whether it is an error; or the JSON-RPC error's message. */
  private def called(answer: (Status, ujson.Value)): Either[String, (String, Boolean)] =
    answer._2.objOpt.flatMap(_.get("result")) match {
      case Some(result) =>
        Right((result("content").arr.head("text").str, result("isError").bool))
      case None =>
        Left(answer._2.objOpt.flatMap(_.get("error")).fold(answer._2.toString)(_("message").str))
    }

  private val coder = got(AgentType.of("coder"))
  private val fixTypo: Origin.Work =
    Origin.Work(got(Repository.of("scratch")), got(WorkName.of("fix-typo")))

  /** Spawns coding as `coder` in `scratch` and `fixer` in `tools`, answering as told. */
  private def spawning(
      onStart: Either[Delegated & Delegated.Unstarted, Origin.Work] = Right(fixTypo),
      onStatus: Delegated = Delegated.Unspawned("unasked"),
      onSentBack: Either[InboxError, NextTurn] = Right(NextTurn.Running)
  ): ScriptedSpawns =
    new ScriptedSpawns(
      Vector(
        coder -> got(Repository.of("scratch")),
        got(AgentType.of("fixer")) -> got(Repository.of("tools"))
      ),
      onStart,
      onStatus,
      onSentBack
    )

  /** `delegate`'s arguments asking a `coder` run on a task with a check and a name. */
  private val Delegating = ujson.Obj(
    "agent" -> "coder",
    "task" -> "  Fix the typo. ",
    "check" -> ujson.Arr("git", "status"),
    "run" -> "fix-typo"
  )

  private def delegated(r: Routes^, args: ujson.Obj, name: String = "delegate") =
    called(rpc(r, "tools/call", ujson.Obj("name" -> name, "arguments" -> args)))

  /** `delegate_findings`'s arguments sending findings to the run `Delegate` named. */
  private val Finding = ujson.Obj(
    "run" -> "scratch/fix-typo",
    "findings" -> "Add a test for the typo."
  )

  private def findings(r: Routes^, args: ujson.Obj) =
    delegated(r, args, "delegate_findings")

  private def found(text: String): WentOn.Findings =
    WentOn.Findings.of(text).fold(e => throw new java.lang.AssertionError(e), identity)

  private def call(r: Routes^, name: String) =
    called(
      rpc(r, "tools/call", ujson.Obj("name" -> name, "arguments" -> ujson.Obj("text" -> "it")))
    )

  val tests = Tests {
    test("tools/list lists each offered command with whether it only reads, an added one not") {
      val added =
        OwnCommand.added(ToolName("hello"), Integrity.Member, (ran, a) => ran(ToolName("done"), a))
      val (_, listed) = rpc(routed(offered, own = Vector(added)), "tools/list", ujson.Obj())
      listed.objOpt
        .flatMap(_.get("result"))
        .fold(Vector.empty[(String, Boolean)])(
          _("tools").arr.toVector.map(t => (t("name").str, t("annotations")("readOnlyHint").bool))
        ) ==>
        Vector(("done", false), ("look", true))
    }

    test(
      "tools/call answers the command's text; a refusal is an error; an unknown or added name no tool"
    ) {
      val commands =
        scripted(Vector(listed("done", reads = false), listed("refuse", reads = false))) {
          (name, args) =>
            if (ToolName.value(name) == "done")
              Right(CommandOutcome.Done(s"did ${args("text").str}"))
            else Right(CommandOutcome.Refused("not today"))
        }
      val added =
        OwnCommand.added(ToolName("hello"), Integrity.Member, (ran, a) => ran(ToolName("done"), a))
      val r = routed(commands, own = Vector(added))
      Vector(call(r, "done"), call(r, "refuse"), call(r, "hello"), call(r, "absent")) ==> Vector(
        Right(("did it", false)),
        Right(("not today", true)),
        Left("no tool is named hello"),
        Left("no tool is named absent")
      )
    }

    test("tools/call goes through a guard: below its least nothing runs, at it the guard runs") {
      val strict = offered
      val above = OwnCommand.guarding(
        ToolName("done"),
        Integrity.Authority,
        (ran, a) => ran(ToolName("done"), a)
      )
      val kept = offered
      val at = OwnCommand.guarding(
        ToolName("done"),
        Integrity.Member,
        (ran, _) => ran(ToolName("done"), ujson.Obj("text" -> "guarded"))
      )
      (
        call(routed(strict, own = Vector(above)), "done"),
        call(routed(kept, own = Vector(at)), "done")
      ) ==> (
        Right(("done is given only by a caller believed at authority", true)),
        Right(("did guarded", false))
      )
      (strict.ran.size, kept.ran.size) ==> (0, 1)
    }

    test(
      "tools/list lists the offered commands, then delegate, delegate_status and delegate_findings, pinning delegate's and delegate_status's wire forms, delegate_status alone reading"
    ) {
      val (_, listed) = rpc(routed(offered, spawns = spawning()), "tools/list", ujson.Obj())
      val tools = listed("result")("tools").arr.toVector
      // The tools' wire form, which an outside harness and its model read: pinned whole. The
      // findings tool is pinned by its own test.
      (tools.map(_("name").str), tools.drop(2).take(2).map(ujson.write(_))) ==> (
        Vector("done", "look", "delegate", "delegate_status", "delegate_findings"),
        Vector(
          """{"name":"delegate","description":"Start one of grit's coding runs on a task, in its own copy of the repository and on a branch of its own, and answer at once with the run's name. The run sees only the task you write, so say everything it needs. Ask delegate_status for its reply.","inputSchema":{"type":"object","additionalProperties":false,"required":["agent","task"],"properties":{"agent":{"type":"string","enum":["coder","fixer"],"description":"Which kind of run:\ncoder: writes code in the repository scratch\nfixer: writes code in the repository tools"},"task":{"type":"string","description":"The task, whole: the run reads nothing else."},"check":{"type":"array","items":{"type":"string"},"description":"A command, as its words, that grit runs in the run's copy after each of its turns, which must pass; it must be one the run's own commands allow."},"run":{"type":"string","description":"A name for the run, as a branch name's last part: lower-case letters, digits and -; by default one is made from the task."}}},"annotations":{"readOnlyHint":false}}""",
          """{"name":"delegate_status","description":"How a run stands: waiting for its machine to start it, and for how long; still working; or its reply, its branch, how that differs from the default branch, its check's verdict and its cost. Read its change with the git command given.","inputSchema":{"type":"object","additionalProperties":false,"required":["run"],"properties":{"run":{"type":"string","description":"The run, as delegate answered it: <repository>/<run>."},"within":{"type":"integer","minimum":0,"maximum":50,"description":"Seconds to wait for its turn to end; 45 when not given."}}},"annotations":{"readOnlyHint":true}}"""
        )
      )
    }

    test("tools/list lists delegate_findings after delegate_status, its text pinned whole") {
      val (_, listed) = rpc(routed(offered, spawns = spawning()), "tools/list", ujson.Obj())
      listed("result")("tools").arr.toVector
        .filter(_("name").str == "delegate_findings")
        .map(ujson.write(_)) ==>
        Vector(
          """{"name":"delegate_findings","description":"Send findings to a run that has ended, as its next turn on the same branch and copy; it answers at once, and delegate_status gives the new reply. A run takes at most 6 turns.","inputSchema":{"type":"object","additionalProperties":false,"required":["run","findings"],"properties":{"run":{"type":"string","description":"The run, as delegate answered it."},"findings":{"type":"string","description":"What must change, each finding specific enough to check: the run reads these and nothing else of your review."}}},"annotations":{"readOnlyHint":false}}"""
        )
    }

    test("tools/list lists no delegation tool where no coding type is") {
      val (_, listed) = rpc(routed(offered), "tools/list", ujson.Obj())
      listed("result")("tools").arr.toVector.map(_("name").str) ==> Vector("done", "look")
    }

    test("a caller believed below member is refused either tool, nothing started or asked") {
      val spawns = spawning()
      val r =
        routed(spawns = spawns, callers = Callers.owner(Owner.copy(believed = Integrity.Outside)))
      (
        delegated(r, Delegating),
        delegated(r, ujson.Obj("run" -> "scratch/fix-typo"), "delegate_status"),
        findings(r, Finding)
      ) ==> (
        Right(("delegate is given only by a caller believed at member", true)),
        Right(("delegate_status is given only by a caller believed at member", true)),
        Right(("delegate_findings is given only by a caller believed at member", true))
      )
      (spawns.started, spawns.asked, spawns.sentBacks) ==> (
        Vector.empty,
        Vector.empty,
        Vector.empty
      )
    }

    test(
      "delegate_findings starts the run's next turn as its caller asks, and answers its name"
    ) {
      val turn = TurnRef(ConversationId("run"), TurnSeq(2))
      val spawns = spawning(onSentBack = Right(NextTurn.Started(turn)))
      findings(routed(spawns = spawns, callers = Callers.owner(Own)), Finding) ==>
        Right(
          ("scratch/fix-typo has begun its next turn: delegate_status gives its reply.", false)
        )
      spawns.sentBacks ==> Vector(
        ScriptedSpawns.SendBack(
          Own.account,
          Integrity.Authority,
          fixTypo,
          found("Add a test for the typo.")
        )
      )
    }

    test(
      "delegate_findings tells a run still working to be sent findings once it has replied, and one that has had its six turns that it takes no more"
    ) {
      def told(onSentBack: Either[InboxError, NextTurn]) =
        findings(routed(spawns = spawning(onSentBack = onSentBack)), Finding)
      (
        told(Right(NextTurn.Running)),
        told(Right(NextTurn.Spent(grit.core.inbox.SpawnInbox.Turns)))
      ) ==> (
        Right(("scratch/fix-typo is still working; send findings once it has replied.", true)),
        Right(("scratch/fix-typo has had its 6 turns; it takes no more.", true))
      )
    }

    test(
      "delegate_findings refuses blank findings, findings over the bound, and a name that is not a run, unrun"
    ) {
      val spawns = spawning(onSentBack = Right(NextTurn.Running))
      val r = routed(spawns = spawns)
      val over = "f" * (WentOn.TailBytes + 1)
      (
        findings(r, ujson.Obj("run" -> "scratch/fix-typo", "findings" -> "  ")),
        findings(r, ujson.Obj("run" -> "scratch/fix-typo", "findings" -> over)),
        findings(r, ujson.Obj("run" -> "fix-typo", "findings" -> "Do it.")),
        findings(r, ujson.Obj("run" -> "scratch/fix-typo", "findings" -> "Do it.", "why" -> "x"))
      ) ==> (
        Right(("findings: the findings are empty", true)),
        Right((s"findings: the findings are over ${WentOn.TailBytes} bytes", true)),
        Right(("`fix-typo` is not a run as delegate answers one, <repository>/<run>.", true)),
        Right(("why: not an argument of delegate_findings", true))
      )
      spawns.sentBacks ==> Vector.empty
    }

    test(
      "delegate starts the run asked, as its caller is believed, and answers <repository>/<run>"
    ) {
      val spawns = spawning()
      delegated(routed(spawns = spawns, callers = Callers.owner(Own)), Delegating) ==>
        Right(("scratch/fix-typo", false))
      spawns.started ==> Vector(
        ScriptedSpawns.Start(
          Own.account,
          Integrity.Authority,
          WorkBrief(coder, fixTypo.work, "Fix the typo.", Some(got(Argv.of("git", "status"))))
        )
      )
    }

    test(
      "delegate with no run names it for its caller's account and task: the same task again is the same run, another task or another account's another"
    ) {
      val spawns = spawning()
      val r = routed(spawns = spawns)
      val stranger = Owner.copy(account = EdgeContracts.Stranger)
      val theirs = routed(spawns = spawns, callers = Callers.owner(stranger))
      val _ = delegated(r, ujson.Obj("agent" -> "coder", "task" -> "Fix it."))
      val _ = delegated(r, ujson.Obj("agent" -> "coder", "task" -> " Fix it. "))
      val _ = delegated(r, ujson.Obj("agent" -> "coder", "task" -> "Fix that."))
      val _ = delegated(theirs, ujson.Obj("agent" -> "coder", "task" -> "Fix it."))
      spawns.started.map(_.asked.name) match {
        case Vector(first, again, other, strangers) =>
          (first == again, Set(first, other, strangers).size) ==> (true, 3)
        case names => names ==> Vector("four runs")
      }
    }

    test("delegate's arguments that do not read are refused unrun, saying why") {
      val spawns = spawning()
      val r = routed(spawns = spawns)
      (
        delegated(r, ujson.Obj("agent" -> "coder", "task" -> "  ")),
        delegated(r, ujson.Obj("agent" -> "coder", "task" -> "Fix it.", "run" -> "Fix It")),
        delegated(r, ujson.Obj("agent" -> "coder", "task" -> "Fix it.", "check" -> ujson.Arr())),
        delegated(r, ujson.Obj("agent" -> "coder", "task" -> "Fix it.", "branch" -> "main"))
      ) ==> (
        Right(("task: give the task, not blank", true)),
        Right(
          (
            "run: a run of work's name holds 'F', not a lowercase letter, a digit or '-': Fix It",
            true
          )
        ),
        Right(("check: a command has no words", true)),
        Right(("branch: not an argument of delegate", true))
      )
      spawns.started ==> Vector.empty
    }

    test("a refused start answers what said tells of it") {
      val unlisted = got(Argv.of("git", "push"))
      val r = routed(spawns =
        spawning(onStart = Left(new Delegated.Refused(Delegation.Refused.Unlisted(unlisted))))
      )
      delegated(r, Delegating) ==> Right(
        (
          "The coder run was not started: its check `git push` is not a command its kind of run " +
            "may run.",
          true
        )
      )
    }

    test(
      "delegate_status waits between 0 and 50 seconds, under Claude Code's 60-second wait for a first byte, 45 when not given"
    ) {
      val spawns = spawning()
      val r = routed(spawns = spawns)
      def status(within: Option[Int]) = delegated(
        r,
        ujson.Obj.from(
          Vector("run" -> ujson.Str("scratch/fix-typo")) ++ within.map(w =>
            "within" -> ujson.Num(w)
          )
        ),
        "delegate_status"
      )
      val _ = (status(Some(-5)), status(Some(300)), status(None), status(Some(7)))
      spawns.asked ==> Vector(
        (Owner.account, fixTypo, 0.seconds),
        (Owner.account, fixTypo, 50.seconds),
        (Owner.account, fixTypo, 45.seconds),
        (Owner.account, fixTypo, 7.seconds)
      )
    }

    test(
      "delegate_status tells what said tells of a status: waiting with its age, a reply, no run"
    ) {
      def stood(d: Delegated) =
        delegated(
          routed(spawns = spawning(onStatus = d)),
          ujson.Obj("run" -> "scratch/fix-typo"),
          "delegate_status"
        )
      val turn = TurnRef(ConversationId("run"), TurnSeq.First)
      val reply = TestTainted.at("Fixed.", Integrity.Member)
      (
        stood(Delegated.Waiting(turn, 45.seconds)),
        stood(Delegated.Replied(turn, reply, Cost.AtLeast(BigDecimal(0)), None)),
        stood(Delegated.Unspawned("no run of that name is yours"))
      ) ==> (
        Right(
          (
            "The run scratch/fix-typo has not started yet: it has waited 45 seconds for its " +
              "machine. Starting it again would start a second run.",
            true
          )
        ),
        Right(("The run scratch/fix-typo replied:\n<reply>\nFixed.\n</reply>", false)),
        Right(("There is no run scratch/fix-typo to report: no run of that name is yours.", true))
      )
    }

    test("a run not written <repository>/<run> is a failure, nothing asked") {
      val spawns = spawning()
      val r = routed(spawns = spawns)
      (
        delegated(r, ujson.Obj("run" -> "fix-typo"), "delegate_status"),
        delegated(r, ujson.Obj("run" -> "scratch/Fix"), "delegate_status")
      ) ==> (
        Right(("`fix-typo` is not a run as delegate answers one, <repository>/<run>.", true)),
        Right(("`scratch/Fix` is not a run as delegate answers one, <repository>/<run>.", true))
      )
      spawns.asked ==> Vector.empty
    }
  }
}
