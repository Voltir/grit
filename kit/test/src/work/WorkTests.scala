package grit.kit.work

import java.net.URI
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import grit.core.clock.{Clock, Fresh}
import grit.core.edge.Console
import grit.core.host.RemoteRepository.PullRequest
import grit.core.host.{
  Admissions,
  Argv,
  Branch,
  HostError,
  MachineName,
  Processes,
  RelPath,
  RemoteRepository
}
import grit.core.id.{ConversationId, EntryId, EntrySeq, SourceId, ToolCallId, TurnSeq, WorkflowId}
import grit.core.inbox.TurnEnding
import grit.core.message.{AssistantBlock, Message}
import grit.core.place.{BranchPrefix, Directory, Place, Repository, WorkName}
import grit.core.store.{CheckoutState, Entry, Payload, TestWentOn, WentOn}
import grit.core.visibility.Integrity
import grit.host.checkout.{LocalProcesses, LocalRuns, Redaction}
import grit.host.git.GitFixture
import grit.kit.deployment.{Deployment, Deployments, Offered, PullRequests, RepositoryWork}
import grit.kit.environment.Secrets
import grit.kit.rehearse.{RehearsalRunner, Rehearsed}
import grit.kit.run.Pushing

import utest.*

/** What `grit work` decides with no database: its arguments, its text's source, what follows
  * a turn, and its task's check.
  */
object WorkTests extends TestSuite {

  /** Runs over `root`, as `grit work` checks its task: the system's clock and random ids. */
  private def over(root: Path): LocalRuns^ =
    new LocalRuns(
      root,
      sys.env,
      Redaction.of(Map.empty),
      Clock.system(),
      Fresh.random(),
      Admissions.unbounded,
      Place.Everywhere
    )

  /** `dir` and everything under it, deleted. */
  private def removed(dir: Path): Unit = {
    val walk = Files.walk(dir)
    try walk.iterator.asScala.toVector.reverse.foreach(p => { val _ = Files.deleteIfExists(p) })
    finally walk.close()
  }

  /** git run in `root` by `processes`, which must exit 0. */
  private def git(processes: Processes^, args: String*): Unit =
    Argv
      .of("git", args*)
      .flatMap(processes.run(_, RelPath.Root, 30.seconds).left.map(_.message)) match {
      case Right(r) if r.exit == 0 => ()
      case other => throw new java.lang.AssertionError(s"git ${args.mkString(" ")}: $other")
    }

  /** A turn's entries: a `run` of `make test` answered `answer`. */
  private def ranMakeTest(answer: String): Vector[Entry] = {
    val call: AssistantBlock.ToolCall = AssistantBlock.ToolCall(
      ToolCallId("c"),
      "run",
      ujson.Obj("program" -> "make", "args" -> ujson.Arr("test"))
    )
    Vector(
      Payload.Message(Message.said("", "test").copy(blocks = Vector(call))),
      Payload.Message(Message.ToolResult(call.id, answer, isError = false))
    ).zipWithIndex.map((p, k) =>
      Entry(
        EntryId(s"e$k"),
        ConversationId("c"),
        TurnSeq(0),
        None,
        EntrySeq(k.toLong),
        p,
        java.time.Instant.EPOCH,
        Integrity.Member
      )
    )
  }

  val tests: Tests = Tests {
    test(
      "a task goes on carrying its checkout's diff, and its turn's last failed run at its limit or after a failed check, not with its branch unoffered; a diff unread is printed, not carried"
    ) {
      val root = Files.createTempDirectory("grit-diff").toRealPath()
      try {
        val home = Files.createDirectories(root.resolve(".home"))
        val env = Map("PATH" -> sys.env.getOrElse("PATH", "/usr/bin:/bin"), "HOME" -> home.toString)
        val processes: Processes^ = new LocalProcesses(root, env, Redaction.of(Map.empty))
        val printed = new java.util.concurrent.ConcurrentLinkedQueue[String]
        val entries = ranMakeTest("Exit code 2. Output:\n[error] a.txt: bad")
        def read(reason: WentOn) =
          Work.checkout("t", reason, None, entries, processes, l => { val _ = printed.add(l) })
        val unread = read(WentOn.AtLimit)
        Files.writeString(root.resolve(".gitignore"), ".home/\n")
        Files.writeString(root.resolve("a.txt"), "one\n")
        git(processes, "init", "--quiet", "-b", "main")
        git(processes, "add", ".")
        git(
          processes,
          "-c",
          "user.name=t",
          "-c",
          "user.email=t@example.invalid",
          "-c",
          "commit.gpgsign=false",
          "commit",
          "--quiet",
          "-m",
          "a"
        )
        git(processes, "update-ref", "refs/remotes/origin/main", "HEAD")
        git(processes, "symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/main")
        Files.writeString(root.resolve("a.txt"), "one\ntwo\n")
        val diff = CheckoutState.Diff.of(
          "origin/main",
          " a.txt | 1 +\n 1 file changed, 1 insertion(+)",
          Vector.empty
        )
        val failed = CheckoutState.Failed.of("make test", Some(2), "     1\t[error] a.txt: bad")
        val findings = WentOn.Findings.of("Fix a.txt.").fold(e => sys.error(e), identity)
        (
          unread,
          printed.asScala.toVector,
          read(WentOn.AtLimit),
          read(TestWentOn.failed("make check", Some(1), "x")),
          read(WentOn.Unpushed),
          read(findings)
        ) ==> (
          CheckoutState(None, Some(failed)),
          Vector(
            "[main] t: its branch's diff is not shown to the next turn: The checkout names no " +
              "default branch of origin (refs/remotes/origin/HEAD)."
          ),
          CheckoutState(Some(diff), Some(failed)),
          CheckoutState(Some(diff), Some(failed)),
          CheckoutState(Some(diff), None),
          CheckoutState(Some(diff), None)
        )
      } finally removed(root)
    }

    test("a text is said under work: and its SHA-256, so the same text names one source") {
      (Work.source("hi"), Work.source("hi"), Work.source("hi ") == Work.source("hi")) ==> (
        SourceId("work:8f434346648f6b96df89dda901c5176b10a6d83961dd3c1ac88b59b2dc327aa4"),
        SourceId("work:8f434346648f6b96df89dda901c5176b10a6d83961dd3c1ac88b59b2dc327aa4"),
        false
      )
    }

    test(
      "work takes a file, --check, a command and a file, or --dry and a file; anything else is refused with the form"
    ) {
      (
        Work.asked("grit", Vector("brief.md")),
        Work.asked("grit", Vector("--dry", "brief.md")),
        Work.asked("grit", Vector("--check", "make test", "brief.md")),
        Work.asked("grit", Vector.empty),
        Work.asked("grit", Vector("brief.md", "--dry")),
        Work.asked("grit", Vector("a.md", "b.md")),
        Work.asked("grit", Vector("--check", "make test", "--dry", "brief.md")),
        Work.asked("grit", Vector("--check", "brief.md")),
        Work.asked("grit", Vector("--check", " ", "brief.md"))
      ) ==> (
        Right(Work.Asked(Path.of("brief.md"), dry = false, None, None)),
        Right(Work.Asked(Path.of("brief.md"), dry = true, None, None)),
        Right(
          Work.Asked(Path.of("brief.md"), dry = false, Some(TestWentOn.command("make test")), None)
        ),
        Left(Work.usage("grit")),
        Left(Work.usage("grit")),
        Left(Work.usage("grit")),
        Left(Work.usage("grit")),
        Left(Work.usage("grit")),
        Left("the check command is empty")
      )
    }

    test(
      "work --in names a repository and --run a run in it, before --check or --dry; --run alone, or a name that is no repository's or run's, is refused"
    ) {
      val grit = Repository.of("grit").getOrElse(throw new java.lang.AssertionError())
      val fix = WorkName.of("fix-a").getOrElse(throw new java.lang.AssertionError())
      (
        Work.asked("grit", Vector("--in", "grit", "brief.md")),
        Work.asked("grit", Vector("--in", "grit", "--run", "fix-a", "--check", "make", "brief.md")),
        Work.asked("grit", Vector("--in", "grit", "--dry", "brief.md")),
        Work.asked("grit", Vector("--run", "fix-a", "brief.md")),
        Work.asked("grit", Vector("--in", "brief.md")),
        Work.asked("grit", Vector("--in", "my-app", "brief.md")).left.map(_.takeWhile(_ != ':')),
        Work
          .asked("grit", Vector("--in", "grit", "--run", "9a", "brief.md"))
          .left
          .map(_.takeWhile(_ != ':'))
      ) ==> (
        Right(
          Work.Asked(Path.of("brief.md"), dry = false, None, Some(Work.InRepository(grit, None)))
        ),
        Right(
          Work.Asked(
            Path.of("brief.md"),
            dry = false,
            Some(TestWentOn.command("make")),
            Some(Work.InRepository(grit, Some(fix)))
          )
        ),
        Right(
          Work.Asked(Path.of("brief.md"), dry = true, None, Some(Work.InRepository(grit, None)))
        ),
        Left(Work.usage("grit")),
        Left(Work.usage("grit")),
        Left("--in"),
        Left("--run")
      )
    }

    test("work's form and refusals name the program it runs under") {
      val dir = Files.createTempDirectory("work-named")
      try {
        val missing = dir.resolve("missing.md")
        val blank = Files.writeString(dir.resolve("blank.md"), " \n")
        (
          Work.asked("kalandra", Vector.empty),
          Work.keyed("kalandra"),
          Work.text("kalandra", missing).left.map(_.takeWhile(_ != ':')),
          Work.text("kalandra", blank)
        ) ==> (
          Left(
            "kalandra work takes one file: kalandra work [--in <repository> [--run <name>]] " +
              "[--check '<command>'] <file>, or kalandra work [--in <repository>] --dry <file>"
          ),
          "kalandra work --dry calls no model, so it runs only with no model key set: " +
            "unset ANTHROPIC_API_KEY and OPENROUTER_API_KEY",
          Left(s"kalandra work cannot read $missing"),
          Left(s"kalandra work was given $blank, which is empty")
        )
      } finally removed(dir)
    }

    test("a task's turn n after its first is said under its text's source and :n") {
      (Work.source("hi", 1), Work.source("hi", 2)) ==> (
        Work.source("hi"),
        SourceId("work:8f434346648f6b96df89dda901c5176b10a6d83961dd3c1ac88b59b2dc327aa4:2")
      )
    }

    test(
      "a turn that ended at its limit goes on to the next until GRIT_WORK_TURNS, said in one line; any other ending stops"
    ) {
      (
        Work.after("w1", TurnEnding.AtLimit, 1, 8, None, None),
        Work.after("w8", TurnEnding.AtLimit, 8, 8, None, None),
        Work.after("w3", TurnEnding.Otherwise, 3, 8, None, None),
        Work.after("w4", TurnEnding.Failed(grit.core.act.FailureKind.Model), 4, 8, None, None)
      ) ==> (
        Work.After.GoOn(
          2,
          WentOn.AtLimit,
          "[main] w1 reached its limit; going on in a fresh turn (turn 2 of at most 8)"
        ),
        Work.After.Stop(
          Some(
            "[main] w8 reached its limit at turn 8, the most GRIT_WORK_TURNS allows; raise GRIT_WORK_TURNS and rerun"
          )
        ),
        Work.After.Stop(None),
        Work.After.Stop(None)
      )
    }

    test(
      "a turn that answered stops unchecked or when its check passes; a failed check goes on with its output's last lines, until the cap or a repeat"
    ) {
      val failed =
        TestWentOn.failed("make test", Some(1), (1 to 30).map(n => s"l$n").mkString("\n"))
      val stopped = TestWentOn.failed("make test", None, "slow")
      val tail = (11 to 30).map(n => s"\n  | l$n").mkString
      (
        Work.after("w2", TurnEnding.Answered, 2, 8, None, None),
        Work.after("w2", TurnEnding.Answered, 2, 8, Some(Work.Verdict.Passed(None)), Some(failed)),
        Work.after("w2", TurnEnding.Answered, 2, 8, Some(Work.Verdict.Failed(failed)), None),
        Work.after(
          "w2",
          TurnEnding.Answered,
          2,
          8,
          Some(Work.Verdict.Failed(stopped)),
          Some(failed)
        ),
        Work.after("w8", TurnEnding.Answered, 8, 8, Some(Work.Verdict.Failed(failed)), None),
        Work.after(
          "w3",
          TurnEnding.Answered,
          3,
          8,
          Some(Work.Verdict.Failed(failed)),
          Some(failed)
        ),
        Work.after("w2", TurnEnding.Answered, 2, 8, Some(Work.Verdict.Unrun("no sh")), None),
        Work.after("w2", TurnEnding.Otherwise, 2, 8, Some(Work.Verdict.Failed(failed)), None)
      ) ==> (
        Work.After.Stop(None),
        Work.After.Stop(Some("[main] w2: the check passed; the task is done")),
        Work.After.GoOn(
          3,
          failed,
          "[main] w2: the check failed (exit 1); going on in a fresh turn (turn 3 of at most 8)" +
            tail
        ),
        Work.After.GoOn(
          3,
          stopped,
          "[main] w2: the check failed (it ran past 30 minutes and was stopped); going on in a " +
            "fresh turn (turn 3 of at most 8)\n  | slow"
        ),
        Work.After.Fail(
          "w8: the check still fails at turn 8, the most GRIT_WORK_TURNS allows; fix it or " +
            "raise GRIT_WORK_TURNS and rerun"
        ),
        Work.After.Fail(
          "w3: the check failed with the same output as last time; stopping, since another " +
            "turn is unlikely to change it"
        ),
        Work.After.Fail("the check could not run: no sh"),
        Work.After.Stop(None)
      )
    }

    test(
      "a passed check stops on an open or merged pull request, fails on a closed one, and goes on once for a branch not offered"
    ) {
      val at = URI.create("https://github.com/acme/app/pull/7")
      def passed(stands: Branch.Stands, last: Option[WentOn] = None, turn: Int = 2) =
        Work.after(
          "w2",
          TurnEnding.Answered,
          turn,
          8,
          Some(Work.Verdict.Passed(Some(Work.Stood(Right(stands), Vector.empty)))),
          last
        )
      (
        passed(Branch.Stands.Requested(PullRequest.Open(at))),
        passed(Branch.Stands.Requested(PullRequest.Merged(at, "m"))),
        passed(Branch.Stands.Requested(PullRequest.Closed(at, "c"))),
        passed(Branch.Stands.Unpushed),
        passed(Branch.Stands.Pushed),
        passed(Branch.Stands.Unpushed, Some(WentOn.Unpushed)),
        passed(Branch.Stands.Pushed, Some(WentOn.Unpushed)),
        passed(Branch.Stands.Unpushed, turn = 8),
        Work.after(
          "w2",
          TurnEnding.Answered,
          2,
          8,
          Some(
            Work.Verdict.Passed(
              Some(Work.Stood(Left(HostError.Failed("unreachable")), Vector.empty))
            )
          ),
          None
        )
      ) ==> (
        Work.After.Offered(
          Work.Offering.Own(at),
          s"[main] w2: the check passed; its pull request is open: $at"
        ),
        Work.After.Offered(
          Work.Offering.Own(at),
          s"[main] w2: the check passed; its pull request was merged: $at"
        ),
        Work.After.Fail(
          s"w2: the check passed, but its pull request $at was closed; grit does not open " +
            "another. Run the task under a new --run name to offer the change again."
        ),
        Work.After.GoOn(
          3,
          WentOn.Unpushed,
          "[main] w2: the check passed, but its branch is not pushed; going on in a fresh turn " +
            "(turn 3 of at most 8)"
        ),
        Work.After.GoOn(
          3,
          WentOn.Unopened,
          "[main] w2: the check passed, but no pull request is open for its branch; going on in " +
            "a fresh turn (turn 3 of at most 8)"
        ),
        Work.After.Fail(
          "w2: the check passed, but its branch is not pushed again after grit went on to ask " +
            "for it; stopping, since another turn is unlikely to change it"
        ),
        Work.After.GoOn(
          3,
          WentOn.Unopened,
          "[main] w2: the check passed, but no pull request is open for its branch; going on in " +
            "a fresh turn (turn 3 of at most 8)"
        ),
        Work.After.Fail(
          "w2: the check passed, but its branch is not pushed at turn 8, the most " +
            "GRIT_WORK_TURNS allows"
        ),
        Work.After.Fail(
          "w2: the check passed, but how its branch stands cannot be read: unreachable"
        )
      )
    }

    test(
      "with no check, a turn that answered stops on its pull request open, and fails, never going on, on it closed or its branch not offered"
    ) {
      val at = URI.create("https://github.com/acme/app/pull/7")
      def unchecked(stands: Branch.Stands) =
        Work.after(
          "w2",
          TurnEnding.Answered,
          2,
          8,
          Some(Work.Verdict.Unchecked(Work.Stood(Right(stands), Vector.empty))),
          None
        )
      (
        unchecked(Branch.Stands.Requested(PullRequest.Open(at))),
        unchecked(Branch.Stands.Requested(PullRequest.Closed(at, "c"))),
        unchecked(Branch.Stands.Unpushed),
        unchecked(Branch.Stands.Pushed)
      ) ==> (
        Work.After.Offered(
          Work.Offering.Own(at),
          s"[main] w2: it answered; its pull request is open: $at"
        ),
        Work.After.Fail(
          s"w2: it answered, but its pull request $at was closed; grit does not open another. " +
            "Run the task under a new --run name to offer the change again."
        ),
        Work.After.Fail(
          "w2: it answered, but its branch is not pushed; the run ends with nothing offered"
        ),
        Work.After.Fail(
          "w2: it answered, but no pull request is open for its branch; the run ends with nothing offered"
        )
      )
    }

    test(
      "with no check, a turn that answered with its own branch not offered stops offered, naming each pull request open or merged from a run it delegated to"
    ) {
      def unchecked(own: Branch.Stands) =
        Work.after(
          "w2",
          TurnEnding.Answered,
          2,
          8,
          Some(Work.Verdict.Unchecked(Work.Stood(Right(own), Delegated.offering))),
          None
        )
      (unchecked(Branch.Stands.Unpushed), unchecked(Branch.Stands.Pushed)) ==> (
        Work.After.Offered(
          Work.Offering.Delegates(Delegated.parser),
          "[main] w2: it answered; its own branch is not pushed, but work it delegated is offered\n" +
            Delegated.lines
        ),
        Work.After.Offered(
          Work.Offering.Delegates(Delegated.parser),
          "[main] w2: it answered; no pull request is open for its own branch, but work it " +
            "delegated is offered\n" + Delegated.lines
        )
      )
    }

    test(
      "a passed check with its own branch not offered stops offered on a delegate's pull request, and goes on as before with none"
    ) {
      def passed(delegated: Vector[Work.DelegatedBranch]) =
        Work.after(
          "w2",
          TurnEnding.Answered,
          2,
          8,
          Some(Work.Verdict.Passed(Some(Work.Stood(Right(Branch.Stands.Unpushed), delegated)))),
          None
        )
      (passed(Delegated.offering), passed(Vector.empty)) ==> (
        Work.After.Offered(
          Work.Offering.Delegates(Delegated.parser),
          "[main] w2: the check passed in its own copy; its own branch is not pushed, but work " +
            "it delegated is offered\n" + Delegated.lines
        ),
        Work.After.GoOn(
          3,
          WentOn.Unpushed,
          "[main] w2: the check passed, but its branch is not pushed; going on in a fresh turn " +
            "(turn 3 of at most 8)"
        )
      )
    }

    test("an offered run names each delegate's pull request after its own") {
      val own = URI.create("https://remote.invalid/pull/3")
      Work.after(
        "w2",
        TurnEnding.Answered,
        2,
        8,
        Some(
          Work.Verdict.Unchecked(
            Work.Stood(Right(Branch.Stands.Requested(PullRequest.Open(own))), Delegated.offering)
          )
        ),
        None
      ) ==> Work.After.Offered(
        Work.Offering.Own(own),
        s"[main] w2: it answered; its pull request is open: $own\n" + Delegated.lines
      )
    }

    test(
      "a delegate's pull request closed, its branch unpushed or pushed, or how it stands unread offers nothing, the run failing or going on as before; its own pull request closed or its branch unread fails it whatever its delegates opened"
    ) {
      val own = URI.create("https://remote.invalid/pull/3")
      val nothing = Vector(
        Work.DelegatedBranch(
          Delegated.named("fix-a"),
          Right(Branch.Stands.Requested(PullRequest.Closed(Delegated.parser, "c")))
        ),
        Work.DelegatedBranch(Delegated.named("fix-b"), Right(Branch.Stands.Unpushed)),
        Work.DelegatedBranch(Delegated.named("fix-c"), Right(Branch.Stands.Pushed)),
        Work.DelegatedBranch(Delegated.named("fix-d"), Left(HostError.Failed("no such branch")))
      )
      def after(verdict: Work.Verdict) =
        Work.after("w2", TurnEnding.Answered, 2, 8, Some(verdict), None)
      (
        after(Work.Verdict.Unchecked(Work.Stood(Right(Branch.Stands.Unpushed), nothing))),
        after(Work.Verdict.Passed(Some(Work.Stood(Right(Branch.Stands.Pushed), nothing)))),
        after(
          Work.Verdict.Unchecked(
            Work.Stood(
              Right(Branch.Stands.Requested(PullRequest.Closed(own, "c"))),
              Delegated.offering
            )
          )
        ),
        after(
          Work.Verdict.Unchecked(
            Work.Stood(Left(HostError.Failed("unreachable")), Delegated.offering)
          )
        )
      ) ==> (
        Work.After.Fail(
          "w2: it answered, but its branch is not pushed; the run ends with nothing offered"
        ),
        Work.After.GoOn(
          3,
          WentOn.Unopened,
          "[main] w2: the check passed, but no pull request is open for its branch; going on in " +
            "a fresh turn (turn 3 of at most 8)"
        ),
        Work.After.Fail(
          s"w2: it answered, but its pull request $own was closed; grit does not open another. " +
            "Run the task under a new --run name to offer the change again."
        ),
        Work.After.Fail("w2: it answered, but how its branch stands cannot be read: unreachable")
      )
    }

    test(
      "a check runs in the task's directory: exit 0 passes; another exit, or past its time, fails with the end of its output"
    ) {
      val root = Files.createTempDirectory("grit-check").toRealPath()
      val work = over(root)
      try {
        def check(command: String) =
          Work.checked(work, TestWentOn.command(command), Clock.system(), 1.second)
        (
          check("test -d . && echo fine"),
          check("echo wrong in $(basename $PWD); exit 3"),
          check("echo started; sleep 5"),
          check("seq 1 20000; exit 1")
        ) ==> (
          Work.Verdict.Passed(None),
          Work.Verdict.Failed(
            TestWentOn.failed(
              "echo wrong in $(basename $PWD); exit 3",
              Some(3),
              s"wrong in ${root.getFileName}"
            )
          ),
          Work.Verdict.Failed(TestWentOn.failed("echo started; sleep 5", None, "started")),
          Work.Verdict.Failed(
            TestWentOn.failed(
              "seq 1 20000; exit 1",
              Some(1),
              (20001 - WentOn.TailLines to 20000).mkString("\n")
            )
          )
        )
      } finally {
        work.close()
        removed(root)
      }
    }

    test(
      "a check is recorded where the next start's sweep in its directory finds it: a .pid under .grit/runs names its shell while it runs"
    ) {
      val root = Files.createTempDirectory("grit-check").toRealPath()
      val shell = root.resolve("shell.pid")
      val work = over(root)
      try {
        val checking = Thread.ofPlatform().start { () =>
          val _ =
            Work.checked(
              work,
              TestWentOn.command("echo $$ > shell.pid; sleep 20"),
              Clock.system(),
              30.seconds
            )
        }
        val runs = root.resolve(".grit/runs")
        def records(): Vector[String] =
          if (!Files.isDirectory(runs)) Vector.empty
          else {
            val walk = Files.walk(runs)
            try
              walk.iterator.asScala.toVector
                .filter(_.getFileName.toString.endsWith(".pid"))
                .map(Files.readString(_).trim)
            finally walk.close()
          }
        // The shell writes shell.pid as soon as it runs, but the run's .pid is written by this
        // JVM only after the shell has started, so both are waited for: on a loaded machine the
        // shell can win by many milliseconds.
        val began = System.nanoTime()
        while (
          (!Files.exists(shell) || Files.readString(shell).isBlank ||
            !records().exists(_.contains(' '))) &&
          System.nanoTime() - began < 10.seconds.toNanos
        ) Thread.sleep(20)
        val pid = Files.readString(shell).trim
        val recorded = records().map(_.takeWhile(_ != ' '))
        work.close()
        checking.join(5000)
        recorded ==> Vector(pid)
      } finally {
        work.close()
        removed(root)
      }
    }

    test("a dry run whose first call cannot be shown fails") {
      val unwritten =
        "grit.kit.rehearse.Rehearsal$Unwritten: rehearsed step 'offer' could not write"
      def ran(id: String, came: RehearsalRunner.Came) =
        Rehearsed.Ran(WorkflowId(id), came, Vector.empty, Vector.empty)
      (
        Work.reached(Rehearsed(Vector(ran("c:0", RehearsalRunner.Came.Threw(unwritten))))),
        Work.reached(Rehearsed(Vector(ran("c:0", RehearsalRunner.Came.Returned("{}"))))),
        Work.reached(
          Rehearsed(
            Vector(
              ran("c:0", RehearsalRunner.Came.Stopped("ask:0")),
              ran("p:0", RehearsalRunner.Came.Returned("{}"))
            )
          )
        ),
        Work.reached(
          Rehearsed(
            Vector(
              ran("p:0", RehearsalRunner.Came.Returned("{}")),
              ran("c:0", RehearsalRunner.Came.Threw(unwritten))
            )
          )
        )
      ) ==> (
        Left(s"the dry run showed no first call: c:0 threw $unwritten"),
        Left("the dry run showed no first call: c:0 returned before making it"),
        Right(()),
        Left(
          s"the dry run showed no first call: p:0 returned before making it; c:0 threw $unwritten"
        )
      )
    }

    test("GRIT_WORK_TURNS: unset is 8; under 1 or not a whole number is an error") {
      (
        Work.turns(Map.empty),
        Work.turns(Map("GRIT_WORK_TURNS" -> " 3 ")),
        Work.turns(Map("GRIT_WORK_TURNS" -> "0")),
        Work.turns(Map("GRIT_WORK_TURNS" -> "many"))
      ) ==> (
        Right(8),
        Right(3),
        Left("GRIT_WORK_TURNS is a whole number of at least 1, not 0"),
        Left("GRIT_WORK_TURNS is a whole number of at least 1, not many")
      )
    }

    test(
      "work --in a repository the deployment declares no work in is refused, naming those it declares, and nothing is said"
    ) {
      inRun(Vector(Deployments.work(GitFixture.repository))) { (run, printed) =>
        val other = Repository.of("other").fold(sys.error, identity)
        (run(Some(Work.InRepository(other, None))), printed()) ==> (
          Left(
            Work.Stopped
              .Refused(
                "acme work --in other: the deployment declares no work in other, only in grit"
              )
          ),
          Vector()
        )
      }
    }

    test("work --in a repository held on a machine other than the engine's is refused") {
      val box = MachineName.of("box").fold(sys.error, identity)
      inRun(
        Vector(Deployments.work(GitFixture.repository)),
        holding = Vector(GitFixture.repository -> box),
        runs = Map(box -> 1)
      ) { (run, printed) =>
        (run(Some(Work.InRepository(GitFixture.repository, None))), printed()) ==> (
          Left(
            Work.Stopped.Refused(
              "acme work --in grit: its clone is on the machine box, and work --in runs only in a " +
                "clone on the engine's machine, local"
            )
          ),
          Vector()
        )
      }
    }

    test("a blank file is refused before its text is said, and nothing is printed") {
      val deployment = Deployments.of().fold(r => sys.error(r.message), identity)
      val dir = Files.createTempDirectory("work-blank")
      try {
        val file = Files.writeString(dir.resolve("task.md"), "  \n")
        val printed = scala.collection.mutable.ArrayBuffer.empty[String]
        (
          Work.run(
            Work.Asked(file, dry = false, None, None),
            Work.DefaultTurns,
            supplied(deployment, Map.empty),
            here(dir),
            None,
            Clock.system(),
            Fresh.random(),
            line => { printed += line; () }
          ),
          printed.toVector
        ) ==> (Left(Work.Stopped.Refused(s"acme work was given $file, which is empty")), Vector())
      } finally removed(dir)
    }

    test("work --in a clone whose remote's token is unset is refused, naming the remote") {
      placing(
        declaring(PullRequests.FromWorkCommand(declaring("/nowhere/origin.git"))),
        holding(Files.createTempDirectory("work-clone")),
        Some(Work.InRepository(GitFixture.repository, None))
      )((_, _) => ()) ==> Left(
        "acme work --in grit: acme/app: its token, GRIT_REMOTE_REPOSITORY_TOKEN is not set"
      )
    }

    test(
      "work --in a repository this machine holds no clone of, or one that is no directory, is refused"
    ) {
      def placed(env: Map[String, String]) =
        placing(
          declaring(PullRequests.Off),
          env,
          Some(Work.InRepository(GitFixture.repository, None))
        )((_, _) => ())
      (placed(Map.empty), placed(holding(Path.of("/nowhere/grit")))) ==> (
        Left(
          "acme work --in grit: this machine holds no clone of grit: declare one in GRIT_REPOSITORIES or GRIT_OWNED"
        ),
        Left("acme work --in grit: its clone at /nowhere/grit is no directory")
      )
    }

    test(
      "a run --in is admitted only on an engine this process runs, a run in the directory as the deployment admits it"
    ) {
      val deployment = declaring(PullRequests.Off)
      val clone = holding(Files.createTempDirectory("work-clone"))
      def admitted(in: Option[Work.InRepository], runner: Console.Runner) =
        placing(deployment, clone, in)((_, at) => at.admit(runner))
      val in = Some(Work.InRepository(GitFixture.repository, None))
      (
        admitted(in, Console.Runner.Here),
        admitted(in, Console.Runner.Elsewhere(None)),
        admitted(None, Console.Runner.Elsewhere(None))
      ) ==> (
        Right(Right(())),
        Right(
          Left(
            "acme work --in runs only on an engine it starts, and another process runs this " +
              "database's engine, which may not believe the repository's files as this one " +
              "does: stop it, or run without --in"
          )
        ),
        Right(Right(()))
      )
    }

    test(
      "a run in a clone that declares a remote pushes its branch and reads how it stands; one in a clone without reads none"
    ) {
      GitFixture.inRepository { repo =>
        val origin = repo.origin.toString
        def stood(pullRequests: PullRequests) = {
          val deployment = Deployments
            .of(repositories =
              Vector(Deployments.work(GitFixture.repository, pullRequests = pullRequests))
            )
            .fold(r => sys.error(r.message), identity)
          Work
            .placed(
              Some(Work.InRepository(GitFixture.repository, Some(GitFixture.work("w1")))),
              "say hello",
              supplied(deployment, holding(repo.source) + (TokenVar -> GitFixture.token)),
              here(repo.root),
              Clock.system(),
              _ => ()
            ) { (where, _, _, _) =>
              where.within((_, stands) => stands(Vector.empty)) match {
                case Right(s) => Right(s)
                case Left(e) => Left(e.message)
              }
            }
            .flatten
        }
        (stood(PullRequests.FromWorkCommand(declaring(origin))), stood(PullRequests.Off)) ==> (
          Right(Some(Work.Stood(Right(Branch.Stands.Unpushed), Vector.empty))),
          Right(None)
        )
      }
    }

    test(
      "a run in a clone that declares a remote reads how the branch of each run it delegated to stands, a run the clone holds no branch for as Left"
    ) {
      GitFixture.inRepository { repo =>
        val remote = new GitFixture.FakeRemoteRepository(repo.origin.toString)
        val open = remote.openedBefore("grit/fix-parser")
        val deployment = declaring(PullRequests.FromWorkCommand(GitFixture.declared(remote)))
        Work
          .placed(
            Some(Work.InRepository(GitFixture.repository, Some(GitFixture.work("w1")))),
            "say hello",
            supplied(deployment, holding(repo.source) + (TokenVar -> GitFixture.token)),
            here(repo.root),
            Clock.system(),
            _ => ()
          ) { (where, _, _, _) =>
            where
              .within { (_, stands) =>
                // A delegate's branch in the clone, pushed. Holding a copy sweeps a branch holding
                // nothing past main, so it is made once the run's copy is held.
                val _ = GitFixture.git(repo, repo.source, "branch", "grit/fix-parser")
                val _ = GitFixture.git(repo, repo.source, "push", "origin", "grit/fix-parser")
                stands(Vector(Delegated.named("fix-parser"), Delegated.named("fix-absent")))
                  .map(_.delegated.map(d => (WorkName.value(d.run), d.stands.left.map(_.message))))
              }
              .left
              .map(_.message)
          } ==> Right(
          Right(
            Some(
              Vector(
                ("fix-parser", Right(Branch.Stands.Requested(PullRequest.Open(open)))),
                ("fix-absent", Left("The clone has no branch grit/fix-absent."))
              )
            )
          )
        )
      }
    }

    test(
      "a run in a clone whose branches sit under a prefix works on its branch there, and reads how that branch stands"
    ) {
      GitFixture.inRepository { repo =>
        val agent = BranchPrefix.of("agent").fold(sys.error, identity)
        val declared =
          Deployments
            .work(
              GitFixture.repository,
              pullRequests = PullRequests.FromWorkCommand(declaring(repo.origin.toString))
            )
            .copy(branchPrefix = agent)
        val deployment =
          Deployments.of(repositories = Vector(declared)).fold(r => sys.error(r.message), identity)
        Work
          .placed(
            Some(Work.InRepository(GitFixture.repository, Some(GitFixture.work("w1")))),
            "say hello",
            supplied(deployment, holding(repo.source) + (TokenVar -> GitFixture.token)),
            here(repo.root),
            Clock.system(),
            _ => ()
          ) { (where, _, _, _) =>
            where
              .within((copy, stands) =>
                (
                  GitFixture.git(repo, copy, "rev-parse", "--abbrev-ref", "HEAD").output.text.trim,
                  stands(Vector.empty)
                )
              )
              .left
              .map(_.message)
          } ==> Right(
          Right(("agent/w1", Some(Work.Stood(Right(Branch.Stands.Unpushed), Vector.empty))))
        )
      }
    }
  }

  /** Two runs a task delegated to, `fix-parser`'s pull request open at `parser` and `fix-docs`'
    * merged, and the lines `grit work` names them in after its own.
    */
  private object Delegated {
    val parser: URI = URI.create("https://remote.invalid/pull/1")
    val docs: URI = URI.create("https://remote.invalid/pull/2")
    def named(run: String): WorkName = WorkName.of(run).fold(sys.error, identity)
    val offering: Vector[Work.DelegatedBranch] = Vector(
      Work.DelegatedBranch(
        named("fix-parser"),
        Right(Branch.Stands.Requested(PullRequest.Open(parser)))
      ),
      Work.DelegatedBranch(
        named("fix-docs"),
        Right(Branch.Stands.Requested(PullRequest.Merged(docs, "m")))
      )
    )
    val lines: String =
      s"[main] w2: the run fix-parser it delegated to: its pull request is open: $parser\n" +
        s"[main] w2: the run fix-docs it delegated to: its pull request was merged: $docs"
  }

  /** What [[Work.placed]] answers for a run of `in` under `deployment` and `env`, `use` given
    * its tools' push and admission.
    */
  private def placing[A](
      deployment: Deployment,
      env: Map[String, String],
      in: Option[Work.InRepository]
  )(use: (Option[Pushing^], Work.Placed) => A): Either[String, A] = {
    val dir = Files.createTempDirectory("work-placed")
    try
      Work.placed(in, "say hello", supplied(deployment, env), here(dir), Clock.system(), _ => ()) {
        (_, _, pushing, at) => use(pushing, at)
      }
    finally removed(dir)
  }

  private def declaring(pullRequests: PullRequests): Deployment =
    Deployments
      .of(repositories =
        Vector(Deployments.work(GitFixture.repository, pullRequests = pullRequests))
      )
      .fold(r => sys.error(r.message), identity)

  private val TokenVar = "GRIT_REMOTE_REPOSITORY_TOKEN"

  /** A remote repository of `pushedTo`, each one opened new and holding no pull request. */
  private def declaring(pushedTo: String): RemoteRepository.Declared =
    GitFixture.declared(new GitFixture.FakeRemoteRepository(pushedTo))

  /** The environment of a machine holding grit's clone at `at`, its copies beside it. */
  private def holding(at: Path): Map[String, String] =
    Map(
      "GRIT_REPOSITORIES" -> s"${GitFixture.repository.name}=$at",
      "GRIT_COPIES" -> at.resolveSibling("copies").toString
    )

  private def supplied(deployment: Deployment, env: Map[String, String]): Work.Under =
    Work.Under(
      "acme",
      deployment,
      // A database no run reaches: each refusal comes before the console opens.
      Secrets
        .of(
          env ++ Map("GRIT_DATABASE_URL" -> "jdbc:postgresql://127.0.0.1:1/unreached"),
          deployment,
          Right("test-machine")
        )
        .fold(r => sys.error(r.message), identity),
      env,
      Redaction.of(Map.empty),
      Duration.Zero,
      _ => Right(())
    )

  private def here(at: Path): Work.Here =
    Work.Here(
      Directory.of(at.toRealPath().toString).fold(sys.error, identity),
      "default",
      Offered.Read,
      None,
      None
    )

  /** `body` given a run of a task in a fresh directory, under a deployment declaring `clones`,
    * as `--in` asks, and what it printed.
    */
  private def inRun[A](
      clones: Vector[RepositoryWork],
      holding: Vector[(Repository, MachineName)] = Vector.empty,
      runs: Map[MachineName, Int] = Map.empty
  )(
      body: (Option[Work.InRepository] => Either[Work.Stopped, Unit], () => Vector[String]) => A
  ): A = {
    val deployment = Deployments
      .of(repositories = clones, holding = holding, runs = runs)
      .fold(r => sys.error(r.message), identity)
    val dir = Files.createTempDirectory("work-run")
    try {
      val file = Files.writeString(dir.resolve("task.md"), "say hello")
      val printed = scala.collection.mutable.ArrayBuffer.empty[String]
      body(
        in =>
          Work.run(
            Work.Asked(file, dry = false, None, in),
            Work.DefaultTurns,
            supplied(deployment, Map.empty),
            here(dir),
            None,
            Clock.system(),
            Fresh.random(),
            line => { printed += line; () }
          ),
        () => printed.toVector
      )
    } finally removed(dir)
  }
}
