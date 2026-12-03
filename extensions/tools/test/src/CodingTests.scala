package grit.tools

import scala.concurrent.duration.*

import grit.core.approval.Approval
import grit.core.flow.TestTainted
import grit.core.host.*
import grit.core.id.{TestCallSlots, ToolCallId}
import grit.core.message.AssistantBlock
import grit.core.place.{Directory, Place}
import grit.core.session.Event
import grit.core.tool.{Believed, Bound, Outcome, Repairs, Retry, ToolName, Toolbox}
import grit.core.visibility.Integrity

import utest.*

/** [[Coding]]'s tools over a scripted host: what each call reads, what a person is asked, what
  * reaches the host, and what the model reads back.
  */
object CodingTests extends TestSuite {

  /** A host that notes each call and answers as scripted. A fake of stateful capabilities,
    * so it may hold its log (STYLE rule 7). `lines`, when given, is the line count of every file
    * it reads, answered as `LocalWorkspace` answers a paged read of one, its hint `note` when
    * given; otherwise a read answers `text` with the hint `hint`, and `gone` is not found.
    */
  final class Scripted(
      edited: Either[EditError, Edited] = Right(Edited(Vector(3))),
      ran: Either[HostError, Ran] = Right(Ran(0, Clipped.tail("ok\n", _ => None))),
      lines: Option[Int] = None,
      note: Option[String] = None
  ) extends Workspace,
        Edits,
        Shell {
    // Replaced whole by the tools' own calls, which the test makes on its one thread.
    @caps.unsafe.untrackedCaptures
    var log = Vector.empty[String]

    private def note(s: String): Unit = log = log :+ s

    def read(path: RelPath, asked: Lines): Either[HostError, Clipped] = {
      note(s"read ${RelPath.value(path)} ${asked.offset} ${asked.limit}")
      lines match {
        case Some(total) =>
          val limit = asked.limit.getOrElse(total)
          Right(
            Clipped.head(
              "text",
              _ =>
                note.orElse(
                  Option.when(limit < total)(
                    s"Showing lines 1-$limit of $total. Use offset=${limit + 1} to continue."
                  )
                )
            )
          )
        case None if RelPath.value(path) == "gone" => Left(HostError.NotFound(path, None))
        case None => Right(Clipped.head("text", _ => Some("hint")))
      }
    }

    def list(dir: RelPath, depth: Int): Either[HostError, Clipped] = {
      note(s"list ${RelPath.value(dir)} $depth")
      Right(Clipped.head("a/\nb", _ => None))
    }

    def search(pattern: String, under: RelPath): Either[HostError, Clipped] = {
      note(s"search $pattern ${RelPath.value(under)}")
      Right(Clipped.head("No matches.", _ => None))
    }

    def write(path: RelPath, text: String): Either[HostError, Unit] = {
      note(s"write ${RelPath.value(path)} ${text.length}")
      Right(())
    }

    def edit(path: RelPath, edits: Seq[Replace]): Either[EditError, Edited] = {
      note(s"edit ${RelPath.value(path)} ${edits.mkString(";")}")
      edited
    }

    def run(command: String, timeout: FiniteDuration): Either[HostError, Ran] = {
      note(s"run $command ${timeout.toSeconds}")
      ran
    }
  }

  private def readOnly(host: Scripted^): Toolbox[caps.CapSet^{host}] =
    Coding.readOnly(host).fold(d => throw new java.lang.AssertionError(d), identity)

  private def all(host: Scripted^): Toolbox[caps.CapSet^{host}] =
    Coding.all(host, host, host).fold(d => throw new java.lang.AssertionError(d), identity)

  private val worktree: Place =
    Directory
      .of("/work/grit")
      .map(Place.of)
      .fold(e => throw new java.lang.AssertionError(e), identity)

  /** What `bound` logs when an edge at `at` ran it to `Done` showing `shown`; `None` for a call
    * no edge runs.
    */
  private def logsAt(bound: Bound^, at: Place, shown: String): Option[Event.Unrecorded] =
    bound match {
      case hosted: Bound.Hosted => hosted.logs(at, shown)
      case _ => None
    }

  private def call(name: String, args: ujson.Value): AssistantBlock.ToolCall =
    AssistantBlock.ToolCall(ToolCallId("c1"), name, args)

  /** The tools that change the checkout, whose requests are sent with it as their destination. */
  private[tools] val Changing: Set[String] = Set("write", "edit", "run", "stop")

  /** `name` called with `args` against every tool over `host`, as a request at [[worktree]]
    * reaches it: what it asks, and what it came to when run, approved when it asks.
    */
  private def settle(
      host: Scripted,
      name: String,
      args: ujson.Value
  ): Either[String, (Option[String], Outcome)] =
    all(host)
      .requested(
        call(name, args),
        Repairs.All,
        Option.when(Changing(name))(worktree),
        worktree
      )
      .left
      .map(_.message)
      .map {
        case free: Bound.Free => (None, free(TestCallSlots.First))
        case gated: Bound.Gated => (Some(gated.ask), gated(Approval.Approved, TestCallSlots.First))
        case hosted: Bound.Hosted => (hosted.ask, Outcome.Failed("hosted, not run here"))
        case _: Bound.Reading => (None, Outcome.Failed("reads the store, not run here"))
        case _: Bound.Keeping => (None, Outcome.Failed("keeps in the store, not run here"))
        case _: Bound.Delegating => (None, Outcome.Failed("delegates, not run here"))
      }

  val tests = Tests {
    test("the tool sets") {
      val host = new Scripted()
      readOnly(host).names.map(ToolName.value) ==> Vector("read", "list", "search")
      all(host).names.map(ToolName.value) ==>
        Vector("read", "list", "search", "write", "edit", "run")
    }

    test("the tools that leave the same result when run twice rerun; edit and run interrupt") {
      // Recorded in every turn's tool set and on every request: an orphaned call is rerun or
      // answered Interrupted by this, so a change here changes what a crash does.
      all(new Scripted()).set.tools.map(e => (ToolName.value(e.name), e.retry)) ==> Vector(
        "read" -> Retry.Rerun,
        "list" -> Retry.Rerun,
        "search" -> Retry.Rerun,
        "write" -> Retry.Rerun,
        "edit" -> Retry.Interrupt,
        "run" -> Retry.Interrupt
      )
    }

    test(
      "write, edit and run require member; read, list and search nothing; every tool's results are believed at member"
    ) {
      all(new Scripted()).set.tools.map(e => (ToolName.value(e.name), e.requires)) ==> Vector(
        "read" -> Integrity.Untrusted,
        "list" -> Integrity.Untrusted,
        "search" -> Integrity.Untrusted,
        "write" -> Integrity.Member,
        "edit" -> Integrity.Member,
        "run" -> Integrity.Member
      )
      Coding.hosted.map(_.output).distinct ==> Vector(Believed.At(Integrity.Member))
    }

    test("the engine offers the tools an edge runs: the same names, schemas, gates and retries") {
      // Each tool is written once, as a hosted description the runner is built on.
      Coding.hosted.map(_.entry) ==> all(new Scripted()).set.tools
      Coding.readOnlyHosted.map(_.entry) ==> readOnly(new Scripted()).set.tools
    }

    test("each call is shown in one line: the tool, then what it acts on") {
      val box =
        Toolbox.of(Coding.hosted*).fold(d => throw new java.lang.AssertionError(d), identity)
      val calls = Vector(
        "read" -> ujson.Obj("path" -> "src/a.scala", "offset" -> 10),
        "list" -> ujson.Obj(),
        "search" -> ujson.Obj("pattern" -> "def \\w+", "path" -> "src"),
        "write" -> ujson.Obj("path" -> "a.txt", "content" -> "x\ny"),
        "edit" -> ujson.Obj(
          "path" -> "a.txt",
          "edits" -> ujson.Arr(ujson.Obj("oldText" -> "x", "newText" -> "y"))
        ),
        "run" -> ujson.Obj("command" -> "git status\n  && ls")
      )
      calls.map((name, args) =>
        box.bind(TestTainted.authority(call(name, args)), Repairs.All).map(_.shown)
      ) ==> Vector(
        Right("read src/a.scala:10"),
        Right("list ."),
        Right("search \"def \\w+\" src"),
        Right("write a.txt"),
        Right("edit a.txt"),
        Right("run git status && ls")
      )
    }

    test("each call that runs is logged in its session as what it reads, edits or runs") {
      val calls = Vector(
        "read" -> ujson.Obj("path" -> "src/a.scala", "offset" -> 10),
        "list" -> ujson.Obj(),
        "search" -> ujson.Obj("pattern" -> "def \\w+", "path" -> "src"),
        "write" -> ujson.Obj("path" -> "a.txt", "content" -> "x\ny"),
        "edit" -> ujson.Obj(
          "path" -> "a.txt",
          "edits" -> ujson.Arr(ujson.Obj("oldText" -> "x", "newText" -> "y"))
        ),
        "run" -> ujson.Obj("command" -> "git status")
      )
      val engine =
        Toolbox.of(Coding.hosted*).fold(d => throw new java.lang.AssertionError(d), identity)
      val offered = calls.map((name, args) =>
        engine
          .bind(TestTainted.authority(call(name, args)), Repairs.All)
          .map(logsAt(_, worktree, ""))
      )
      val expected = Vector(
        Right(Some(Event.Unrecorded.read(Event.Shape.Path, "src/a.scala"))),
        Right(Some(Event.Unrecorded.read(Event.Shape.Path, "."))),
        Right(Some(Event.Unrecorded.read(Event.Shape.Named, "def \\w+"))),
        Right(Some(Event.Unrecorded.edited("a.txt"))),
        Right(Some(Event.Unrecorded.edited("a.txt"))),
        Right(Some(Event.Unrecorded.Ran(Event.Shape.Empty)))
      )
      offered ==> expected
    }

    test(
      "a commit the run tool logs names the worktree it ran in, as a watch on that worktree reads it"
    ) {
      val engine =
        Toolbox.of(Coding.hosted*).fold(d => throw new java.lang.AssertionError(d), identity)
      val logged = engine
        .bind(
          TestTainted.authority(call("run", ujson.Obj("command" -> "git commit -m x"))),
          Repairs.All
        )
        .map(logsAt(_, worktree, "Exit code 0. Output:\n[main 1a2b3c4] x"))
      // The key and form `SqlWatched` matches a watch for a commit at a worktree on.
      logged.map(_.collect { case Event.Unrecorded.Commit(shape) =>
        ujson.read(Event.Shape.value(shape)).obj.get(Event.Shape.Worktree).flatMap(_.strOpt)
      }) ==> Right(Some(Some(worktree.written)))
    }
    test(
      "a run that commits logs its sha and subject; a failed commit, or a command that commits nothing, logs a run"
    ) {
      val engine =
        Toolbox.of(Coding.hosted*).fold(d => throw new java.lang.AssertionError(d), identity)
      def logs(command: String, shown: String) =
        engine
          .bind(TestTainted.authority(call("run", ujson.Obj("command" -> command))), Repairs.All)
          .map(logsAt(_, worktree, shown))
      val made = "Exit code 0. Output:\n[m20 1a2b3c4] turn: a thing\n 1 file changed"
      def commit(sha: String, subject: String) =
        Event.Shape
          .committed(worktree, sha, Some(subject))
          .map(s => Some(Event.Unrecorded.Commit(s)))
      val ran = Right(Some(Event.Unrecorded.Ran(Event.Shape.Empty)))
      (
        logs("git add -A && git commit -m 'turn: a thing'", made),
        logs(
          "git -C sub commit -m init",
          "Exit code 0. Output:\n[main (root-commit) abcdef0] init"
        ),
        logs("git commit -m x", "Exit code 1. Output:\nnothing to commit, working tree clean"),
        logs("git status", made),
        logs("git commit -m x", "Exit code 0; no output.")
      ) ==> (
        commit("1a2b3c4", "turn: a thing"),
        commit("abcdef0", "init"),
        ran,
        ran,
        ran
      )
    }
    test("under a strict schema every field is required, an optional one nullable") {
      val host = new Scripted()
      val read = readOnly(host).schemas(strict = true).find(_.name == "read")
      read.map(_.parameters("required")) ==> Some(ujson.Arr("path", "offset", "limit"))
      read.map(_.parameters("properties")("offset")("type")) ==>
        Some(ujson.Arr("integer", "null"))
    }

    test("descriptions state their limits") {
      val schemas = all(new Scripted()).schemas(strict = false)
      val described = schemas.map(s => s.name -> s.description).toMap
      assert(
        described.get("read").exists(_.contains("200 lines, or `limit` lines")),
        described.get("read").exists(_.contains("2000 lines and 50 KB")),
        described.get("run").exists(_.contains("60 seconds when not given")),
        described.get("edit").exists(_.contains("exactly once")),
        described.get("search").exists(_.contains("cut at 500 characters")),
        described.get("search").exists(_.contains("each file's first matches, as many as fit"))
      )
    }

    test("read says how it numbers lines; write and edit say the numbers are not the file") {
      val schemas = all(new Scripted()).schemas(strict = false)
      val described = schemas.map(s => s.name -> s.description).toMap
      assert(
        described.get("read").exists(_.contains("its number, right-aligned, a tab, then its text")),
        described.get("write").exists(_.contains("never the line numbers and tabs `read` shows")),
        described.get("edit").exists(_.contains("leave out the line number and tab `read` shows"))
      )
    }

    test("read runs free, passing offset and limit, and a page of lines when no limit is given") {
      val host = new Scripted()
      settle(host, "read", ujson.Obj("path" -> "src/a.scala", "offset" -> 10, "limit" -> 5)) ==>
        Right((None, Outcome.Done("text\n\n[hint]")))
      settle(host, "read", ujson.Obj("path" -> "./b", "offset" -> ujson.Null)) ==>
        Right((None, Outcome.Done("text\n\n[hint]")))
      host.log ==> Vector("read src/a.scala 10 Some(5)", "read b 1 Some(200)")
    }

    test("a host failure is a failed outcome in its words") {
      settle(new Scripted(), "read", ujson.Obj("path" -> "gone")) ==>
        Right((None, Outcome.Failed("There is no file or directory `gone`.")))
    }

    test("a path outside the checkout is refused before anything runs") {
      val host = new Scripted()
      val refused = settle(host, "read", ujson.Obj("path" -> "../etc/passwd"))
      assert(
        refused.left.exists(_.contains("`../etc/passwd` leads outside the checkout")),
        refused.left.exists(_.contains("You sent:"))
      )
      settle(host, "write", ujson.Obj("path" -> ".env", "content" -> "x")).isLeft ==> true
      host.log ==> Vector()
    }

    test("list and search default to the root") {
      val host = new Scripted()
      settle(host, "list", ujson.Obj()) ==> Right((None, Outcome.Done("a/\nb")))
      settle(host, "list", ujson.Obj("path" -> "src", "depth" -> 3)).isRight ==> true
      settle(host, "list", ujson.Obj("depth" -> 9)).isLeft ==> true
      settle(host, "search", ujson.Obj("pattern" -> "def .*")) ==>
        Right((None, Outcome.Done("No matches.")))
      host.log ==> Vector("list . 1", "list src 3", "search def .* .")
    }

    test("write asks with a preview, then writes") {
      val host = new Scripted()
      val text = (1 to 20).map(i => s"l$i").mkString("\n")
      settle(host, "write", ujson.Obj("path" -> "a.txt", "content" -> text)) ==> Right(
        (
          Some(
            "Write a.txt (20 lines):\n" + (1 to 12).map(i => s"+ l$i").mkString("\n") +
              "\n  … 8 more lines"
          ),
          Outcome.Done("Wrote a.txt: 20 lines.")
        )
      )
      host.log ==> Vector("write a.txt 70")
    }

    test("edit asks with each replacement, then edits") {
      val host = new Scripted()
      val args = ujson.Obj(
        "path" -> "a.txt",
        "edits" -> ujson.Arr(
          ujson.Obj("oldText" -> "one\ntwo", "newText" -> "2"),
          ujson.Obj("oldText" -> "x", "newText" -> "y")
        )
      )
      settle(host, "edit", args) ==> Right(
        (
          Some(
            "Edit a.txt (2 replacements):\n@@ edits[0]\n- one\n- two\n+ 2\n@@ edits[1]\n- x\n+ y"
          ),
          Outcome.Done("Edited a.txt: 1 replacement, starting on line 3.")
        )
      )
      host.log ==> Vector("edit a.txt Replace(one\ntwo,2);Replace(x,y)")
    }

    test("an edit's failure names the edit") {
      val host = new Scripted(edited = Left(EditError.NotFound(RelPath.Root, 1, None)))
      val args = ujson.Obj(
        "path" -> "a",
        "edits" -> ujson.Arr(ujson.Obj("oldText" -> "a", "newText" -> "b"))
      )
      settle(host, "edit", args).map(_._2) ==> Right(
        Outcome.Failed(EditError.NotFound(RelPath.Root, 1, None).message)
      )
    }

    test("an edit with a bad item is refused at its path") {
      val args = ujson.Obj("path" -> "a", "edits" -> ujson.Arr(ujson.Obj("oldText" -> "a")))
      assert(
        settle(new Scripted(), "edit", args).left
          .exists(_.contains("`edits[0].newText` is missing"))
      )
    }

    test("edit takes one passage as oldText and newText beside path") {
      val host = new Scripted()
      val args = ujson.Obj("path" -> "a.txt", "oldText" -> "x", "newText" -> "y")
      settle(host, "edit", args) ==> Right(
        (
          Some("Edit a.txt (1 replacement):\n@@ edits[0]\n- x\n+ y"),
          Outcome.Done("Edited a.txt: 1 replacement, starting on line 3.")
        )
      )
      host.log ==> Vector("edit a.txt Replace(x,y)")
    }

    test(
      "edit takes its file from its edits' path when that is the call's or the call gives none, and says so"
    ) {
      val host = new Scripted()
      def edited(path: Option[String]): Either[String, Outcome] = {
        val edit = ujson.Obj("oldText" -> "x", "newText" -> "y", "path" -> "a.txt")
        val args = ujson.Obj("edits" -> ujson.Arr(edit, edit.copy()))
        path.foreach(p => args("path") = p)
        settle(host, "edit", args).map(_._2)
      }
      (edited(None), edited(Some("./a.txt"))) ==> (
        Right(
          Outcome.Done(
            "Edited a.txt: 1 replacement, starting on line 3.\n\nThe file was read from the " +
              "edits' `path`: give it once, as `path` beside `edits`."
          )
        ),
        Right(
          Outcome.Done(
            "Edited a.txt: 1 replacement, starting on line 3.\n\nThe edits' `path` named the " +
              "call's file again: give it once, as `path` beside `edits`."
          )
        )
      )
      host.log ==> Vector.fill(2)("edit a.txt Replace(x,y);Replace(x,y)")
    }

    test(
      "edit refuses an edit's path naming another file, edits beside oldText, and a call with neither"
    ) {
      val host = new Scripted()
      // The refusal, without the arguments it echoes after " You sent:".
      def refused(args: ujson.Obj): Either[String, Outcome] =
        settle(host, "edit", args).left
          .map(m =>
            m.indexOf(" You sent:") match {
              case -1 => m
              case at => m.take(at)
            }
          )
          .map(_._2)
      val one = ujson.Obj("oldText" -> "x", "newText" -> "y")
      (
        refused(
          ujson.Obj(
            "path" -> "a.txt",
            "edits" -> ujson
              .Arr(one, ujson.Obj("oldText" -> "x", "newText" -> "y", "path" -> "b.txt"))
          )
        ),
        refused(ujson.Obj("path" -> "a.txt", "edits" -> ujson.Arr(one), "oldText" -> "x")),
        refused(ujson.Obj("path" -> "a.txt")),
        refused(ujson.Obj("path" -> "a.txt", "oldText" -> "x"))
      ) ==> (
        Left(
          "The call to `edit` was not run: `edits[1].path` names `b.txt`, not the call's file " +
            "`a.txt`: one call edits one file, so edit `b.txt` in a call of its own."
        ),
        Left(
          "The call to `edit` was not run: Give `edits`, or one `oldText` with its `newText` " +
            "in its place, not both."
        ),
        Left(
          "The call to `edit` was not run: `edits` is missing: it takes a list of at least 1 " +
            "objects, or `oldText` and `newText` in its place."
        ),
        Left("The call to `edit` was not run: `newText` is missing: it takes text.")
      )
      host.log ==> Vector.empty
    }

    test("run asks with the command, then reports the exit code") {
      val host = new Scripted(ran = Right(Ran(3, Clipped.tail("boom\n", _ => None))))
      settle(host, "run", ujson.Obj("command" -> "make", "timeout" -> 5)) ==> Right(
        (
          Some("Run in the checkout (timeout 5 s):\nmake"),
          Outcome.Done("Exit code 3. Output:\nboom\n")
        )
      )
      settle(host, "run", ujson.Obj("command" -> "true")).map(_._1) ==>
        Right(Some("Run in the checkout (timeout 60 s):\ntrue"))
      settle(host, "run", ujson.Obj("command" -> "x", "timeout" -> 601)).isLeft ==> true
      host.log ==> Vector("run make 5", "run true 60")
    }

    test("a command with no output, and one that timed out") {
      val quiet = new Scripted(ran = Right(Ran(0, Clipped.tail("", _ => None))))
      settle(quiet, "run", ujson.Obj("command" -> "true")).map(_._2) ==>
        Right(Outcome.Done("Exit code 0; no output."))
      val slow =
        new Scripted(ran = Left(HostError.TimedOut(5.seconds, Clipped.tail("so far", _ => None))))
      settle(slow, "run", ujson.Obj("command" -> "sleep 9")).map(_._2) ==>
        Right(
          Outcome.Failed("The command was killed after 5 seconds. Its output until then:\nso far")
        )
    }
  }
}
