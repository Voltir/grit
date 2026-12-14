package grit.tools

import scala.concurrent.duration.*

import grit.core.clock.Clock
import grit.core.host.{
  Admissions,
  Allowlist,
  Allowlisted,
  Argv,
  Clipped,
  Edits,
  HostError,
  Lines,
  NotAdmitted,
  Ran,
  RanOnce,
  RelPath,
  Replace,
  RunId,
  RunStatus,
  Runs,
  Shell,
  ShellReads,
  Uncommitted,
  Workspace
}
import grit.core.place.Place
import grit.core.session.Event
import grit.core.session.Event.Unrecorded
import grit.core.tool.{
  Args,
  ArgsError,
  Believed,
  Field,
  Gate,
  Hosted,
  Outcome,
  Retry,
  SetRefusal,
  Tool,
  ToolName,
  ToolSpec,
  Toolbox
}
import grit.core.visibility.{Classification, Integrity}
import grit.prose.words.Words

/** The coding tool set: reading, searching, changing and running things in a checkout. Each
  * tool's description is all the model is told of it, so it states the tool's limits and
  * every failure the model can see. `write`, `edit` and `run` ask a person first in [[all]], and
  * nobody in [[allowlisted]] (ADR 0055), where `stop` joins them; either way they are bound only
  * to a call stamped at [[Integrity.Member]] or above. Every tool's results are believed at
  * [[Integrity.Member]], met at a repository's place with what its deployment caps it at
  * ([[grit.core.visibility.Visibility.believedAt]]).
  */
object Coding {

  type ReadArgs = (path: RelPath, offset: Option[Int], limit: Option[Int])
  type ListArgs = (path: RelPath, depth: Int)
  type SearchArgs = (pattern: String, path: RelPath)
  type WriteArgs = (path: RelPath, content: String)
  type EditArgs = (path: RelPath, edits: List[Replace], said: List[String])
  type RunArgs = (command: String, timeout: FiniteDuration)
  type ArgvArgs =
    (commands: Commands, timeout: FiniteDuration, wait: FiniteDuration, said: List[String])
  type TailArgs = (id: RunId, wait: FiniteDuration, said: List[String])
  type StopArgs = (id: RunId)

  /** The seconds a command the gated `run` starts may run when the call gives no `timeout`. */
  val DefaultTimeout: FiniteDuration = 60.seconds

  /** The most arguments an allowlisted `run` passes a program. */
  val MaxArgs = 256

  /** The most lines `read` shows when the call gives no `limit`. */
  val ReadPage = 200

  /** The deepest `list` goes. */
  val MaxDepth = 5

  /** The most lines of each side of an edit, or of a written file, a person is shown when
    * asked to approve it.
    */
  val Preview = 12

  /** Every tool as the engine offers it, in the order [[all]] offers them: described, never
    * run. An edge runs them.
    */
  lazy val hosted: Vector[Tool.Offered] =
    Vector(readHosted, listHosted, searchHosted, writeHosted, editHosted, runHosted)

  /** The first three of [[hosted]]: those that only read. */
  lazy val readOnlyHosted: Vector[Tool.Offered] = Vector(readHosted, listHosted, searchHosted)

  /** `read`, `list` and `search`; `Left` names a tool that cannot be offered with the others. */
  def readOnly(ws: Workspace^): Either[SetRefusal, Toolbox[caps.CapSet^{ws}]] =
    Toolbox.of(read(ws, None), list(ws), search(ws))

  /** Every tool: `read`, `list`, `search`, `write`, `edit` and `run`; `Left` names a tool
    * that cannot be offered with the others.
    */
  def all(
      ws: Workspace^,
      edits: Edits^,
      shell: Shell^
  ): Either[SetRefusal, Toolbox[caps.CapSet^{ws, edits, shell}]] =
    Toolbox.of(read(ws, None), list(ws), search(ws), write(edits), edit(edits), run(shell))

  /** `read`, `list`, `search`, `write`, `edit`, `run`, `tail`, `stop` and `machine_capacity` as
    * an allowlist offers them, in that order: described, never run; an edge runs them
    * ([[allowlisted]]). None asks
    * first; `write`, `edit`, `run` and `stop` are still bound only to a call stamped at
    * [[Integrity.Member]] or above. `run` takes a program and its arguments, no shell line, its
    * description lists what `allowlist` permits, and its `timeout` is at most the allowlist's
    * longest; a command still going after its `wait` answers with an id `tail` and `stop` take.
    */
  def allowlistedHosted(allowlist: Allowlist): Vector[Tool.Offered] =
    Vector(
      readHosted,
      listHosted,
      searchHosted,
      freeWrite,
      freeEdit,
      argvRunHosted(allowlist),
      tailHosted,
      stopHosted,
      capacityHosted
    )

  /** The tools [[allowlistedHosted]] describes for `runs.allowlist`, each `run` refused, running
    * nothing, when `runs` does not permit it (naming what its list admits instead) or `guard`,
    * judging it at `at`, does not clear it (in the guard's words, [[MachineGuard.Verdict.why]]),
    * or its turn was given that refusal before ([[Refusals]]); a shell read of `sources`' files
    * answering after the line naming what reads them ([[SourceTools.line]]) when `guard`'s
    * classifier finds it one at [[SourceTools.Points]] ([[SourceTools.question]]), or, when it
    * gives no answer, the rule does ([[SourceTools.ruled]]); a `git commit` refused, starting
    * nothing, while `tree` reads files it would leave out, or, with `compile`, while that command,
    * started through `runs` for at most [[Shell.Longest]], does not exit 0; a `run` of several
    * commands starting each only when the one before it exited 0, every one of them checked
    * against `runs`' allowlist before any starts, `wait` the whole call's, each command waited on
    * for what `clock` reads is left of it; `tail` and `stop` reaching only what `runs` started;
    * and `machine_capacity` answering how the machine's capacity stands as commands at `runsAt` see
    * it ([[grit.core.host.CapacityStanding.seenFrom]]). `Left` names a tool that cannot be offered with the
    * others.
    */
  def allowlisted(
      ws: Workspace^,
      edits: Edits^,
      runs: Allowlisted^,
      guard: MachineGuard^,
      at: Classification,
      refusals: Refusals^,
      sources: Option[SourceTools],
      tree: Uncommitted^,
      compile: Option[Argv],
      clock: Clock^,
      admissions: Admissions^,
      runsAt: Place
  ): Either[
    SetRefusal,
    Toolbox[caps.CapSet^{ws, edits, runs, guard, refusals, tree, clock, admissions}]
  ] =
    Toolbox.of(
      read(ws, sources),
      list(ws),
      search(ws),
      writing(freeWrite, edits),
      editing(freeEdit, edits),
      argvRun(runs, guard, at, refusals, sources, tree, compile, clock),
      tail(runs),
      stop(runs),
      capacity(admissions, runsAt, clock)
    )

  /** `read` as the engine offers it: an edge runs it ([[read]]). */
  lazy val readHosted: Hosted[ReadArgs] =
    new Hosted(
      ToolSpec(
        ToolName("read"),
        s"Read a UTF-8 text file in the checkout, from line `offset`: $ReadPage lines, or " +
          "`limit` lines, and at most " + limits + ". When lines are left out, a note after " +
          "the text says which lines were shown, of how many, and the offset to continue " +
          "from. Each line is shown as its number, right-aligned, a tab, then its " +
          "text, numbered from 1 as `search` numbers them; the number and tab are not part " +
          "of the file. Fails when the file does not exist, is a " +
          s"directory, is over ${mb(Workspace.MaxFileBytes)} or is not UTF-8, or when " +
          "`offset` is past its end." + pathRule,
        Args
          .of(
            (
              path = Field.text("The file, relative to the checkout's root."),
              offset =
                Field.count("The line to start at, counting from 1.", 1, Int.MaxValue).optional,
              limit = Field
                .count(s"The most lines to read; $ReadPage when not given.", 1, Clipped.MaxLines)
                .optional
            )
          )
          .refine(a => located(a.path).map(p => (path = p, offset = a.offset, limit = a.limit))),
        // Running it twice leaves what running it once does.
        retry = Retry.Rerun
      ),
      Gate.Free,
      a => RelPath.value(a.path) + a.offset.fold("")(o => s":$o"),
      Believed.At(Integrity.Member)
    ).logging((a, _, _) => Some(Unrecorded.read(Event.Shape.Path, RelPath.value(a.path))))

  /** `read` over `ws`. A read that gave no `limit` and left lines out ends with `sources`'
    * [[SourceTools.paged]], in brackets on its own line after the workspace's note.
    */
  def read(ws: Workspace^, sources: Option[SourceTools]): Tool[ReadArgs]^{ws} =
    readHosted.over(a =>
      outcome(ws.read(a.path, Lines.of(a.offset.getOrElse(1), Some(a.limit.getOrElse(ReadPage)))))(
        c => c.show + sourceNote(a, c, sources).fold("")(line => s"\n[$line]")
      )
    )

  /** What a read that gave no `limit` and left lines out, of one of `sources`' files, says after
    * the workspace's note: [[SourceTools.paged]].
    */
  private def sourceNote(
      a: ReadArgs,
      read: Clipped,
      sources: Option[SourceTools]
  ): Option[String] =
    if (a.limit.nonEmpty || read.hint.isEmpty) None
    else sources.flatMap(_.paged(a.path))

  /** `list` as the engine offers it: an edge runs it ([[list]]). */
  lazy val listHosted: Hosted[ListArgs] =
    new Hosted(
      ToolSpec(
        ToolName("list"),
        "List the files and directories under a directory of the checkout, as paths " +
          "relative to it, sorted, directories ending in `/`. `depth` 1 lists its own " +
          "entries; each level more goes one directory deeper. Hidden directories (such as " +
          ".git) and node_modules, out and target are listed but not entered. Shows at most " +
          s"$limits. Fails when the directory does not exist or is a file." + pathRule,
        Args
          .of(
            (
              path = Field
                .text("The directory, relative to the checkout's root; `.` for the root.")
                .optional,
              depth =
                Field.count("How many levels down to list; 1 when not given.", 1, MaxDepth).optional
            )
          )
          .refine(a =>
            located(a.path.getOrElse(".")).map(p => (path = p, depth = a.depth.getOrElse(1)))
          ),
        // Running it twice leaves what running it once does.
        retry = Retry.Rerun
      ),
      Gate.Free,
      a => RelPath.value(a.path),
      Believed.At(Integrity.Member)
    ).logging((a, _, _) => Some(Unrecorded.read(Event.Shape.Path, RelPath.value(a.path))))

  def list(ws: Workspace^): Tool[ListArgs]^{ws} =
    listHosted.over(a => outcome(ws.list(a.path, a.depth))(_.show))

  /** `search` as the engine offers it: an edge runs it ([[search]]). */
  lazy val searchHosted: Hosted[SearchArgs] =
    new Hosted(
      ToolSpec(
        ToolName("search"),
        "Find the lines matching a Java regular expression in the files under a path of " +
          "the checkout (a directory, or one file). Each match is shown as " +
          "`path:line: text`, in path order; a match anywhere in the line counts. Skips .env " +
          "files, links, hidden directories (such as .git), node_modules, out and target, " +
          s"files over ${mb(Workspace.MaxFileBytes)} and files that are not UTF-8. A line is " +
          s"cut at ${Workspace.MaxLineChars} characters. Shows at most " +
          s"${Workspace.SearchLines} matches and ${Workspace.SearchBytes / 1024} KB; when more " +
          "match, it shows each file's first matches, as many as fit, and how many more each " +
          "file has, so you can narrow the path or the pattern. Says \"No matches.\" when none match. Fails when the pattern is not a " +
          "valid regular expression or the path does not exist." + pathRule,
        Args
          .of(
            (
              pattern = Field.text("The regular expression, in Java's syntax."),
              path = Field
                .text("Where to search, relative to the checkout's root; `.` for all of it.")
                .optional
            )
          )
          .refine(a => located(a.path.getOrElse(".")).map(p => (pattern = a.pattern, path = p))),
        // Running it twice leaves what running it once does.
        retry = Retry.Rerun
      ),
      Gate.Free,
      a => s"\"${a.pattern}\" ${RelPath.value(a.path)}",
      Believed.At(Integrity.Member)
    ).logging((a, _, _) => Some(Unrecorded.read(Event.Shape.Named, a.pattern)))

  def search(ws: Workspace^): Tool[SearchArgs]^{ws} =
    searchHosted.over(a => outcome(ws.search(a.pattern, a.path))(_.show))

  /** `write` as the engine offers it: an edge runs it ([[write]]). */
  lazy val writeHosted: Hosted[WriteArgs] =
    writeAs(Gate.Ask(a => {
      val lines = Clipped.lines(a.content)
      s"Write ${RelPath.value(a.path)} (${Words.counted(lines.size, "line")}):\n" +
        preview(lines, "+ ")
    }))

  def write(edits: Edits^): Tool[WriteArgs]^{edits} = writing(writeHosted, edits)

  /** `write` as an allowlisted set offers it: asking no one. */
  private lazy val freeWrite: Hosted[WriteArgs] = writeAs(Gate.Free)

  private def writeAs(gate: Gate[WriteArgs]): Hosted[WriteArgs] =
    new Hosted(
      ToolSpec(
        ToolName("write"),
        "Make `content` the whole of a file in the checkout, creating it and any missing " +
          "directory above it, or replacing what it held. `content` is the file's text " +
          "only: never the line numbers and tabs `read` shows. To change part of a file, " +
          "use `edit`. Fails when the path is a directory or a " +
          "directory on the way is a file." + pathRule,
        Args
          .of(
            (
              path = Field.text("The file, relative to the checkout's root."),
              content = Field.text("The file's whole new text.")
            )
          )
          .refine(a => located(a.path).map(p => (path = p, content = a.content))),
        // Running it twice leaves what running it once does.
        retry = Retry.Rerun,
        action = Some("write files")
      ),
      gate,
      a => RelPath.value(a.path),
      Believed.At(Integrity.Member)
    ).requiring(Integrity.Member)
      .logging((a, _, _) => Some(Unrecorded.edited(RelPath.value(a.path))))
      .changing

  private def writing(hosted: Hosted[WriteArgs], edits: Edits^): Tool[WriteArgs]^{edits} =
    hosted.over(a =>
      outcome(edits.write(a.path, a.content))(_ =>
        s"Wrote ${RelPath.value(a.path)}: ${Words.counted(Clipped.lines(a.content).size, "line")}."
      )
    )

  /** `edit` as the engine offers it: an edge runs it ([[edit]]). */
  lazy val editHosted: Hosted[EditArgs] =
    editAs(Gate.Ask(a => {
      val shown = a.edits.zipWithIndex.map { (e, i) =>
        s"@@ edits[$i]\n" + preview(Clipped.lines(e.oldText), "- ") + "\n" +
          preview(Clipped.lines(e.newText), "+ ")
      }
      s"Edit ${RelPath.value(a.path)} (${Words.counted(a.edits.size, "replacement")}):\n" +
        shown.mkString("\n")
    }))

  def edit(edits: Edits^): Tool[EditArgs]^{edits} = editing(editHosted, edits)

  /** `edit` as an allowlisted set offers it: asking no one. */
  private lazy val freeEdit: Hosted[EditArgs] = editAs(Gate.Free)

  private def editAs(gate: Gate[EditArgs]): Hosted[EditArgs] =
    new Hosted(
      ToolSpec(
        ToolName("edit"),
        "Change a file in the checkout by replacing passages of it: give `path` and `edits`, " +
          "or, for one passage, `path`, `oldText` and `newText`. Every `oldText` is " +
          "matched against the file as it was before this call, exactly, whitespace and " +
          "line breaks included; each must occur exactly once, and no two may overlap. " +
          "`oldText` and `newText` are the file's text only: leave out the line number and " +
          "tab `read` shows before each line. All " +
          "the edits apply, or none does. Line endings (\\r\\n or \\n) and a byte order " +
          "mark are kept. Fails, naming the edit by its " +
          "index from 0, when an `oldText` is empty, not found (saying so when it carries " +
          "`read`'s line numbers), or found more than once, " +
          "when two edits overlap, or when the edits change nothing; also when the file " +
          s"does not exist, is a directory, is over ${mb(Workspace.MaxFileBytes)} or is not " +
          "UTF-8." + pathRule,
        Args
          .of(
            (
              path = Field.text("The file, relative to the checkout's root.").optional,
              edits = Field
                .each(
                  "The passages to replace, each found exactly once in the file. For one " +
                    "passage, `oldText` and `newText` may stand in its place.",
                  replacement
                )
                .optional,
              oldText = Field
                .text(
                  "With `newText`, in place of `edits`: the one passage to replace, as an " +
                    "edit's `oldText` is."
                )
                .optional,
              newText = Field
                .text("With `oldText`, in place of `edits`: what replaces it.")
                .optional
            )
          )
          .refine(a => edited(a.path, a.edits, a.oldText, a.newText))
      ),
      gate,
      a => RelPath.value(a.path),
      Believed.At(Integrity.Member)
    ).requiring(Integrity.Member)
      .logging((a, _, _) => Some(Unrecorded.edited(RelPath.value(a.path))))
      .changing

  private def editing(hosted: Hosted[EditArgs], edits: Edits^): Tool[EditArgs]^{edits} =
    hosted.over(a =>
      edits.edit(a.path, a.edits) match {
        case Left(error) => Outcome.Failed(error.message)
        case Right(done) =>
          val on = done.at.mkString(", ")
          Outcome
            .Done(
              s"Edited ${RelPath.value(a.path)}: ${Words.counted(done.at.size, "replacement")}, " +
                s"starting on line${if (done.at.size == 1) "" else "s"} $on."
            )
            .saying(a.said)
      }
    )

  /** `edit`'s arguments as sent: its file, as `path` or as every edit's own `path` naming the
    * same file, and its passages, as `edits` or as one `oldText` with its `newText`; with the
    * sentence saying how the file was read when an edit named it.
    */
  private def edited(
      path: Option[String],
      edits: Option[List[EditItem]],
      oldText: Option[String],
      newText: Option[String]
  ): Either[ArgsError, EditArgs] = {
    val items: Either[ArgsError, List[EditItem]] = (edits, oldText, newText) match {
      case (Some(listed), None, None) => Right(listed)
      case (Some(_), o, _) =>
        Left(
          ArgsError.Refused(
            if (o.isDefined) "oldText" else "newText",
            "Give `edits`, or one `oldText` with its `newText` in its place, not both."
          )
        )
      case (None, Some(o), Some(n)) => Right(List((oldText = o, newText = n, path = None)))
      case (None, Some(_), None) => Left(ArgsError.Missing("newText", "text"))
      case (None, None, Some(_)) => Left(ArgsError.Missing("oldText", "text"))
      case (None, None, None) =>
        Left(
          ArgsError.Missing(
            "edits",
            "a list of at least 1 objects, or `oldText` and `newText` in its place"
          )
        )
    }
    items.flatMap { listed =>
      val named = listed.zipWithIndex.flatMap((e, i) => e.path.map(p => (p, i)))
      for {
        sent <- path.orElse(named.headOption.map(_._1)).toRight(ArgsError.Missing("path", "text"))
        file <- located(sent)
        _ <- named.foldLeft[Either[ArgsError, Unit]](Right(())) { case (acc, (p, i)) =>
          acc.flatMap(_ =>
            located(p).toOption.filter(_ == file).map(_ => ()).toRight {
              val field = s"edits[$i].path"
              ArgsError.Refused(
                field,
                s"`$field` names `$p`, not the call's file `${RelPath.value(file)}`: one call " +
                  s"edits one file, so edit `$p` in a call of its own."
              )
            }
          )
        }
      } yield (
        path = file,
        edits = listed.map(e => Replace(e.oldText, e.newText)),
        said =
          if (named.isEmpty) Nil
          else if (path.isEmpty)
            List(
              "The file was read from the edits' `path`: give it once, as `path` beside `edits`."
            )
          else
            List(
              "The edits' `path` named the call's file again: give it once, as `path` beside " +
                "`edits`."
            )
      )
    }
  }

  /** One of `edit`'s `edits` as sent ([[replacement]]). */
  private type EditItem = (oldText: String, newText: String, path: Option[String])

  /** `run` as the engine offers it: an edge runs it ([[run]]). */
  lazy val runHosted: Hosted[RunArgs] =
    new Hosted(
      ToolSpec(
        ToolName("run"),
        "Run a shell command (sh -c) in the checkout's root, with nothing on its input, " +
          "and return its exit code and its output and errors, interleaved. A non-zero exit " +
          "is returned, not an error. Shows at most the last " + limits + " of output; " +
          "narrow a long output with grep, head or tail. Fails when " +
          s"the command runs past `timeout` (${DefaultTimeout.toSeconds} seconds when not " +
          "given), killing it and everything it started and returning its output so far, " +
          "or when it cannot start.",
        Args
          .of(
            (
              command = Field.text("The command, as sh reads it."),
              timeout = Field
                .count(
                  s"The most seconds it may run; ${DefaultTimeout.toSeconds} when not given.",
                  1,
                  Shell.Longest.toSeconds.toInt
                )
                .optional
            )
          )
          .map(a => (command = a.command, timeout = a.timeout.fold(DefaultTimeout)(_.seconds)))
      ),
      Gate.Ask(a => s"Run in the checkout (timeout ${a.timeout.toSeconds} s):\n${a.command}"),
      a => a.command,
      Believed.At(Integrity.Member)
    ).requiring(Integrity.Member)
      // A command line is content, never a shape; a commit's sha and subject are its own.
      .logging((a, at, shown) =>
        Some(
          committed(at, Commits.findFirstIn(a.command).nonEmpty, shown)
            .getOrElse(Unrecorded.Ran(Event.Shape.Empty))
        )
      )
      .changing

  def run(shell: Shell^): Tool[RunArgs]^{shell} =
    runHosted.over(a => outcome(shell.run(a.command, a.timeout))(answered))

  /** `run` as an allowlisted set offers it: asking no one, taking the commands it starts, its
    * description listing what `allowlist` permits.
    */
  private def argvRunHosted(allowlist: Allowlist): Hosted[ArgvArgs] = {
    val longest = allowlist.longest
    // The machine guard's reads this list admits, as the model is told of them.
    val listed = ShellReads.Rules.collect {
      case Allowlist.Rule.Leading(argv)
          if Argv.of(argv.program, (argv.args :+ "x")*).exists(allowlist.permits) =>
        s"`${argv.written}`"
    }
    val reads = listed match {
      case init :+ last =>
        s" A read (${if (init.isEmpty) last else s"${init.mkString(", ")} or $last"}) is " +
          "refused, running nothing, when an argument leads outside the checkout or names a " +
          "secrets file (.env or .env.*)."
      case _ => ""
    }
    // How a command under an outside rule runs (Allowlisted.start), said only where one is.
    val outside =
      if (allowlist.outside.isEmpty) ""
      else
        " An (outside) command prints text from outside the repository. Its output is kept in no " +
          "file, and it is stopped when `wait` runs out."
    new Hosted(
      ToolSpec(
        ToolName("run"),
        "Run a program from the list below in the checkout's root, with nothing on its " +
          "input, and return its exit code and its output and errors, interleaved. " +
          "`program` and `args` are passed as they are, with no shell: no pipes, `&&`, " +
          "redirects, globs or variables; use `search` and `read` for what those were for; use " +
          "`then`. `then` lists up to 4 more commands to run after this one, in order, each from " +
          "the list and each checked as this one is. Each starts only if the one before it " +
          "exited 0; the answer gives every command's exit code and output, and says which did " +
          "not run. Use it for steps that follow each other: a compile, its tests, `git add`, " +
          "`git commit`. `git commit` may only be the last. `wait` is for all of them together; " +
          "`timeout` is for each. " +
          "A non-zero exit is returned, not an error. An output over " +
          s"${RunAnswer.WholeBytes / 1024} KB is answered with its size, its lines that look " +
          "like errors, warnings or failing tests, each after its line number, and up to its " +
          s"last ${Clipped.TailLines} lines. All of it is in a file in the checkout the answer " +
          s"names, for `read` and `search`, kept until ${Runs.MostEnded} newer commands have " +
          "ended. Give `git commit` its message with `-m`: no editor can open. A " +
          "`git commit`, `--amend` included, is refused, committing nothing, while a file git " +
          "neither tracks nor ignores is in the checkout, or a tracked file has changes not " +
          "staged (with `-a`, only the first); then, where the repository declares a compile, " +
          "it runs that first and is refused when it fails. Either refusal lists what to fix. " +
          "Waits up " +
          s"to `wait` seconds (${Runs.Wait.toSeconds} when not given): a command still running " +
          "then keeps running, and the answer gives its id and its output so far; follow it " +
          s"with `tail`, or end it with `stop`. At most ${Runs.Most} commands run at once in a " +
          "checkout. Fails, running nothing, when the command is not on the list or " +
          s"${Runs.Most} are already running, and when it cannot start; a refusal says what " +
          "runs instead, and when it was refused before this turn. Before it starts, a " +
          "command that is not one of the reads the check clears by itself, with every " +
          "argument inside the checkout, is checked for harm to this machine beyond the " +
          "checkout, and refused, running nothing, if it would change files outside it, " +
          "rewrite what other checkouts share, stop other processes, or change another " +
          s"machine.$reads A command is killed " +
          "with everything it started when it runs past `timeout` (at most " +
          s"${longest.toSeconds} seconds, and that when not given) or its output passes " +
          s"${mb(Workspace.MaxFileBytes)}.$outside The commands it runs, where `…` stands for " +
          "any further arguments:\n" +
          allowlist.rules
            .map(r => s"- ${r.listed}${if (allowlist.outside.contains(r)) " (outside)" else ""}")
            .mkString("\n"),
        Args
          .of(
            (
              program = Field.text("The program, written as the list writes it."),
              args = Field
                .texts("Its arguments, in order, each passed as one word.", 0, MaxArgs)
                .optional,
              `then` = Field
                .each(
                  "Commands to run after this one, each a `program` and its `args`.",
                  thenCommand,
                  0
                )
                .optional,
              timeout = Field
                .count(
                  s"The most seconds it may run, waited on or not; ${longest.toSeconds} when " +
                    "not given.",
                  1,
                  longest.toSeconds.toInt
                )
                .optional,
              wait = waitField(
                "The most seconds to wait for it to end before answering with its id; " +
                  s"${Runs.Wait.toSeconds} when not given."
              )
            )
          )
          .refine(a =>
            command(a.program, a.args, "program").flatMap { sent =>
              val read = plainly(sent, allowlist)
              afterwards(a.`then`.getOrElse(Nil)).flatMap { after =>
                Commands
                  .of(read.argv, after.toVector)
                  .left
                  .map(why => ArgsError.Refused("then", why))
                  .map { commands =>
                    val waited = waiting(a.wait, Runs.Wait)
                    (
                      commands = commands,
                      timeout = a.timeout.fold(longest)(_.seconds),
                      wait = waited.wait,
                      said = read.said ++ waited.said
                    )
                  }
              }
            }
          )
      ),
      Gate.Free,
      a => a.commands.all.map(_.written).mkString(" then "),
      Believed.At(Integrity.Member)
    ).requiring(Integrity.Member)
      // What the commands print is believed at the least of what each one's rule declares.
      .believing(a =>
        Believed.At(
          a.commands.rest.foldLeft(allowlist.believed(a.commands.first))((at, c) =>
            at.meet(allowlist.believed(c))
          )
        )
      )
      // A command is content, never a shape; a commit's sha and subject are its own.
      .logging((a, at, shown) =>
        Some(
          committed(at, Commands.commits(a.commands.last), lastAnswer(a.commands, shown))
            .getOrElse(Unrecorded.Ran(Event.Shape.Empty))
        )
      )
      .changing
  }

  // The allowlist first, so the guard judges only what may start at all.
  private def argvRun(
      runs: Allowlisted^,
      guard: MachineGuard^,
      classification: Classification,
      refusals: Refusals^,
      sources: Option[SourceTools],
      tree: Uncommitted^,
      compile: Option[Argv],
      clock: Clock^
  ): Tool[ArgvArgs]^{runs, guard, refusals, tree, clock} =
    argvRunHosted(runs.allowlist).calling { (a, at) =>
      val commands = a.commands
      // Whether the answer answers for more than one command, each after its argv.
      val several = commands.rest.nonEmpty
      // Each command's share of what an answer shows whole.
      val share = RunAnswer.WholeBytes / commands.all.size
      // The line a shell read of `sources`' files answers after: asked of the guard's
      // classifier, by rule when it gives no answer.
      def line(argv: Argv): String =
        sources.flatMap(s => s.sources.read(argv).map((s, _))).fold("") { (s, read) =>
          val points = guard
            .ask(argv, classification, s.question)
            .fold(_ => s.sources.ruled(argv, read), _.value >= SourceTools.Points)
          if (points) s.line(read) + "\n" else ""
        }
      // A command's block of the answer: its argv first when the call starts several.
      def lead(argv: Argv): String = if (several) s"`${argv.written}`\n" else ""
      // How the call's wait stands: each command waited on for what is left of it.
      val began = clock.millis()
      def left: FiniteDuration = {
        val spent = (clock.millis() - began).millis
        if (spent >= a.wait) Duration.Zero else a.wait - spent
      }
      // `said`, and when `subject` was refused before this turn, that it was.
      def refused(subject: String, said: String, again: Int -> String): String = {
        val before = refusals.again(at.turn, subject)
        if (before == 0) said else said + again(before + 1)
      }
      // What a command of the call, or one of the commits before it, answered, with the argv
      // naming it when the call starts several.
      def went(argv: Argv)(answer: String, next: Boolean, failed: Boolean): Went =
        Went(lead(argv) + answer, next, failed)
      def stopped(argv: Argv, why: String): Went = went(argv)(why, next = false, failed = true)
      // The command started, and judged by the machine guard in the caller.
      def started(argv: Argv): Went =
        runs
          .start(argv, a.timeout, left)
          .fold(
            e => stopped(argv, e.message),
            {
              case Allowlisted.Started.Kept(id, status) =>
                val (answer, failed) = standing(id, status, line(argv), share)
                went(argv)(
                  answer,
                  next = status match {
                    case RunStatus.Ended(0, _) => true
                    case _ => false
                  },
                  failed
                )
              case Allowlisted.Started.Once(ran) =>
                val (answer, failed) = ranOnce(ran, line(argv), share)
                went(argv)(
                  answer,
                  next = ran match {
                    case RanOnce.Ended(0, _) => true
                    case _ => false
                  },
                  failed
                )
            }
          )
      // The declared compile, the guard not asked: the deployment chose it.
      def compiled(argv: Argv): Went = compile.fold(started(argv)) { c =>
        val limit = Shell.Longest.min(runs.allowlist.longest)
        runs
          .start(c, limit, limit + CommitCheck.Grace)
          .fold(
            e => stopped(argv, CommitCheck.unchecked(s"`${c.written}`", e)),
            {
              case Allowlisted.Started.Once(ran) =>
                ran match {
                  case RanOnce.Ended(0, _) => started(argv)
                  case RanOnce.Ended(exit, text) =>
                    stopped(
                      argv,
                      s"${CommitCheck.failed(c, exit)} " +
                        RunAnswer.unfiled("Output", text, failed = true, share)
                    )
                  case RanOnce.TimedOut(after, text) =>
                    stopped(
                      argv,
                      s"${CommitCheck.timedOut(c, after)} " +
                        RunAnswer.unfiled("Its output until then", text, failed = true, share)
                    )
                  // Past its wait, which outlasts its timeout: stopped, as if it timed out.
                  case RanOnce.Stopped(text) =>
                    stopped(
                      argv,
                      s"${CommitCheck.timedOut(c, limit)} " +
                        RunAnswer.unfiled("Its output until then", text, failed = true, share)
                    )
                  case RanOnce.Unstarted =>
                    stopped(argv, CommitCheck.unchecked(s"`${c.written}`", HostError.Failed(Busy)))
                }
              case s: Allowlisted.Started.Kept =>
                s.status match {
                  case RunStatus.Ended(0, _) => started(argv)
                  case RunStatus.Ended(exit, output) =>
                    stopped(
                      argv,
                      s"${CommitCheck.failed(c, exit)} " +
                        RunAnswer.of("Output", output, failed = true, share)
                    )
                  case RunStatus.TimedOut(after, output) =>
                    stopped(
                      argv,
                      s"${CommitCheck.timedOut(c, after)} " +
                        RunAnswer.of("Its output until then", output, failed = true, share)
                    )
                  // Past its wait, which outlasts its timeout: stopped, as if it timed out.
                  case RunStatus.Going(_, _, output) =>
                    val _ = runs.stop(s.id)
                    stopped(
                      argv,
                      s"${CommitCheck.timedOut(c, limit)} " +
                        RunAnswer.of("Its output until then", output, failed = true, share)
                    )
                  // Past its wait, still not admitted: stopped, as a run still going is, so the
                  // whole call stays within its bound.
                  case RunStatus.Queued(request, waited, totals) =>
                    val _ = runs.stop(s.id)
                    stopped(
                      argv,
                      CommitCheck.unchecked(
                        s"`${c.written}`",
                        HostError.Unadmitted(NotAdmitted.ResourceLimit(request, waited, totals))
                      )
                    )
                  case RunStatus.Stopped(after, _) =>
                    stopped(
                      argv,
                      CommitCheck.unchecked(
                        s"`${c.written}`",
                        HostError.Failed(s"It was stopped after ${after.toSeconds} seconds.")
                      )
                    )
                }
            }
          )
      }
      // A commit is started only when it would leave out no file, and its compile passes.
      def committing(argv: Argv): Went =
        tree.read.fold(
          e => stopped(argv, CommitCheck.unchecked(CommitCheck.Tree, e)),
          files =>
            CommitCheck
              .refusal(CommitCheck.leftOut(argv, files))
              .fold(compiled(argv))(stopped(argv, _))
        )
      // One command, judged just before it starts, as a call's only command always was.
      def one(argv: Argv): Went =
        guard
          .judge(argv, classification)
          .why
          .fold(if (Commands.commits(argv)) committing(argv) else started(argv))(why =>
            stopped(argv, refused(s"guard ${argv.written}", why, _ => RunRefusals.Again))
          )
      // What `allowlist` says of `argv`, when it does not permit it.
      def unpermitted(argv: Argv): String =
        runs.allowlist.wanting(argv) match {
          case Some(what) =>
            val unfinished = HostError.Unfinished(argv, what)
            refused(argv.program, unfinished.message, RunRefusals.repeated(argv.program, _))
          case None =>
            val hint = RunRefusals.unlisted(argv, runs.allowlist)
            refused(
              hint.subject,
              s"${HostError.Unlisted(argv).message} ${hint.said}",
              RunRefusals.repeated(hint.subject, _)
            )
        }
      // `todo`'s commands run, each starting only when the one before exited 0, until one does
      // not: the answer's blocks so far, and the last command's own.
      def next(todo: Vector[Argv], blocks: Vector[String], last: Went): (Vector[String], Went) =
        todo.headOption.fold((blocks, last)) { argv =>
          val went = one(argv)
          next(if (went.next) todo.drop(1) else Vector.empty, blocks :+ went.answer, went)
        }
      val answer =
        commands.all.find(argv => !runs.allowlist.permits(argv)) match {
          case Some(argv) => Outcome.Failed(unpermitted(argv))
          case None =>
            val first = one(commands.first)
            val (blocks, last) =
              next(if (first.next) commands.rest else Vector.empty, Vector(first.answer), first)
            val unrun = commands.all.drop(blocks.size)
            val whole = blocks.foldLeft("")(joined)
            val stated =
              if (unrun.isEmpty) whole
              else
                joined(
                  whole,
                  s"Not run: ${unrun.map(argv => s"`${argv.written}`").mkString(", ")}. Each " +
                    "command starts only when the one before it exits 0."
                )
            if (last.failed) Outcome.Failed(stated) else Outcome.Done(stated)
        }
      answer.saying(a.said)
    }

  /** One command of a `run` call as it went: what its block of the answer says, whether the
    * command after it starts (this one exited 0), and whether the call fails with it.
    */
  private final case class Went(answer: String, next: Boolean, failed: Boolean) extends caps.Pure

  /** `all` and `answer` as one answer: `answer` in a paragraph after `all`. */
  private def joined(all: String, answer: String): String =
    if (all.isEmpty) answer
    else if (all.endsWith("\n")) s"$all\n$answer"
    else s"$all\n\n$answer"

  /** `shown`, an answer of `commands`: its last command's own, with what came before it left
    * out, or `shown` itself for a call that started one command.
    */
  private def lastAnswer(commands: Commands, shown: String): String =
    if (commands.rest.isEmpty) shown
    else {
      val head = s"`${commands.last.written}`\n"
      shown.lastIndexOf(head) match {
        case -1 => shown
        case at => shown.substring(at + head.length)
      }
    }

  /** One of `run`'s `then` commands, as the model sends it. */
  private type ThenArgs = (program: String, args: Option[List[String]])

  /** What one of `run`'s `then` commands takes: a `program` and its `args`. */
  private val thenCommand: Args[ThenArgs] = Args.of(
    (
      program = Field.text("The program, written as the list writes it."),
      args = Field.texts("Its arguments, in order, each passed as one word.", 0, MaxArgs).optional
    )
  )

  /** `program` and `args` as one command of `run`'s call, refused as `field`. */
  private def command(
      program: String,
      args: Option[List[String]],
      field: String
  ): Either[ArgsError, Argv] =
    Argv
      .of(program, args.getOrElse(Nil)*)
      .left
      .map(why => ArgsError.Refused(field, s"The command cannot run: $why."))

  /** `sent`: `run`'s `then` commands as argvs, in order, each refused at its own path. */
  private def afterwards(sent: List[ThenArgs]): Either[ArgsError, List[Argv]] =
    sent.zipWithIndex.foldRight[Either[ArgsError, List[Argv]]](Right(Nil)) { case ((c, i), acc) =>
      command(c.program, c.args, s"then[$i].program").flatMap(argv => acc.map(argv :: _))
    }

  /** `sent` as `allowlist` permits it, with the sentences saying how it was read, when a plain
    * slip is plain to undo. When `sent` is not permitted: a program sent with its arguments,
    * every word of it plain (no shell text); the program's name repeated as its first argument;
    * or a program written without its directory, the last part of one listed program alone.
    * Then, permitted or not, of a build (a rule [[Allowlist.cleared]] clears): another build
    * sent as its first argument, run as that build, or its own name repeated there, left out.
    * As sent, nothing said, otherwise.
    */
  private def plainly(sent: Argv, allowlist: Allowlist): (argv: Argv, said: List[String]) = {
    val slipped =
      if (allowlist.permits(sent)) None
      else
        unsplit(sent)
          .orElse(unrepeated(sent))
          .orElse(undirected(sent, allowlist))
          .filter((argv, _) => allowlist.permits(argv))
    val (read, first) = slipped.fold((sent, List.empty[String]))((a, s) => (a, List(s)))
    unbuilt(read, allowlist) match {
      case Some((argv, said)) => (argv = argv, said = first :+ said)
      case None => (argv = read, said = first)
    }
  }

  /** `sent`'s program split at its spaces, every word plain, the rest moved first among its
    * arguments; `None` when it has no space or a word is not plain.
    */
  private def unsplit(sent: Argv): Option[(Argv, String)] = {
    val words = sent.program.split(' ').toList.filter(_.nonEmpty)
    words match {
      case program :: moved if moved.nonEmpty && words.forall(PlainWord.matches) =>
        Argv
          .of(program, (moved ++ sent.args)*)
          .toOption
          .map(argv =>
            (
              argv,
              s"`program` takes the program alone, so `${sent.program}` ran as `program` " +
                s"`$program` with `${moved.mkString(" ")}` first among `args`."
            )
          )
      case _ => None
    }
  }

  /** `sent` without its first argument when that repeats its program. */
  private def unrepeated(sent: Argv): Option[(Argv, String)] =
    sent.args match {
      case first :: rest if first == sent.program =>
        Argv
          .of(sent.program, rest*)
          .toOption
          .map(argv =>
            (
              argv,
              s"`args` holds what follows the program, so its first `${sent.program}`, which " +
                "repeated `program`, was left out."
            )
          )
      case _ => None
    }

  /** `sent` run as the one program `allowlist` lists whose last part is `sent`'s program, when
    * that is written without a directory.
    */
  private def undirected(sent: Argv, allowlist: Allowlist): Option[(Argv, String)] =
    if (sent.program.contains('/')) None
    else
      allowlist.rules.map(programOf).distinct.filter(_.endsWith("/" + sent.program)) match {
        case Vector(listed) =>
          Argv
            .of(listed, sent.args*)
            .toOption
            .map(argv =>
              (
                argv,
                s"`${sent.program}` is not on the list, so it ran as `$listed`, the listed " +
                  "program of that name."
              )
            )
        case _ => None
      }

  /** Of `sent`, a build's command: another build sent as its first argument, run as that build,
    * or its own program's last part repeated there, left out; each only as a build `allowlist`
    * clears permits the result.
    */
  private def unbuilt(sent: Argv, allowlist: Allowlist): Option[(Argv, String)] = {
    def builds(argv: Argv) = allowlist.cleared.exists(_.permits(argv))
    val named = sent.program.split('/').lastOption.getOrElse(sent.program)
    val found = sent.args match {
      case first :: rest if sent.program.contains('/') && first == named =>
        Argv
          .of(sent.program, rest*)
          .toOption
          .map(argv =>
            (
              argv,
              s"`args` holds what follows the program, so its first `$first`, which repeated " +
                s"`program` `${sent.program}`, was left out."
            )
          )
      case first :: rest
          if first != sent.program && allowlist.cleared.exists(programOf(_) == first) =>
        Argv
          .of(first, rest*)
          .toOption
          .map(argv =>
            (
              argv,
              s"`$first` is a program of its own, not an argument of `${sent.program}`, so it " +
                "ran as `program` with the arguments after it."
            )
          )
      case _ => None
    }
    found.filter((argv, _) => builds(sent) && builds(argv))
  }

  /** The program `rule` runs. */
  private def programOf(rule: Allowlist.Rule): String = rule match {
    case Allowlist.Rule.Exactly(argv) => argv.program
    case Allowlist.Rule.Leading(argv) => argv.program
    case Allowlist.Rule.Following(argv, _) => argv.program
  }

  /** A word a shell would read back unchanged, as [[Argv.quote]] leaves one unquoted, or with `=`. */
  private val PlainWord = "[A-Za-z0-9_@%+:,./=-]+".r

  /** A `wait` field meaning `meaning`, taking any whole number of seconds from 0: one past
    * [[Shell.Longest]] is read as it, by [[waiting]].
    */
  private def waitField(meaning: String): Field[Option[Int]] =
    Field
      .count(
        meaning + s" At most ${Shell.Longest.toSeconds}: a longer wait is cut to it.",
        0,
        Int.MaxValue
      )
      .optional

  /** The wait `sent` asks, `absent` when it is not given, cut to [[Shell.Longest]]; with the
    * sentence saying so when it was cut.
    */
  private def waiting(
      sent: Option[Int],
      absent: FiniteDuration
  ): (wait: FiniteDuration, said: List[String]) = {
    val most = Shell.Longest.toSeconds
    sent match {
      case Some(s) if s > most =>
        (
          wait = Shell.Longest,
          said = List(s"`wait` is at most $most seconds, so this waited up to $most, not $s.")
        )
      case _ => (wait = sent.fold(absent)(_.seconds), said = Nil)
    }
  }

  /** `tail` as an allowlisted set offers it: asking no one, bound at any integrity, as `read`. */
  private lazy val tailHosted: Hosted[TailArgs] =
    new Hosted(
      ToolSpec(
        ToolName("tail"),
        "See how a command `run` left running stands: still running, with its output so far, " +
          "or ended, with its exit code and output. Give `wait` to wait up to that many seconds " +
          "for it to end; the answer comes as soon as it does. Shows a long output as `run` " +
          "does. Fails when no command with that id is kept in this checkout: grit restarted " +
          s"since it started, or it ended and was forgotten after ${Runs.MostEnded} newer commands " +
          s"ended; and when its output passed ${mb(Workspace.MaxFileBytes)}, which killed it.",
        Args
          .of(
            (
              id = idField,
              wait = waitField("The most seconds to wait for it to end; 0 when not given.")
            )
          )
          .refine(a =>
            runId(a.id).map { id =>
              val waited = waiting(a.wait, Duration.Zero)
              (id = id, wait = waited.wait, said = waited.said)
            }
          )
      ),
      Gate.Free,
      a => a.id.written,
      Believed.At(Integrity.Member)
    ).logging((_, at, shown) => endedCommit(at, shown))

  /** `stop` as an allowlisted set offers it: asking no one, bound only at member, as `run`. */
  private lazy val stopHosted: Hosted[StopArgs] =
    new Hosted(
      ToolSpec(
        ToolName("stop"),
        "End a command `run` left running, killing it and everything it started, and return " +
          "its output until then, a long one shown as `run` shows it. A command that already " +
          "ended is left as it was, and its exit " +
          "code and output returned. Fails as `tail` does when no command with that id is kept.",
        Args.of((id = idField)).refine(a => runId(a.id).map(id => (id = id)))
      ),
      Gate.Free,
      a => a.id.written,
      Believed.At(Integrity.Member)
    ).requiring(Integrity.Member)
      .logging((_, at, shown) => endedCommit(at, shown))
      // Runs are shared by every conversation at the checkout: ending one changes it.
      .changing

  /** `machine_capacity` as an allowlisted set offers it: asking no one, bound at any integrity,
    * as `tail`.
    */
  private lazy val capacityHosted: Hosted[Unit] =
    new Hosted(
      ToolSpec(
        ToolName("machine_capacity"),
        "How much memory and CPU this machine has free for builds, and what is using it or " +
          "queued for it. Commands this run started are named; others show only what they " +
          "hold. A `run` queued for memory or CPU shows here. Takes no arguments.",
        Args.of(NamedTuple.Empty).map(_ => ())
      ),
      Gate.Free,
      _ => "",
      Believed.At(Integrity.Member)
    )

  private def capacity(
      admissions: Admissions^,
      runsAt: Place,
      clock: Clock^
  ): Tool[Unit]^{admissions, clock} =
    capacityHosted.over(_ =>
      admissions.standing.fold(
        why => Outcome.Failed(NotAdmitted.Unavailable(why).message),
        standing => Outcome.Done(standing.seenFrom(runsAt).written(clock.now()))
      )
    )

  private def tail(runs: Allowlisted^): Tool[TailArgs]^{runs} =
    tailHosted.over(a =>
      runs
        .tail(a.id, a.wait)
        .fold(e => Outcome.Failed(e.message), s => named(a.id, s.argv, s.status))
        .saying(a.said)
    )

  private def stop(runs: Allowlisted^): Tool[StopArgs]^{runs} =
    stopHosted.over(a =>
      runs.stop(a.id).fold(e => Outcome.Failed(e.message), s => named(a.id, s.argv, s.status))
    )

  /** The `id` field `tail` and `stop` take. */
  private val idField = Field.text("The id `run` answered with, such as `3f9a2c1e`.")

  /** `raw` as a run's id, refused as the `id` argument. */
  private def runId(raw: String): Either[ArgsError, RunId] =
    RunId.parse(raw).left.map(why => ArgsError.Refused("id", why))

  /** How the run `id` stands, as the model reads it, after `lead`: its text, and whether the
    * call fails with it. A run past its timeout fails, as one that timed out within the call
    * always has. Its output is shown whole up to `limit` bytes.
    */
  private def standing(
      id: RunId,
      status: RunStatus,
      lead: String,
      limit: Int
  ): (text: String, failed: Boolean) =
    status match {
      case RunStatus.Queued(request, waited, totals) =>
        (
          s"${lead}Not started yet, as `${id.written}`. ${totals.queued(request, waited)}\n\n" +
            s"Call `tail` with id `${id.written}` to see how it stands, giving `wait` to wait " +
            "for it, or `stop` to end it.",
          false
        )
      case RunStatus.Going(elapsed, timeout, output) =>
        val so =
          if (output.text.isEmpty) " No output yet."
          else
            " " + RunAnswer.of("Its output so far", output, failed = false, limit).stripSuffix("\n")
        (
          s"${lead}Still running after ${elapsed.toSeconds} seconds, as `${id.written}`; it is " +
            s"killed at ${timeout.toSeconds} seconds.$so\n\nCall `tail` with id `${id.written}` to " +
            "see how it stands, giving `wait` to wait for it to end, or `stop` to end it.",
          false
        )
      case RunStatus.Ended(exit, output) =>
        (
          lead + (
            if (output.text.isEmpty) s"$ExitLead$exit; no output."
            else s"$ExitLead$exit. " + RunAnswer.of("Output", output, failed = exit != 0, limit)
          ),
          false
        )
      case RunStatus.TimedOut(after, output) =>
        (
          s"$lead$KilledLead${after.toSeconds} seconds. " +
            RunAnswer.of("Its output until then", output, failed = true, limit),
          true
        )
      case RunStatus.Stopped(after, output) =>
        (
          if (output.text.isEmpty) s"${lead}Stopped after ${after.toSeconds} seconds; no output."
          else
            s"${lead}Stopped after ${after.toSeconds} seconds. " +
              RunAnswer.of("Its output until then", output, failed = false, limit),
          false
        )
    }

  /** How a run made once came out, as the model reads it, after `lead`: its text, and whether the
    * call fails with it, as it does for a run killed at its timeout or stopped at its wait. Its
    * output is shown whole up to `limit` bytes, and past it as no file holds it.
    */
  private def ranOnce(ran: RanOnce, lead: String, limit: Int): (text: String, failed: Boolean) =
    ran match {
      case RanOnce.Ended(exit, text) =>
        (
          lead + (
            if (text.isEmpty) s"$ExitLead$exit; no output."
            else s"$ExitLead$exit. " + RunAnswer.unfiled("Output", text, failed = exit != 0, limit)
          ),
          false
        )
      case RanOnce.TimedOut(after, text) =>
        (
          s"$lead$KilledLead${after.toSeconds} seconds. " +
            RunAnswer.unfiled("Its output until then", text, failed = true, limit),
          true
        )
      case RanOnce.Stopped(text) =>
        (
          s"$lead$StoppedAtWait " + (
            if (text.isEmpty) "No output."
            else RunAnswer.unfiled("Its output until then", text, failed = false, limit)
          ),
          true
        )
      case RanOnce.Unstarted => (s"$lead$StoppedAtWait $Busy", true)
    }

  /** What a run made once that was still going or waiting when `wait` ran out is answered with. */
  private val StoppedAtWait: String =
    "Stopped when `wait` ran out: an (outside) command is never left running. Run it again " +
      s"with a longer `wait` (at most ${Shell.Longest.toSeconds} seconds)."

  /** Why a run made once never started. */
  private val Busy: String = "It was not started: the machine was busy."

  /** [[standing]] after a first line naming the command `argv`, as `tail` and `stop` answer. */
  private def named(id: RunId, argv: Argv, status: RunStatus): Outcome = {
    val (text, failed) =
      standing(id, status, s"`${argv.written}`\n", RunAnswer.WholeBytes)
    if (failed) Outcome.Failed(text) else Outcome.Done(text)
  }

  /** The commit an answer of `tail` or `stop` at `at` shows its command made: `shown`'s first
    * line names a `git commit`, and the rest is a run's answer that [[committed]] reads one from.
    * Any other answer logs nothing: `run` logged the command.
    */
  private def endedCommit(at: Place, shown: String): Option[Unrecorded] =
    shown.split("\n", 2).toList match {
      case head :: rest :: Nil =>
        committed(at, Commits.findFirstIn(head.stripPrefix("`").stripSuffix("`")).nonEmpty, rest)
      case _ => None
    }

  /** A finished command as the model reads it: its exit code, then its output. */
  private def answered(ran: Ran): String = {
    val out = ran.output.show
    if (out.isEmpty) s"$ExitLead${ran.exit}; no output."
    else s"$ExitLead${ran.exit}. Output:\n$out"
  }

  /** `Exit code `: what a run's answer begins with, before its exit code. */
  private[tools] val ExitLead: String = "Exit code "

  /** What the answer of a run killed at its timeout begins with, before how long it ran. */
  private[tools] val KilledLead: String = "The command was killed after "

  /** `command` runs `git commit` (first, or after `;`, `&&` or `|`, with any `-C <dir>`). */
  private val Commits = """(?:^|[;&|])\s*git\s+(?:-C\s+\S+\s+)?commit\b""".r

  /** git's line for a commit it made: `[<branch>[ (root-commit)] <sha>] <subject>`. */
  private val Made = """(?m)^\[\S+(?: \(root-commit\))? ([0-9a-f]{7,40})\] (.+)$""".r

  /** The commit a run at the worktree `at` made, read from its answer `shown`: when the command
    * `commits` (runs `git commit`), it exited 0, and git's line for the commit is in its output.
    */
  private def committed(at: Place, commits: Boolean, shown: String): Option[Unrecorded] =
    if (!commits || !Seq(".", ";").exists(e => shown.startsWith(s"${ExitLead}0$e"))) None
    else
      Made
        .findFirstMatchIn(shown)
        .flatMap(m => Event.Shape.committed(at, m.group(1), Some(m.group(2))).toOption)
        .map(Unrecorded.Commit(_))

  /** One of `edit`'s `edits`. A value of its own: built inline inside the outer `Args.of`,
    * its tuple gets a capture-set variable and `Args.Values` does not reduce.
    */
  private val replacement = Args.of(
    (
      oldText = Field.text(
        "The exact text to replace, as it is in the file, without `read`'s line numbers."
      ),
      newText = Field.text("What replaces it."),
      path = Field
        .text("Not needed: `path` names the file. Taken when it names the call's file.")
        .optional
    )
  )

  private val limits =
    s"${Clipped.MaxLines} lines and ${Clipped.MaxBytes / 1024} KB"

  private val pathRule =
    " A path must be relative to the checkout's root and stay inside it, and may not " +
      "name a .env file (.env or .env.*); a link that leads outside the checkout or to " +
      "such a file is refused."

  private def mb(bytes: Long): String = s"${bytes / (1024 * 1024)} MB"

  /** `raw` as a path in the checkout, refused as the `path` argument. */
  private def located(raw: String): Either[ArgsError, RelPath] =
    RelPath.of(raw).left.map(e => ArgsError.Invalid("path", PathAccepts, s"`$raw` (${e.message})"))

  private val PathAccepts =
    "a path relative to the checkout's root that stays inside it and names no .env file"

  private def outcome[A](result: Either[HostError, A])(done: A -> String): Outcome =
    result.fold(e => Outcome.Failed(e.message), a => Outcome.Done(done(a)))

  /** At most [[Preview]] of `lines`, each after `mark`, then how many were left out. */
  private def preview(lines: Vector[String], mark: String): String = {
    val kept = lines.take(Preview).map(mark + _)
    val left = lines.size - kept.size
    (if (left > 0) kept :+ s"  … ${Words.counted(left, "more line")}" else kept).mkString("\n")
  }

}
