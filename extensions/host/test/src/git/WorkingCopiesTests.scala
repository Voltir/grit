package grit.host.git

import java.nio.file.{Files, Path}
import java.time.Instant

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import grit.core.clock.SetClock
import grit.core.host.{Argv, HostError, SetUp, Shutdown}
import grit.core.place.BranchPrefix
import grit.host.checkout.LocalTree
import grit.host.git.GitFixture.*

import utest.*

/** [[WorkingCopies]] over a real git repository. */
object WorkingCopiesTests extends TestSuite {

  /** Returns once `done` holds, polled every 10 ms; fails naming `what` when it has not
    * within 10 s.
    */
  private def within(what: String)(done: => Boolean): Unit = {
    val until = System.nanoTime() + 10.seconds.toNanos
    while (!done && System.nanoTime() < until) Thread.sleep(10)
    if (!done) throw new java.lang.AssertionError(s"waited 10 s for $what")
  }

  private val start = Instant.parse("2026-11-01T00:00:00Z")

  /** Copies of `repo`'s clone on `clock`, their branches under `prefix`. */
  private def over(
      repo: Repo^,
      clock: SetClock,
      prefix: BranchPrefix = BranchPrefix.Grit
  ): WorkingCopies^ =
    new WorkingCopies(
      repository,
      repo.source,
      repo.root,
      prefix,
      repo.processes,
      repo.inCopies,
      clock
    )

  /** `agent`, a prefix other than grit's. */
  private val agent =
    BranchPrefix.of("agent").fold(e => throw new java.lang.AssertionError(e), identity)

  /** `copies`' copy of `name`, which must be made. */
  private def made(copies: WorkingCopies^, name: String): Path =
    copies.opened(work(name)) match {
      case Right(p) => p
      case Left(e) => throw new java.lang.AssertionError(s"$name: ${e.message}")
    }

  /** `grit/{name}` in `repo`'s clone, `commits` empty commits past main, the clone left on main:
    * its tip.
    */
  private def branched(repo: Repo^, name: String, commits: Int): String = {
    val _ = git(repo, repo.source, "checkout", "--quiet", "-B", s"grit/$name", "main")
    for (_ <- 1 to commits) {
      val _ = git(
        repo,
        repo.source,
        "-c",
        "user.name=t",
        "-c",
        "user.email=t@example.com",
        "commit",
        "--quiet",
        "--allow-empty",
        "-m",
        name
      )
    }
    val tip = git(repo, repo.source, "rev-parse", "HEAD").output.text.trim
    val _ = git(repo, repo.source, "checkout", "--quiet", "main")
    tip
  }

  /** `grit/{name}` in `repo`'s clone merged into main with a merge commit of its own, main pushed
    * to origin and fetched: origin's default branch holds all of it, its tip none of it alone.
    */
  private def landed(repo: Repo^, name: String): Unit = {
    val commit = Seq("-c", "user.name=g", "-c", "user.email=g@example.invalid")
    val _ = git(
      repo,
      repo.source,
      (commit ++ Seq("merge", "--quiet", "--no-ff", "-m", s"landed $name", s"grit/$name"))*
    )
    val _ = git(repo, repo.source, "push", "--quiet", "origin", "main")
    val _ = git(repo, repo.source, "fetch", "--quiet", "origin")
  }

  /** `grit/{name}` in `repo`'s clone, one commit past main committed at `epoch` seconds: its tip.
    */
  private def dated(repo: Repo^, name: String, epoch: Long): String = {
    val tree = git(repo, repo.source, "rev-parse", "main^{tree}").output.text.trim
    val parent = git(repo, repo.source, "rev-parse", "main").output.text.trim
    val made = repo.root.resolveSibling(s"commit-$name")
    Files.writeString(
      made,
      s"tree $tree\nparent $parent\nauthor t <t@example.com> $epoch +0000\n" +
        s"committer t <t@example.com> $epoch +0000\n\n$name\n"
    )
    val tip =
      git(repo, repo.source, "hash-object", "-t", "commit", "-w", made.toString).output.text.trim
    val _ = git(repo, repo.source, "update-ref", s"refs/heads/grit/$name", tip)
    tip
  }

  /** Copies of `repo`'s clone on `clock`, their branches under `prefix`, pushed and offered on
    * `remote`, its sweep's lines said through `note`.
    */
  private def swept(
      repo: Repo^,
      remote: FakeRemoteRepository,
      clock: SetClock,
      note: String -> Unit = _ => (),
      prefix: BranchPrefix = BranchPrefix.Grit
  ): WorkingCopies^ =
    new WorkingCopies(
      repository,
      repo.source,
      repo.root,
      prefix,
      repo.processes,
      repo.inCopies,
      clock,
      Some(branchesOf(repo, remote, prefix)),
      note
    )

  /** The names of the copies under `repo`'s root, sorted. */
  private def present(repo: Repo^): Vector[String] = {
    val listing = Files.list(repo.root.resolve("grit"))
    try
      listing.iterator.asScala
        .filter(Files.isDirectory(_))
        .map(_.getFileName.toString)
        .toVector
        .sorted
    finally listing.close()
  }

  /** `names`, each held by `copies` around the next, `body` run inside the last. */
  private def allHeld[A](copies: WorkingCopies^, names: List[String])(body: => A): A =
    names match {
      case Nil => body
      case n :: rest =>
        copies.held(work(n))(_ => allHeld(copies, rest)(body)) match {
          case Right(a) => a
          case Left(e) => throw new java.lang.AssertionError(s"$n: ${e.message}")
        }
    }

  /** Whether the kernel has `lock` locked by this process: a hold the JVM still records but the
    * system has dropped would let another process remove the copy.
    */
  private def lockedHere(lock: Path): Boolean = {
    val pid = ProcessHandle.current.pid.toString
    val inode = Files.getAttribute(lock, "unix:ino").toString
    Files.readAllLines(Path.of("/proc/locks")).asScala.exists { line =>
      val fields = line.trim.split("\\s+")
      fields.length > 5 && fields(4) == pid && fields(5).endsWith(s":$inode")
    }
  }

  /** `files` committed at the clone's root, pushed to origin's default branch and fetched. */
  private def published(repo: Repo^, files: (String, String)*): Unit = {
    for ((name, text) <- files) {
      val _ = Files.writeString(repo.source.resolve(name), text)
      val _ = git(repo, repo.source, "add", name)
    }
    val commit = Seq("-c", "user.name=g", "-c", "user.email=g@example.invalid")
    val _ = git(repo, repo.source, (commit ++ Seq("commit", "-qm", "instructions"))*)
    val _ = git(repo, repo.source, "push", "--quiet", "origin", "main")
    val _ = git(repo, repo.source, "fetch", "--quiet", "origin")
  }

  /** `branch` of `repo`'s clone pushed to its origin and deleted in the clone: a branch only the
    * origin has, at the tip it had.
    */
  private def onlyThere(repo: Repo^, branch: String): Unit = {
    val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, branch)
    val _ = git(repo, repo.source, "branch", "--quiet", "-D", branch)
  }

  /** What [[WorkingCopies.instructionFile]] read: its name, text and whether it was cut. */
  private def instructed(repo: Repo^): Either[HostError, Option[(String, String, Boolean)]] =
    over(repo, new SetClock(start)).instructionFile().map(_.map(f => (f.name, f.text, f.cut)))

  private val eight = (0 until WorkingCopies.Most).toList.map(i => s"run-$i")

  /** Copies of `repo`'s clone on `clock` whose leftovers are committed, said through `note`. */
  private def committing(repo: Repo^, clock: SetClock, note: String -> Unit): WorkingCopies^ =
    new WorkingCopies(
      repository,
      repo.source,
      repo.root,
      BranchPrefix.Grit,
      repo.processes,
      repo.inCopies,
      clock,
      None,
      note,
      WorkingCopies.Leftovers.Committed
    )

  /** `copy` holding `file` never committed, last used at `at`. */
  private def leftIn(copy: Path, file: String, at: Instant): Unit = {
    val _ = Files.writeString(copy.resolve(file), "unsaved")
    val _ = Files.setLastModifiedTime(copy, java.nio.file.attribute.FileTime.from(at))
  }

  /** A shutdown that appends the name of the copy it runs in to `record`, exiting `exit`. */
  private def recording(record: Path, exit: Int = 0): Shutdown =
    shutdownOf(s"basename \"$$(pwd -P)\" >> $record; exit $exit")

  /** What the shutdowns given `record` said of the copies they ran in, in order. */
  private def recorded(record: Path): Vector[String] =
    if (Files.exists(record)) Files.readAllLines(record).asScala.toVector else Vector.empty

  /** Copies of `repo`'s clone, each set up by `script` run by `sh -c`, within a minute. */
  private def settingUp(repo: Repo^, script: String): WorkingCopies^ = {
    val setUp = Argv
      .of("sh", "-c", script)
      .flatMap(SetUp.of(_, 1.minute))
      .fold(why => throw new java.lang.AssertionError(why), identity)
    new WorkingCopies(
      repository,
      repo.source,
      repo.root,
      BranchPrefix.Grit,
      repo.processes,
      repo.inCopies,
      new SetClock(start),
      setUp = Some(setUp)
    )
  }

  /** A file path no copy holds, which a shutdown may append to. */
  private def recordingTo(): Path = Files.createTempFile("grit-shutdown", ".txt")

  /** Copies of `repo`'s clone on `clock`, their copies' builds stopped by `shutdown`. */
  private def over(repo: Repo^, clock: SetClock, shutdown: Shutdown): WorkingCopies^ =
    new WorkingCopies(
      repository,
      repo.source,
      repo.root,
      BranchPrefix.Grit,
      repo.processes,
      repo.inCopies,
      clock,
      None,
      _ => (),
      WorkingCopies.Leftovers.Kept,
      Some(shutdown)
    )

  /** The files `branch`'s tip holds in `repo`'s clone, sorted. */
  private def filesOn(repo: Repo^, branch: String): Vector[String] =
    git(
      repo,
      repo.source,
      "ls-tree",
      "--name-only",
      branch
    ).output.text.linesIterator.toVector.sorted

  val tests = Tests {
    test(
      "the first call removes a copy unused for Unused, its branch kept; one used since, or holding changes, stays"
    ) {
      inRepository { repo =>
        val clock = new SetClock(start)
        val earlier = over(repo, clock)
        // A commit on old's branch, so the sweep keeps the branch as work of its own.
        val _ = git(
          repo,
          made(earlier, "old"),
          "-c",
          "user.name=t",
          "-c",
          "user.email=t@example.com",
          "commit",
          "--quiet",
          "--allow-empty",
          "-m",
          "old"
        )
        Files.writeString(made(earlier, "draft").resolve("draft.txt"), "unsaved")
        clock.at = start.plusSeconds(6 * 86400)
        val _ = made(earlier, "recent")
        clock.at = start.plusMillis(WorkingCopies.Unused.toMillis).plusSeconds(3600)
        val _ = made(over(repo, clock), "next")
        (present(repo), hasBranch(repo, repo.source, "grit/old")) ==> (
          Vector("draft", "next", "recent"),
          true
        )
      }
    }

    test(
      "the first call removes a copy holding changes never committed once unused past Unpublished, said first"
    ) {
      inRepository { repo =>
        val clock = new SetClock(start)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        def copies(): WorkingCopies^ =
          new WorkingCopies(
            repository,
            repo.source,
            repo.root,
            BranchPrefix.Grit,
            repo.processes,
            repo.inCopies,
            clock,
            None,
            noted += _
          )
        val draft = made(copies(), "draft")
        Files.writeString(draft.resolve("draft.txt"), "unsaved")
        // The write stamps the copy with the machine's time; its last use is the clock's.
        val _ = Files.setLastModifiedTime(draft, java.nio.file.attribute.FileTime.from(start))
        clock.at = start.plusMillis(WorkingCopies.Unpublished.toMillis).minusSeconds(3600)
        val _ = made(copies(), "a")
        val before = present(repo)
        clock.at = start.plusMillis(WorkingCopies.Unpublished.toMillis).plusSeconds(3600)
        val _ = made(copies(), "b")
        (before, present(repo), hasBranch(repo, repo.source, "grit/draft"), noted.toVector) ==> (
          Vector("a", "draft"),
          Vector("a", "b"),
          false,
          Vector(
            s"[main] removing $draft, its changes never committed, unused past ${WorkingCopies.Unpublished}",
            // Its branch held nothing origin's default lacks.
            "[main] deleting grit/draft here: origin's default branch holds all of it"
          )
        )
      }
    }

    test("the first call removes a directory left without its lock") {
      inRepository { repo =>
        val stray = Files.createDirectories(repo.root.resolve("grit").resolve("stray"))
        Files.writeString(stray.resolve("left.txt"), "left")
        val _ = made(over(repo, new SetClock(start)), "next")
        present(repo) ==> Vector("next")
      }
    }

    test("a run's own directory left without its lock is made again as its copy") {
      inRepository { repo =>
        val copies = over(repo, new SetClock(start))
        val _ = made(copies, "first")
        val left = Files.createDirectories(repo.root.resolve("grit").resolve("fix-a"))
        Files.writeString(left.resolve("left.txt"), "left")
        val again = made(copies, "fix-a")
        val branch = git(repo, again, "rev-parse", "--abbrev-ref", "HEAD").output.text.trim
        (branch, Files.exists(again.resolve("left.txt"))) ==> ("grit/fix-a", false)
      }
    }

    test("at Most copies, the least recently used one is removed for a new copy, its branch kept") {
      inRepository { repo =>
        val clock = new SetClock(start)
        val copies = over(repo, clock)
        eight.foreach { n =>
          val _ = made(copies, n); clock.at = clock.at.plusSeconds(60)
        }
        val _ = made(copies, "run-0")
        clock.at = clock.at.plusSeconds(60)
        val ninth = copies.opened(work("run-8"))
        (ninth.isRight, present(repo), hasBranch(repo, repo.source, "grit/run-1")) ==> (
          true,
          (eight.filterNot(_ == "run-1") :+ "run-8").sorted.toVector,
          true
        )
      }
    }

    test("when every copy is held, none is removed, a new one is refused, and every hold stands") {
      inRepository { repo =>
        val copies = over(repo, new SetClock(start))
        val (refused, standing) = allHeld(copies, eight) {
          val r = copies.opened(work("run-8"))
          (r, eight.filter(n => lockedHere(repo.root.resolve("grit").resolve(s"$n.lock"))))
        }
        (refused, present(repo), standing) ==> (
          Left(HostError.NoCopyFree(WorkingCopies.Most)),
          eight.toVector,
          eight
        )
      }
    }

    test("a copy holding changes never committed is not removed for a new copy") {
      inRepository { repo =>
        val copies = over(repo, new SetClock(start))
        eight.foreach(n => Files.writeString(made(copies, n).resolve("draft.txt"), "unsaved"))
        val refused = copies.opened(work("run-8"))
        (refused, present(repo)) ==> (
          Left(HostError.NoCopyFree(WorkingCopies.Most)),
          eight.toVector
        )
      }
    }

    test(
      "the repository's instruction file is origin's default branch's, never the clone's working tree or unpushed commits"
    ) {
      inRepository { repo =>
        published(repo, "AGENTS.md" -> "committed\n")
        val commit = Seq("-c", "user.name=g", "-c", "user.email=g@example.invalid")
        Files.writeString(repo.source.resolve("AGENTS.md"), "unpushed\n")
        val _ = git(repo, repo.source, (commit ++ Seq("commit", "-qam", "mine"))*)
        Files.writeString(repo.source.resolve("AGENTS.md"), "uncommitted\n")
        instructed(repo) ==> Right(Some(("AGENTS.md", "committed\n", false)))
      }
    }

    test(
      "a repository whose AGENTS.md is committed as a link gives its CLAUDE.md; one with only a link is refused, saying so"
    ) {
      inRepository { repo =>
        val _ = Files.createSymbolicLink(repo.source.resolve("AGENTS.md"), Path.of("CLAUDE.md"))
        val _ = git(repo, repo.source, "add", "AGENTS.md")
        published(repo, "CLAUDE.md" -> "the claude file\n")
        val both = instructed(repo)
        val _ = git(repo, repo.source, "rm", "--quiet", "CLAUDE.md")
        published(repo)
        (both, instructed(repo)) ==> (
          Right(Some(("CLAUDE.md", "the claude file\n", false))),
          Left(
            HostError.Failed(
              "AGENTS.md is committed at the root of grit only as a link, which is not followed."
            )
          )
        )
      }
    }

    test(
      "a repository's instruction file over MaxBytes is cut there before a character it would split, and says so"
    ) {
      inRepository { repo =>
        val most = grit.core.host.Instructions.MaxBytes
        // "é" is two bytes, its first the cap's last.
        published(repo, "AGENTS.md" -> ("a" * (most - 1) + "é and more\n"))
        instructed(repo) ==> Right(Some(("AGENTS.md", "a" * (most - 1), true)))
      }
    }

    test(
      "a repository with no instruction file at its root gives none; one holding NUL is refused as not text"
    ) {
      inRepository { repo =>
        val _ = Files.createDirectories(repo.source.resolve("sub"))
        published(repo, "sub/AGENTS.md" -> "below the root\n")
        val none = instructed(repo)
        published(repo, "CLAUDE.md" -> "half\u0000binary\n")
        (none, instructed(repo)) ==> (
          Right(None),
          Left(
            HostError.Failed("CLAUDE.md at the root of grit is not UTF-8 text, so it is not read.")
          )
        )
      }
    }

    test("a clone whose origin/HEAD names no default branch gives no instruction file, saying so") {
      inRepository { repo =>
        published(repo, "AGENTS.md" -> "committed\n")
        val _ = git(repo, repo.source, "remote", "set-head", "origin", "--delete")
        instructed(repo) ==> Left(
          HostError.Failed(
            s"origin's default branch is not named in the clone at ${repo.source.toAbsolutePath.normalize}" +
              " (it has no refs/remotes/origin/HEAD), so no instruction file is read."
          )
        )
      }
    }

    test(
      "a new copy is cut from origin's default branch as fetched, never the clone's unpushed commits"
    ) {
      inRepository { repo =>
        val commit = Seq("-c", "user.name=g", "-c", "user.email=g@example.invalid")
        // Upstream moved on since the clone last fetched; the clone holds a commit never pushed.
        val upstream = Files.createDirectories(repo.source.resolveSibling("upstream"))
        val _ = git(repo, upstream.getParent, "clone", "--quiet", repo.origin.toString, "upstream")
        val _ = git(repo, upstream, (commit ++ Seq("commit", "--allow-empty", "-qm", "theirs"))*)
        val _ = git(repo, upstream, "push", "--quiet", "origin", "main")
        val _ = git(repo, repo.source, (commit ++ Seq("commit", "--allow-empty", "-qm", "mine"))*)
        val copy = made(over(repo, new SetClock(start)), "fix-a")
        val subject = git(repo, copy, "log", "-1", "--format=%s").output.text.trim
        val mine = git(repo, copy, "log", "--format=%s").output.text.linesIterator.toVector
        (subject, mine.contains("mine")) ==> ("theirs", false)
      }
    }

    test(
      "a run (open, commit, remove, sweep) leaves its clone's rev-parse HEAD, symbolic-ref HEAD, ls-files --stage and status --porcelain -uall as they were"
    ) {
      inRepository { repo =>
        dirtied(repo)
        val before = checkoutState(repo, repo.source)
        val now = Instant.now()
        val copy = made(over(repo, new SetClock(now)), "fix-a")
        Files.writeString(copy.resolve("note.txt"), "run\n")
        val _ = git(repo, copy, "add", "note.txt")
        val _ = git(
          repo,
          copy,
          "-c",
          "user.name=grit",
          "-c",
          "user.email=grit@example.invalid",
          "-c",
          "commit.gpgsign=false",
          "commit",
          "--quiet",
          "-m",
          "run"
        )
        val removed = over(repo, new SetClock(now)).removed(work("fix-a"))
        val later = new SetClock(now.plusSeconds(WorkingCopies.Unpublished.toSeconds + 3600))
        val _ = made(over(repo, later), "fix-b")
        (
          removed,
          hasBranch(repo, repo.source, "grit/fix-a"),
          checkoutState(repo, repo.source),
          before._4.linesIterator.toVector
        ) ==> (
          WorkingCopies.Removed.Gone,
          false,
          before,
          Vector("A  staged.txt", " M tracked.txt", "?? untracked.txt")
        )
      }
    }
    test(
      "with a target, a copy is cut when origin is its remote; another origin is refused, shown without its user, and nothing is made"
    ) {
      inRepository { repo =>
        val target = branchesOf(repo, new FakeRemoteRepository(repo.origin.toString))
        val copies =
          new WorkingCopies(
            repository,
            repo.source,
            repo.root,
            BranchPrefix.Grit,
            repo.processes,
            repo.inCopies,
            new SetClock(start),
            Some(target)
          )
        val cut = copies.opened(work("fix-a")).isRight
        val _ = git(
          repo,
          repo.source,
          "remote",
          "set-url",
          "origin",
          "https://x:ghs_secret@example.com/other.git"
        )
        val refused = copies.opened(work("fix-b")).left.map(_.message)
        (
          cut,
          refused,
          hasBranch(repo, repo.source, "grit/fix-b"),
          Files.exists(repo.root.resolve("grit").resolve("fix-b"))
        ) ==> (
          true,
          Left(
            s"The clone at ${repo.source.toAbsolutePath.normalize} fetches from " +
              s"https://example.com/other.git, not from the declared ${repo.origin}, and a run's " +
              "branch is cut only from the declared repository. Point the clone's origin there " +
              s"(git -C ${repo.source.toAbsolutePath.normalize} remote set-url origin ${repo.origin}), " +
              "or declare the repository it fetches from."
          ),
          false,
          false
        )
      }
    }
    test("an origin whose insteadOf sends git elsewhere is not the target's remote") {
      inRepository { repo =>
        val target = branchesOf(repo, new FakeRemoteRepository(repo.origin.toString))
        val _ = git(
          repo,
          repo.source,
          "config",
          "url./srv/elsewhere/.insteadOf",
          s"${repo.origin.getParent}/"
        )
        val opened =
          new WorkingCopies(
            repository,
            repo.source,
            repo.root,
            BranchPrefix.Grit,
            repo.processes,
            repo.inCopies,
            new SetClock(start),
            Some(target)
          )
            .opened(work("fix-a"))
        (
          opened.left
            .map(_.message)
            .left
            .exists(_.contains("fetches from /srv/elsewhere/origin.git")),
          hasBranch(repo, repo.source, "grit/fix-a")
        ) ==> (true, false)
      }
    }
    test("a run's copy is removed, its branch kept, unless it holds changes never committed") {
      inRepository { repo =>
        val copies = over(repo, new SetClock(start))
        val done = made(copies, "fix-a")
        val dirty = made(copies, "fix-b")
        Files.writeString(dirty.resolve("README.md"), "changed\n")
        (
          copies.removed(work("fix-a")),
          Files.exists(done),
          hasBranch(repo, repo.source, "grit/fix-a"),
          copies.removed(work("fix-b")),
          Files.exists(dirty)
        ) ==> (
          WorkingCopies.Removed.Gone,
          false,
          true,
          WorkingCopies.Removed.Uncommitted(dirty),
          true
        )
      }
    }
    test("a run's copy removed stops its builds in it before the directory goes") {
      inRepository { repo =>
        val record = recordingTo()
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val copies = new WorkingCopies(
          repository,
          repo.source,
          repo.root,
          BranchPrefix.Grit,
          repo.processes,
          repo.inCopies,
          new SetClock(start),
          None,
          noted += _,
          WorkingCopies.Leftovers.Kept,
          Some(recording(record))
        )
        val done = made(copies, "fix-a")
        (
          copies.removed(work("fix-a")),
          recorded(record),
          Files.exists(done),
          noted.toVector
        ) ==> (WorkingCopies.Removed.Gone, Vector("fix-a"), false, Vector.empty)
      }
    }

    test(
      "the sweep discards a copy unused past Unpublished, its changes never committed, stopping its builds first"
    ) {
      inRepository { repo =>
        val record = recordingTo()
        val clock = new SetClock(start)
        def copies(): WorkingCopies^ =
          new WorkingCopies(
            repository,
            repo.source,
            repo.root,
            BranchPrefix.Grit,
            repo.processes,
            repo.inCopies,
            clock,
            None,
            _ => (),
            WorkingCopies.Leftovers.Kept,
            Some(recording(record))
          )
        leftIn(made(copies(), "draft"), "draft.txt", start)
        clock.at = start.plusMillis(WorkingCopies.Unpublished.toMillis).plusSeconds(3600)
        val _ = made(copies(), "b")
        (present(repo), recorded(record)) ==> (Vector("b"), Vector("draft"))
      }
    }

    test(
      "with leftovers committed, the sweep commits away a copy past Abandoned, stopping its builds first"
    ) {
      inRepository { repo =>
        val record = recordingTo()
        val clock = new SetClock(start)
        def copies(): WorkingCopies^ =
          new WorkingCopies(
            repository,
            repo.source,
            repo.root,
            BranchPrefix.Grit,
            repo.processes,
            repo.inCopies,
            clock,
            None,
            _ => (),
            WorkingCopies.Leftovers.Committed,
            Some(recording(record))
          )
        leftIn(made(copies(), "left"), "left.txt", start)
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val _ = made(copies(), "c")
        (present(repo), recorded(record)) ==> (Vector("c"), Vector("left"))
      }
    }

    test(
      "the sweep removes a copy unused past Abandoned whose branch is done with, and that branch once it has no copy"
    ) {
      inRepository { repo =>
        val clock = new SetClock(start)
        val _ = branched(repo, "done", 1)
        val _ = made(over(repo, clock), "done")
        landed(repo, "done")
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val _ = made(over(repo, clock), "next")
        (present(repo), hasBranch(repo, repo.source, "grit/done")) ==> (Vector("next"), false)
      }
    }

    test("the sweep keeps a copy unused past Abandoned whose branch holds commits of its own") {
      inRepository { repo =>
        val clock = new SetClock(start)
        val _ = branched(repo, "open", 1)
        val _ = made(over(repo, clock), "open")
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val _ = made(over(repo, clock), "next")
        (present(repo), hasBranch(repo, repo.source, "grit/open")) ==>
          (Vector("next", "open"), true)
      }
    }

    test(
      "the sweep keeps a copy unused past Abandoned whose pull request was merged at its tip when it holds changes never committed, asking nothing"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val clock = new SetClock(start)
        val tip = branched(repo, "merged", 1)
        leftIn(made(over(repo, clock), "merged"), "left.txt", start)
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/merged")
        val _ = remote.open("grit/merged", "Fix", "Fixed.")
        remote.merge("grit/merged", tip)
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val _ = made(swept(repo, remote, clock), "next")
        (present(repo), hasBranch(repo, repo.source, "grit/merged"), remote.asked.size) ==>
          (Vector("merged", "next"), true, 0)
      }
    }

    test(
      "the sweep keeps a copy unused past Abandoned whose pull request was merged at its tip while a process holds it, asking nothing"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val clock = new SetClock(start)
        val tip = branched(repo, "merged", 1)
        val _ = made(over(repo, clock), "merged")
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/merged")
        val _ = remote.open("grit/merged", "Fix", "Fixed.")
        remote.merge("grit/merged", tip)
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val sweep = swept(repo, remote, clock)
        val inside = sweep.held(work("merged")) { copy =>
          // Opening the copy used it now; a copy unused since start is past Abandoned all the same.
          val _ = Files.setLastModifiedTime(copy, java.nio.file.attribute.FileTime.from(start))
          val _ = made(swept(repo, remote, clock), "next")
          (present(repo), remote.asked.size)
        }
        inside ==> Right((Vector("merged", "next"), 0))
      }
    }

    test(
      "with branches, the sweep removes a copy unused past Abandoned whose pull request was merged at its tip"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val clock = new SetClock(start)
        val tip = branched(repo, "merged", 1)
        val _ = made(over(repo, clock), "merged")
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/merged")
        val _ = remote.open("grit/merged", "Fix", "Fixed.")
        remote.merge("grit/merged", tip)
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val _ = made(swept(repo, remote, clock), "next")
        (
          present(repo),
          hasBranch(repo, repo.source, "grit/merged"),
          hasBranch(repo, repo.origin, "grit/merged")
        ) ==> (Vector("next"), false, false)
      }
    }

    test(
      "the sweep keeps a copy unused past Abandoned when its remote repository gives no answer"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val clock = new SetClock(start)
        val tip = branched(repo, "merged", 1)
        val _ = made(over(repo, clock), "merged")
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/merged")
        val _ = remote.open("grit/merged", "Fix", "Fixed.")
        remote.merge("grit/merged", tip)
        // Its pull request is merged at its tip, so only the question left unanswered keeps it.
        remote.answers.set(0)
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val _ = made(swept(repo, remote, clock), "next")
        (
          present(repo),
          hasBranch(repo, repo.source, "grit/merged"),
          remote.asked.contains("grit/merged")
        ) ==> (Vector("merged", "next"), true, true)
      }
    }

    test(
      "the sweep keeps a copy unused past Abandoned nothing was committed to: its branch is never done with"
    ) {
      inRepository { repo =>
        val clock = new SetClock(start)
        val _ = made(over(repo, clock), "fresh")
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val _ = made(over(repo, clock), "next")
        (present(repo), hasBranch(repo, repo.source, "grit/fresh")) ==>
          (Vector("fresh", "next"), true)
      }
    }

    test("a directory the sweep finds without its lock stops its builds in it before it goes") {
      inRepository { repo =>
        val record = recordingTo()
        val clock = new SetClock(start)
        val copies = over(repo, clock, recording(record))
        val stray = made(copies, "stray")
        val _ = Files.delete(stray.resolveSibling("stray.lock"))
        clock.at = start.plusMillis(WorkingCopies.SweepEvery.toMillis).plusSeconds(60)
        val _ = made(copies, "next")
        (present(repo), recorded(record)) ==> (Vector("next"), Vector("stray"))
      }
    }

    test("a copy the sweep keeps, past Abandoned and held by no process, stops its builds in it") {
      inRepository { repo =>
        val record = recordingTo()
        val clock = new SetClock(start)
        val copies = over(repo, clock, recording(record))
        leftIn(made(copies, "left"), "left.txt", start)
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val _ = made(copies, "next")
        (present(repo), recorded(record)) ==> (Vector("left", "next"), Vector("left"))
      }
    }

    test("a copy held past Abandoned is not stopped by the sweep") {
      inRepository { repo =>
        val record = recordingTo()
        val clock = new SetClock(start)
        val copies = over(repo, clock, recording(record))
        leftIn(made(copies, "held"), "held.txt", start)
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val inside = copies.held(work("held")) { copy =>
          // Opening the copy used it now; a run of this long is past Abandoned all the same.
          val _ = Files.setLastModifiedTime(copy, java.nio.file.attribute.FileTime.from(start))
          val _ = made(over(repo, clock, recording(record)), "next")
          recorded(record)
        }
        (present(repo), inside) ==> (Vector("held", "next"), Right(Vector.empty))
      }
    }

    test("held stops the copy's builds after body, also when body throws") {
      inRepository { repo =>
        val record = recordingTo()
        val copies = over(repo, new SetClock(start), recording(record))
        val inside = copies.held(work("w1"))(_ => recorded(record))
        val threw =
          scala.util.Try(copies.held(work("w2"))(_ => throw new IllegalStateException("body")))
        (inside, threw.isFailure, recorded(record)) ==> (
          Right(Vector.empty),
          true,
          Vector("w1", "w2")
        )
      }
    }

    test("a shutdown that fails leaves what a method answers as it was, and is said through note") {
      inRepository { repo =>
        val record = recordingTo()
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val copies = new WorkingCopies(
          repository,
          repo.source,
          repo.root,
          BranchPrefix.Grit,
          repo.processes,
          repo.inCopies,
          new SetClock(start),
          None,
          noted += _,
          WorkingCopies.Leftovers.Kept,
          Some(recording(record, exit = 3))
        )
        val done = made(copies, "fix-a")
        (
          copies.removed(work("fix-a")),
          Files.exists(done),
          recorded(record),
          noted.toVector
        ) ==> (
          WorkingCopies.Removed.Gone,
          false,
          Vector("fix-a"),
          Vector(
            s"[main] stopping the builds in $done failed: " +
              s"`sh -c 'basename \"$$(pwd -P)\" >> $record; exit 3'` exited 3: "
          )
        )
      }
    }
    test(
      "the sweep deletes a branch with no copy whose pull request was merged or closed at its tip, on its remote first, said, and keeps every other"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val merged = branched(repo, "merged", 1)
        val closed = branched(repo, "closed", 1)
        val _ = branched(repo, "past", 1)
        val _ = branched(repo, "open", 1)
        val _ = git(repo, repo.source, "branch", "other", "main")
        val _ = made(over(repo, new SetClock(start)), "held")
        val held = git(repo, repo.source, "rev-parse", "grit/held").output.text.trim
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/merged")
        for (b <- Vector("merged", "closed", "past", "open", "held"))
          remote.open(s"grit/$b", "Fix", "Fixed.")
        remote.merge("grit/merged", merged)
        remote.close("grit/closed", closed)
        remote.close("grit/past", "0000000000000000000000000000000000000000")
        remote.close("grit/held", held)
        val _ = made(swept(repo, remote, new SetClock(start), noted += _), "fresh")
        (
          Vector("merged", "closed", "past", "open", "held").filter(b =>
            hasBranch(repo, repo.source, s"grit/$b")
          ),
          hasBranch(repo, repo.source, "other"),
          hasBranch(repo, repo.origin, "grit/merged"),
          noted.toVector.sorted
        ) ==> (
          Vector("past", "open", "held"),
          true,
          false,
          Vector(
            "[main] deleting grit/closed here and on its remote repository: its pull request " +
              "https://remote.invalid/pull/2 was closed at its tip",
            "[main] deleting grit/merged here and on its remote repository: its pull request " +
              "https://remote.invalid/pull/1 was merged at its tip"
          )
        )
      }
    }
    test(
      "a branch never offered is deleted when origin's default holds all of it, or once its tip is past Unpublished, said first"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val _ = branched(repo, "empty", 0)
        val young = branched(repo, "young", 1)
        val now = Instant.now()
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val _ = made(swept(repo, remote, new SetClock(now)), "a")
        val first =
          (hasBranch(repo, repo.source, "grit/empty"), hasBranch(repo, repo.source, "grit/young"))
        val later = new SetClock(now.plusSeconds(WorkingCopies.Unpublished.toSeconds + 3600))
        val _ = made(swept(repo, remote, later, noted += _), "b")
        (first, hasBranch(repo, repo.source, "grit/young"), noted.map(_.split(" made ").head)) ==> (
          (false, true),
          false,
          Vector(
            // The first sweep's copy, unused past Unused by the second, its branch holding nothing.
            "[main] deleting grit/a here and on its remote repository: origin's default branch holds all of it",
            s"[main] deleting grit/young, never offered, its last commit $young"
          )
        )
      }
    }
    test(
      "the sweep stops at the first answer the remote repository cannot give, makes at most SweepAsks calls, deletions counted, and deletes nothing for another origin"
    ) {
      inRepository { repo =>
        val n = WorkingCopies.SweepAsks + 2
        val tips = (1 to n).map(k => dated(repo, s"e$k", start.getEpochSecond - 1000 + k))
        def closedAll(remote: FakeRemoteRepository): Unit =
          for ((tip, k) <- tips.zipWithIndex) {
            val _ = remote.open(s"grit/e${k + 1}", "Fix", "Fixed.")
            remote.close(s"grit/e${k + 1}", tip)
          }
        def left = (1 to n).count(k => hasBranch(repo, repo.source, s"grit/e$k"))
        val failing = new FakeRemoteRepository(repo.origin.toString)
        closedAll(failing)
        failing.answers.set(1)
        val _ = swept(repo, failing, new SetClock(start)).opened(work("a"))
        val afterFailing = (left, failing.asked.size)
        val counting = new FakeRemoteRepository(repo.origin.toString)
        closedAll(counting)
        val _ = swept(repo, counting, new SetClock(start)).opened(work("b"))
        val afterCounting = (left, counting.asked.size)
        val _ = git(repo, repo.source, "remote", "set-url", "origin", "/srv/elsewhere.git")
        val elsewhere = new FakeRemoteRepository(repo.origin.toString)
        val _ = swept(repo, elsewhere, new SetClock(start)).opened(work("c"))
        // Each branch here costs three calls of SweepAsks: its pull request read, and its
        // deletion, two calls where its remote lacks it; none is begun that could not end.
        (afterFailing, afterCounting, (left, elsewhere.asked.size)) ==> (
          (n - 1, 2),
          (n - 7, 7),
          (n - 7, 0)
        )
      }
    }
    test(
      "a branch never offered that origin's default holds, or past Unpublished, is deleted on its remote before here, said first; one its remote lacks is deleted here"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val _ = git(repo, repo.source, "branch", "grit/held", "main")
        val _ = git(repo, repo.source, "branch", "grit/lacking", "main")
        val old =
          dated(repo, "old", start.getEpochSecond - WorkingCopies.Unpublished.toSeconds - 3600)
        val _ =
          git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/held", "grit/old")
        val _ = made(swept(repo, remote, new SetClock(start), noted += _), "fresh")
        (
          Vector("held", "lacking", "old").filter(b => hasBranch(repo, repo.source, s"grit/$b")),
          Vector("held", "old").filter(b => hasBranch(repo, repo.origin, s"grit/$b")),
          noted.toVector.map(_.split(" made ").head).sorted
        ) ==> (
          Vector.empty,
          Vector.empty,
          Vector(
            "[main] deleting grit/held here and on its remote repository: origin's default branch holds all of it",
            "[main] deleting grit/lacking here and on its remote repository: origin's default branch holds all of it",
            s"[main] deleting grit/old, never offered, its last commit $old"
          )
        )
      }
    }
    test("a branch whose remote branch someone moved past its tip is kept, there and here, said") {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val tip = branched(repo, "moved", 1)
        val theirs = branched(repo, "theirs", 2)
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/moved")
        val _ = remote.open("grit/moved", "Fix", "Fixed.")
        remote.merge("grit/moved", tip)
        val _ = git(
          repo,
          repo.source,
          "push",
          "--quiet",
          "--force",
          repo.origin.toString,
          "grit/theirs:refs/heads/grit/moved"
        )
        val _ = git(repo, repo.source, "branch", "--quiet", "-D", "grit/theirs")
        val _ = made(swept(repo, remote, new SetClock(start), noted += _), "fresh")
        (
          hasBranch(repo, repo.source, "grit/moved"),
          git(repo, repo.origin, "rev-parse", "refs/heads/grit/moved").output.text.trim,
          noted.toVector
        ) ==> (
          true,
          theirs,
          Vector(
            "[main] deleting grit/moved here and on its remote repository: its pull request " +
              "https://remote.invalid/pull/1 was merged at its tip",
            s"[main] keeping grit/moved: its remote branch is at $theirs, not $tip"
          )
        )
      }
    }
    test(
      "a branch whose remote refuses its deletion is kept, there and here, said, and the sweep goes on"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val a = dated(repo, "a", start.getEpochSecond - 2000)
        val b = dated(repo, "b", start.getEpochSecond - 1000)
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/a", "grit/b")
        for ((name, tip) <- Vector(("a", a), ("b", b))) {
          val _ = remote.open(s"grit/$name", "Fix", "Fixed.")
          remote.merge(s"grit/$name", tip)
        }
        // The bare origin's own hook, as a protected branch on a server declines.
        val hook = repo.origin.resolve("hooks").resolve("update")
        Files.writeString(hook, "#!/bin/sh\n[ \"$1\" = refs/heads/grit/a ] && exit 1\nexit 0\n")
        val _ = hook.toFile.setExecutable(true)
        val _ = made(swept(repo, remote, new SetClock(start), noted += _), "fresh")
        (
          Vector("a", "b").filter(n => hasBranch(repo, repo.source, s"grit/$n")),
          Vector("a", "b").filter(n => hasBranch(repo, repo.origin, s"grit/$n")),
          noted.toVector.filter(_.startsWith("[main] keeping"))
        ) ==> (
          Vector("a"),
          Vector("a"),
          Vector(
            "[main] keeping grit/a: its remote repository refused the deletion: " +
              "[remote rejected] (hook declined)"
          )
        )
      }
    }
    test(
      "a branch whose remote cannot be reached is kept here, and the next sweep deletes it there and here"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val _ = git(repo, repo.source, "branch", "grit/done", "main")
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/done")
        val away = repo.origin.resolveSibling("away.git")
        Files.move(repo.origin, away)
        val _ = swept(repo, remote, new SetClock(start)).opened(work("a"))
        val first = hasBranch(repo, repo.source, "grit/done")
        Files.move(away, repo.origin)
        val _ = made(swept(repo, remote, new SetClock(start)), "b")
        (
          first,
          hasBranch(repo, repo.source, "grit/done"),
          hasBranch(repo, repo.origin, "grit/done")
        ) ==>
          (true, false, false)
      }
    }
    test(
      "a sweep's deletions count against SweepAsks, and none is begun that could not end within it"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val n = WorkingCopies.SweepAsks + 5
        val names = (1 to n).map(k => s"grit/d$k")
        for (b <- names) { val _ = git(repo, repo.source, "branch", b, "main") }
        val _ = git(repo, repo.source, ("push" +: "--quiet" +: repo.origin.toString +: names)*)
        val _ = made(swept(repo, remote, new SetClock(start)), "fresh")
        // One call each where the remote holds the branch, a deletion begun only with two left.
        (
          names.count(hasBranch(repo, repo.source, _)),
          names.count(hasBranch(repo, repo.origin, _)),
          remote.asked.size
        ) ==> (n - (WorkingCopies.SweepAsks - 1), n - (WorkingCopies.SweepAsks - 1), 0)
      }
    }
    test(
      "a kept copy unheld, its run's branch holding nothing yet, keeps that branch here and on its remote"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val _ = made(over(repo, new SetClock(start)), "paused")
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/paused")
        val _ = made(swept(repo, remote, new SetClock(start)), "fresh")
        (
          hasBranch(repo, repo.source, "grit/paused"),
          hasBranch(repo, repo.origin, "grit/paused")
        ) ==>
          (true, true)
      }
    }
    test("the sweep asks oldest first, so a branch past SweepAsks unheld ones is reached at once") {
      inRepository { repo =>
        val n = WorkingCopies.SweepAsks + 5
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val now = start.getEpochSecond
        val oldest = dated(repo, "old", now - 10000)
        for (k <- 1 until n) { val _ = dated(repo, s"y$k", now - 1000 + k) }
        val _ = remote.open("grit/old", "Fix", "Fixed.")
        remote.close("grit/old", oldest)
        val _ = swept(repo, remote, new SetClock(start)).opened(work("a"))
        // Its deletion took two of SweepAsks: its remote lacks it.
        (hasBranch(repo, repo.source, "grit/old"), remote.asked.size, remote.asked.get(0)) ==>
          (false, WorkingCopies.SweepAsks - 2, "grit/old")
      }
    }
    test("each sweep asks on from where the last stopped, so every branch is reached within two") {
      inRepository { repo =>
        val n = WorkingCopies.SweepAsks + 5
        val now = start.getEpochSecond
        val names = (1 to n).map { k =>
          val _ = dated(repo, s"y$k", now - 1000 + k)
          s"grit/y$k"
        }
        val first = new FakeRemoteRepository(repo.origin.toString)
        val _ = swept(repo, first, new SetClock(start)).opened(work("a"))
        val second = new FakeRemoteRepository(repo.origin.toString)
        val _ = swept(repo, second, new SetClock(start)).opened(work("b"))
        val asked = first.asked.asScala.toVector ++ second.asked.asScala.toVector
        (asked.toSet == names.toSet, second.asked.get(0)) ==>
          (true, s"grit/y${WorkingCopies.SweepAsks + 1}")
      }
    }
    test(
      "a branch origin's default holds all of is deleted without asking, and a tag of its name changes nothing"
    ) {
      inRepository { repo =>
        val n = 3
        for (k <- 1 to n) { val _ = git(repo, repo.source, "branch", s"grit/e$k", "main") }
        val _ = git(repo, repo.source, "tag", "grit/e1", "main")
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val _ = swept(repo, remote, new SetClock(start)).opened(work("a"))
        ((1 to n).count(k => hasBranch(repo, repo.source, s"grit/e$k")), remote.asked.size) ==> (
          0,
          0
        )
      }
    }
    test("when origin cannot be fetched, no copy and no branch are made") {
      inRepository { repo =>
        Files.move(repo.origin, repo.origin.resolveSibling("moved.git"))
        val opened = over(repo, new SetClock(start)).opened(work("fix-a"))
        (
          opened.left.map(_.message).left.map { m =>
            val said =
              s"`git -C ${repo.source} fetch --quiet --no-tags origin` exited 128: fatal: " +
                s"'${repo.origin}' does not appear to be a git repository"
            // git's further lines (its advice) are its own, and differ between its versions.
            m.startsWith(said)
          },
          hasBranch(repo, repo.source, "grit/fix-a"),
          Files.exists(repo.root.resolve("grit").resolve("fix-a"))
        ) ==> (Left(true), false, false)
      }
    }
    test("a run's copy is made on grit/{work}, and the next opened gives the same copy back") {
      inRepository { repo =>
        val copies = over(repo, new SetClock(start))
        val first = made(copies, "fix-a")
        Files.writeString(first.resolve("note.txt"), "kept")
        val branch = git(repo, first, "rev-parse", "--abbrev-ref", "HEAD").output.text.trim
        val again = copies.opened(work("fix-a"))
        (first, branch, again, Files.exists(first.resolve("note.txt"))) ==> (
          repo.root.resolve("grit").resolve("fix-a"),
          "grit/fix-a",
          Right(first),
          true
        )
      }
    }

    test("under another prefix, a run's copy is made on {prefix}/{work}") {
      inRepository { repo =>
        val first = made(over(repo, new SetClock(start), agent), "fix-a")
        git(repo, first, "rev-parse", "--abbrev-ref", "HEAD").output.text.trim ==> "agent/fix-a"
      }
    }

    test(
      "a copy checked out on a branch under another prefix, or on none, refuses its run, saying so"
    ) {
      inRepository { repo =>
        val clock = new SetClock(start)
        val _ = made(over(repo, clock), "fix-a")
        val detached = made(over(repo, clock, agent), "fix-b")
        val _ = git(repo, detached, "checkout", "--quiet", "--detach")
        val copies = over(repo, clock, agent)
        (copies.opened(work("fix-a")), copies.opened(work("fix-b"))) ==> (
          Left(
            HostError.Failed(
              "The working copy of run fix-a is on the branch grit/fix-a, not on agent/fix-a, " +
                "where its runs now work; nothing ran in it. It is left for a person, or for " +
                "the sweep once it goes unused."
            )
          ),
          Left(
            HostError.Failed(
              "The working copy of run fix-b is on no branch, not on agent/fix-b, where its " +
                "runs now work; nothing ran in it. It is left for a person, or for the sweep " +
                "once it goes unused."
            )
          )
        )
      }
    }

    test(
      "under a prefix, the sweep deletes a done branch under it, here and on its remote, and leaves every branch under another, an unmerged one past Unpublished under the earlier prefix among them"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        // Squash-merged under grit: its tip is no ancestor of main, its last commit long past.
        val _ = dated(repo, "y", start.getEpochSecond - WorkingCopies.Unpublished.toSeconds - 3600)
        val _ = git(repo, repo.source, "branch", "alice/z", "grit/y")
        val _ = git(repo, repo.source, "branch", "backup/w", "grit/y")
        val _ = git(repo, repo.source, "branch", "agent/x", "main")
        val branches = Vector("agent/x", "grit/y", "alice/z", "backup/w")
        val _ = git(repo, repo.source, ("push" +: "--quiet" +: repo.origin.toString +: branches)*)
        val _ = made(swept(repo, remote, new SetClock(start), prefix = agent), "fresh")
        (
          branches.filter(hasBranch(repo, repo.source, _)),
          branches.filter(hasBranch(repo, repo.origin, _))
        ) ==> (Vector("grit/y", "alice/z", "backup/w"), Vector("grit/y", "alice/z", "backup/w"))
      }
    }

    test("a copy made is set up before it is given, once: the next opened sets up nothing") {
      inRepository { repo =>
        val record = recordingTo()
        val copies = settingUp(repo, s"basename \"$$(pwd -P)\" >> $record; touch ready.txt")
        val first = made(copies, "fix-a")
        val readied = Files.exists(first.resolve("ready.txt"))
        (readied, copies.opened(work("fix-a")), recorded(record)) ==>
          (true, Right(first), Vector("fix-a"))
      }
    }

    test(
      "a set-up that fails leaves no copy, keeps its branch and says why; the next opened makes " +
        "the copy again and sets it up"
    ) {
      inRepository { repo =>
        val flag = Files.createTempDirectory("grit-set-up").resolve("go")
        val copies =
          settingUp(repo, s"if [ -e $flag ]; then touch ready.txt; else echo nope; exit 3; fi")
        val dir = repo.root.resolve("grit").resolve("fix-a")
        val failed = copies.opened(work("fix-a")).left.map(_.message)
        val after = (Files.exists(dir), hasBranch(repo, repo.source, "grit/fix-a"))
        Files.writeString(flag, "")
        val again = copies.opened(work("fix-a"))
        (
          failed.left.map(
            _.startsWith(
              s"Setting up the copy of ${repository.name} for fix-a failed, so the copy was " +
                "removed and its branch kept: `sh -c "
            )
          ),
          failed.left.map(_.endsWith(" exited 3: nope")),
          after,
          again,
          Files.exists(dir.resolve("ready.txt"))
        ) ==> (Left(true), Left(true), (false, true), Right(dir), true)
      }
    }

    test("a set-up that fails on a copy that cannot be fully removed says so, its branch kept") {
      inRepository { repo =>
        val script = "mkdir stuck && touch stuck/f && chmod 555 stuck; echo nope; exit 3"
        val copies = settingUp(repo, script)
        val dir = repo.root.resolve("grit").resolve("fix-a")
        val failed = copies.opened(work("fix-a")).left.map(_.message)
        val stuck = Files.exists(dir.resolve("stuck").resolve("f"))
        // Writable again, so the fixture's own clean-up can delete it.
        val _ = dir.resolve("stuck").toFile.setWritable(true)
        (failed, stuck, hasBranch(repo, repo.source, "grit/fix-a")) ==> (
          Left(
            s"Setting up the copy of ${repository.name} for fix-a failed, and the copy could not " +
              s"be fully removed; its branch is kept: `sh -c '$script'` exited 3: nope"
          ),
          true,
          true
        )
      }
    }

    test(
      "a set-up that fails on a copy there that was never set up keeps the copy and what it " +
        "held, and says so"
    ) {
      inRepository { repo =>
        val unready = made(over(repo, new SetClock(start)), "fix-a")
        Files.writeString(unready.resolve("note.txt"), "kept")
        val failed = settingUp(repo, "echo nope; exit 3").opened(work("fix-a")).left.map(_.message)
        (
          failed,
          Files.exists(unready.resolve(".git")),
          Files.readString(unready.resolve("note.txt"))
        ) ==> (
          Left(
            s"Setting up the copy of ${repository.name} for fix-a failed. The copy and the files " +
              "in it are kept, and the set-up runs again the next time this work is started: " +
              "`sh -c 'echo nope; exit 3'` exited 3: nope"
          ),
          true,
          "kept"
        )
      }
    }

    test(
      "a copy there that was never set up is set up at its next opened, keeping what it held, " +
        "and only once"
    ) {
      inRepository { repo =>
        val record = recordingTo()
        // Made where no set-up is declared: as a copy whose set-up a killed process never finished.
        val unready = made(over(repo, new SetClock(start)), "fix-a")
        Files.writeString(unready.resolve("note.txt"), "kept")
        val copies = settingUp(repo, s"basename \"$$(pwd -P)\" >> $record")
        val opened = copies.opened(work("fix-a"))
        val again = copies.opened(work("fix-a"))
        (opened, again, recorded(record), Files.readString(unready.resolve("note.txt"))) ==>
          (Right(unready), Right(unready), Vector("fix-a"), "kept")
      }
    }

    test(
      "two opens of one run set it up once, the second given the copy only when its set-up is " +
        "done; another run's open does not wait on it"
    ) {
      inRepository { repo =>
        val record = recordingTo()
        val go = Files.createTempDirectory("grit-set-up").resolve("go")
        val copies = settingUp(
          repo,
          "name=$(basename \"$(pwd -P)\"); " +
            s"if [ \"$$name\" = fix-a ]; then while [ ! -e $go ]; do sleep 0.02; done; fi; " +
            s"echo $$name >> $record; touch ready.txt"
        )
        val dir = repo.root.resolve("grit").resolve("fix-a")
        val firstOpen = new java.util.concurrent.atomic.AtomicReference[Any]()
        val secondOpen = new java.util.concurrent.atomic.AtomicReference[Any]()
        val otherOpen = new java.util.concurrent.atomic.AtomicReference[Any]()
        // Each thread is joined before `copies`' scope ends, so none outlives what it uses; a
        // join that times out leaves its result unset, failing the assertion rather than hanging.
        val first = new Thread(() => firstOpen.set(copies.opened(work("fix-a"))))
        val second = new Thread(() => {
          val at = copies.opened(work("fix-a"))
          secondOpen.set((at, Files.exists(dir.resolve("ready.txt"))))
        })
        first.start()
        within("the first open to make fix-a's copy")(Files.exists(dir.resolve(".git")))
        second.start()
        val other = new Thread(() => otherOpen.set(copies.opened(work("fix-b")).isRight))
        other.start()
        other.join(60000)
        // The second open is seen waiting before the set-up may end, so an open that hands the
        // copy back before its set-up is done fails here rather than racing the set-up.
        within("the second open to wait on fix-a's set-up")(
          second.getState == Thread.State.WAITING
        )
        Files.writeString(go, "")
        first.join(60000)
        second.join(60000)
        (otherOpen.get, firstOpen.get, secondOpen.get, recorded(record).sorted) ==> (
          true,
          Right(dir),
          (Right(dir), true),
          Vector("fix-a", "fix-b")
        )
      }
    }

    test(
      "a run whose copy was deleted is opened again from its branch; one whose branch is checked out under another root is Failed, naming it"
    ) {
      inRepository { repo =>
        val copies = over(repo, new SetClock(start))
        val first = made(copies, "fix-a")
        val tip = git(repo, first, "rev-parse", "HEAD").output.text.trim
        val _ = LocalTree.removed(first)
        val again = copies.opened(work("fix-a")).map { copy =>
          (
            git(repo, copy, "rev-parse", "--abbrev-ref", "HEAD").output.text.trim,
            git(repo, copy, "rev-parse", "HEAD").output.text.trim
          )
        }
        val elsewhere = Files.createDirectories(repo.root.resolveSibling("elsewhere"))
        val left = made(
          new WorkingCopies(
            repository,
            repo.source,
            elsewhere,
            BranchPrefix.Grit,
            repo.processes,
            repo.inCopies,
            new SetClock(start)
          ),
          "fix-b"
        )
        val refused = copies.opened(work("fix-b")) match {
          case Left(HostError.Failed(why)) => why.contains(left.toString)
          case other => other
        }
        (again, refused, Files.exists(repo.root.resolve("grit").resolve("fix-b"))) ==> (
          Right(("grit/fix-a", tip)),
          true,
          false
        )
      }
    }

    test(
      "a run whose copy is gone and whose branch remains is held again on its branch, its commits there"
    ) {
      inRepository { repo =>
        val copies = over(repo, new SetClock(start))
        val first = made(copies, "fix-a")
        Files.writeString(first.resolve("note.txt"), "kept")
        val _ = git(repo, first, "add", "note.txt")
        val _ = git(
          repo,
          first,
          "-c",
          "user.name=grit",
          "-c",
          "user.email=grit@example.invalid",
          "-c",
          "commit.gpgsign=false",
          "commit",
          "--quiet",
          "-m",
          "note"
        )
        val committed = git(repo, first, "rev-parse", "HEAD").output.text.trim
        val _ = git(repo, repo.source, "worktree", "remove", "--force", first.toString)
        copies.held(work("fix-a")) { copy =>
          (
            git(repo, copy, "rev-parse", "--abbrev-ref", "HEAD").output.text.trim,
            git(repo, copy, "rev-parse", "HEAD").output.text.trim,
            Files.exists(copy.resolve("note.txt"))
          )
        } ==> Right(("grit/fix-a", committed, true))
      }
    }
    test(
      "with no remote target, a branch with no copy is deleted here once origin's default holds all of it, or once its tip is past Unpublished, said first; a young one stays"
    ) {
      inRepository { repo =>
        val _ = branched(repo, "empty", 0)
        val young = branched(repo, "young", 1)
        val now = Instant.now()
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        def copies(clock: SetClock): WorkingCopies^ =
          new WorkingCopies(
            repository,
            repo.source,
            repo.root,
            BranchPrefix.Grit,
            repo.processes,
            repo.inCopies,
            clock,
            None,
            noted += _
          )
        val _ = made(copies(new SetClock(now)), "a")
        val first =
          (hasBranch(repo, repo.source, "grit/empty"), hasBranch(repo, repo.source, "grit/young"))
        val later = new SetClock(now.plusSeconds(WorkingCopies.Unpublished.toSeconds + 3600))
        val _ = made(copies(later), "b")
        (first, hasBranch(repo, repo.source, "grit/young"), noted.map(_.split(" made ").head)) ==> (
          (false, true),
          false,
          Vector(
            "[main] deleting grit/empty here: origin's default branch holds all of it",
            "[main] deleting grit/a here: origin's default branch holds all of it",
            s"[main] deleting grit/young here, its last commit $young"
          )
        )
      }
    }

    test(
      "with branches, a branch checked out in a worktree of the clone, or in the clone itself, is never swept, here or on its remote repository, and nothing is said of it"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        for (b <- Vector("held", "mine", "own")) {
          val _ = git(repo, repo.source, "branch", s"grit/$b", "main")
        }
        val _ = git(
          repo,
          repo.source,
          "push",
          "--quiet",
          repo.origin.toString,
          "grit/held",
          "grit/mine",
          "grit/own"
        )
        val person = repo.source.resolveSibling("person")
        val _ = git(repo, repo.source, "worktree", "add", "--quiet", person.toString, "grit/mine")
        val _ = git(repo, repo.source, "checkout", "--quiet", "grit/own")
        val _ = made(swept(repo, remote, new SetClock(start), noted += _), "fresh")
        (
          Vector("held", "mine", "own").filter(b => hasBranch(repo, repo.source, s"grit/$b")),
          Vector("held", "mine", "own").filter(b => hasBranch(repo, repo.origin, s"grit/$b")),
          noted.toVector
        ) ==> (
          Vector("mine", "own"),
          Vector("mine", "own"),
          Vector(
            "[main] deleting grit/held here and on its remote repository: origin's default branch holds all of it"
          )
        )
      }
    }

    test(
      "with no remote target, a branch checked out in a worktree of the clone is never swept, and nothing is said of it"
    ) {
      inRepository { repo =>
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val _ = git(repo, repo.source, "branch", "grit/held", "main")
        val _ = git(repo, repo.source, "branch", "grit/mine", "main")
        val person = repo.source.resolveSibling("person")
        val _ = git(repo, repo.source, "worktree", "add", "--quiet", person.toString, "grit/mine")
        val copies = new WorkingCopies(
          repository,
          repo.source,
          repo.root,
          BranchPrefix.Grit,
          repo.processes,
          repo.inCopies,
          new SetClock(start),
          None,
          noted += _
        )
        val _ = made(copies, "fresh")
        (
          Vector("held", "mine").filter(b => hasBranch(repo, repo.source, s"grit/$b")),
          noted.toVector
        ) ==> (
          Vector("mine"),
          Vector("[main] deleting grit/held here: origin's default branch holds all of it")
        )
      }
    }

    test(
      "with leftovers committed, a copy holding changes unused past Abandoned is committed to its branch and removed, said first; one used since stays"
    ) {
      inRepository { repo =>
        val clock = new SetClock(start)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val left = made(committing(repo, clock, noted += _), "left")
        leftIn(left, "left.txt", start)
        val recent = made(committing(repo, clock, noted += _), "recent")
        leftIn(recent, "recent.txt", start.plusMillis(WorkingCopies.Abandoned.toMillis))
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(60)
        val _ = made(committing(repo, clock, noted += _), "c")
        (present(repo), filesOn(repo, "grit/left").contains("left.txt"), noted.toVector) ==> (
          Vector("c", "recent"),
          true,
          Vector(
            s"[main] committing what $left left uncommitted to its branch, unused past ${WorkingCopies.Abandoned}, and removing it"
          )
        )
      }
    }

    test(
      "with leftovers committed, at Most copies each holding changes, the least recently used one unused past Abandoned is committed and removed for a new copy"
    ) {
      inRepository { repo =>
        val clock = new SetClock(start)
        val copies = committing(repo, clock, _ => ())
        eight.zipWithIndex.foreach { (n, i) =>
          leftIn(made(copies, n), s"$n.txt", start.plusSeconds(60L * i))
        }
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(30)
        val ninth = copies.opened(work("run-8"))
        (ninth.isRight, present(repo), filesOn(repo, "grit/run-0").contains("run-0.txt")) ==> (
          true,
          (eight.filterNot(_ == "run-0") :+ "run-8").sorted.toVector,
          true
        )
      }
    }

    test("a copy holding changes is not committed while its leftovers are kept") {
      inRepository { repo =>
        val clock = new SetClock(start)
        val copies = over(repo, clock)
        eight.zipWithIndex.foreach { (n, i) =>
          leftIn(made(copies, n), s"$n.txt", start.plusSeconds(60L * i))
        }
        clock.at = start.plusMillis(WorkingCopies.Abandoned.toMillis).plusSeconds(30)
        (copies.opened(work("run-8")), filesOn(repo, "grit/run-0").contains("run-0.txt")) ==> (
          Left(HostError.NoCopyFree(WorkingCopies.Most)),
          false
        )
      }
    }

    test("a long-lived instance sweeps again once SweepEvery has passed since its last sweep") {
      inRepository { repo =>
        val clock = new SetClock(start)
        val copies = over(repo, clock)
        val _ = made(copies, "old")
        clock.at = start.plusMillis(WorkingCopies.Unused.toMillis).plusSeconds(60)
        val _ = made(copies, "new")
        present(repo) ==> Vector("new")
      }
    }

    test(
      "the sweep deletes a branch only its origin has once its pull request was merged at its tip, there alone, said"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val tip = branched(repo, "merged", 1)
        onlyThere(repo, "grit/merged")
        val _ = remote.open("grit/merged", "Fix", "Fixed.")
        remote.merge("grit/merged", tip)
        val _ = made(swept(repo, remote, new SetClock(start), noted += _), "fresh")
        (
          hasBranch(repo, repo.origin, "grit/merged"),
          hasBranch(repo, repo.source, "grit/merged"),
          noted.toVector
        ) ==> (
          false,
          false,
          Vector(
            "[main] deleting grit/merged on its remote repository: its pull request " +
              "https://remote.invalid/pull/1 was merged at its tip"
          )
        )
      }
    }

    test(
      "the sweep deletes a branch only its origin has that origin's default holds all of, asking its pull requests nothing"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val _ = git(repo, repo.source, "branch", "--quiet", "grit/only", "main")
        onlyThere(repo, "grit/only")
        val _ = made(swept(repo, remote, new SetClock(start), noted += _), "fresh")
        (hasBranch(repo, repo.origin, "grit/only"), remote.asked.size, noted.toVector) ==> (
          false,
          0,
          Vector(
            "[main] deleting grit/only on its remote repository: origin's default branch holds " +
              "all of it"
          )
        )
      }
    }

    test(
      "a branch only its origin has is kept while young and never offered, and deleted there once its tip is past Unpublished, said"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val now = Instant.now()
        val youngNoted = scala.collection.mutable.ArrayBuffer.empty[String]
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val young = branched(repo, "young", 1)
        onlyThere(repo, "grit/young")
        val _ = made(swept(repo, remote, new SetClock(now), youngNoted += _), "a")
        val first = (
          hasBranch(repo, repo.origin, "grit/young"),
          youngNoted.exists(_.contains("grit/young"))
        )
        val later = new SetClock(now.plusSeconds(WorkingCopies.Unpublished.toSeconds + 3600))
        val _ = made(swept(repo, remote, later, noted += _), "b")
        (
          first,
          hasBranch(repo, repo.origin, "grit/young"),
          noted.filter(_.contains("grit/young")).map(_.split(" made ").head).toVector
        ) ==> (
          (true, false),
          false,
          Vector(
            s"[main] deleting grit/young on its remote repository, never offered, its last " +
              s"commit $young"
          )
        )
      }
    }

    test(
      "a branch only its origin has, moved past the head its pull request was merged at, is kept there, unsaid"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val noted = scala.collection.mutable.ArrayBuffer.empty[String]
        val tip = branched(repo, "merged", 1)
        val theirs = branched(repo, "theirs", 2)
        onlyThere(repo, "grit/merged")
        val _ = remote.open("grit/merged", "Fix", "Fixed.")
        remote.merge("grit/merged", tip)
        val _ = git(
          repo,
          repo.source,
          "push",
          "--quiet",
          "--force",
          repo.origin.toString,
          "grit/theirs:refs/heads/grit/merged"
        )
        val _ = git(repo, repo.source, "branch", "--quiet", "-D", "grit/theirs")
        val _ = made(swept(repo, remote, new SetClock(start), noted += _), "fresh")
        (
          hasBranch(repo, repo.origin, "grit/merged"),
          git(repo, repo.origin, "rev-parse", "refs/heads/grit/merged").output.text.trim,
          hasBranch(repo, repo.source, "grit/merged"),
          remote.asked.asScala.toVector,
          noted.toVector
        ) ==> (true, theirs, false, Vector("grit/merged"), Vector.empty)
      }
    }

    test(
      "each sweep judges on from where the last stopped, so every branch only the origin has is reached within two"
    ) {
      inRepository { repo =>
        val remote = new FakeRemoteRepository(repo.origin.toString)
        val names = (1 to WorkingCopies.SweepAsks + 5).map(k => s"grit/e$k").toVector
        for ((name, k) <- names.zipWithIndex) {
          val _ = dated(repo, s"e${k + 1}", start.getEpochSecond - 1000 + k)
          onlyThere(repo, name)
          val _ = remote.open(name, "Fix", "Fixed.")
        }
        val _ = swept(repo, remote, new SetClock(start)).opened(work("a"))
        val first = remote.asked.asScala.toVector
        val _ = swept(repo, remote, new SetClock(start)).opened(work("b"))
        (first.size, remote.asked.asScala.toSet) ==> (WorkingCopies.SweepAsks, names.toSet)
      }
    }
  }
}
