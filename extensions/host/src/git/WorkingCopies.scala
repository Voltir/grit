package grit.host.git

import java.net.URI
import java.nio.channels.FileChannel
import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path, StandardOpenOption}
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.{CountDownLatch, TimeUnit}

import scala.annotation.tailrec
import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*

import grit.core.clock.Clock
import grit.core.host.{
  Argv,
  Clipped,
  HostError,
  Instructions,
  Processes,
  Ran,
  RelPath,
  RemoteRepository,
  RepositoryInstructions,
  SetUp,
  Shutdown,
  Started,
  Workspace
}
import grit.core.id.TurnSeq
import grit.core.place.{BranchPrefix, Repository, WorkName}
import grit.host.checkout.Checkout.attempt
import grit.host.checkout.LocalTree

/** Working copies of `repository`'s clone at `clone`, each at `root/{repository}/{work}` on the
  * branch `{branchPrefix}/{work}`, git run through `processes`, each copy's builds stopped by `shutdown`
  * through `inCopies`, rooted where the copies are: run in the copy before grit removes it or a
  * hold on it ends, once a turn's `branch_state` has read it, and, at a sweep, for one unused
  * past [[Abandoned]] that it keeps and no process holds, a failure said through `note` and
  * nothing else changed; each copy readied by `setUp` through `inCopies` before it is given
  * ([[opened]]).
  *
  * Its first call sweeps, and so does its first after [[SweepEvery]] since: every copy unused for
  * [[Unused]] that is neither held nor holding changes never committed is removed, its branch kept,
  * and so is every directory there without its lock; a copy holding such changes goes too, unless
  * held, said through `note` first: with `leftovers` [[Leftovers.Committed]], once unused for
  * [[Abandoned]], its changes committed to its branch first, and also when room is wanted at
  * [[Most]]; else once unused for [[Unpublished]], its changes discarded. A copy unused past
  * [[Abandoned]] that no process holds and that holds nothing never committed goes too once its
  * branch is done with: origin's default branch, as last fetched, holds all of it, or, with
  * `branches`, its pull request was merged or closed with its tip its head; a branch nothing was
  * committed to is never done with. Its branch, with no copy left, the sweep then deletes.
  *
  * With no `branches`, it deletes here each `{branchPrefix}/{work}` branch with no copy, checked
  * out in no worktree of the clone (none, when the clone's worktrees cannot be listed), that
  * origin's default branch, as last fetched, holds all of, or whose tip was committed past
  * [[Unpublished]] ago, said through `note` first. With `branches`, a new branch is cut only when
  * the clone's origin is their target's remote ([[Remote.fetchedBy]]); `Failed` otherwise, naming
  * both, no copy or branch made, and the sweep also deletes each `{branchPrefix}/{work}` branch
  * with no copy, checked out in no worktree of the clone, that is done with: on the remote first,
  * then here once it is gone there, at most [[SweepAsks]] calls to the remote a sweep.
  */
final class WorkingCopies(
    val repository: Repository,
    clone: Path,
    root: Path,
    val branchPrefix: BranchPrefix,
    processes: Processes^,
    inCopies: Processes^,
    clock: Clock^,
    branches: Option[Branches^] = None,
    note: String -> Unit = _ => (),
    leftovers: WorkingCopies.Leftovers = WorkingCopies.Leftovers.Kept,
    shutdown: Option[Shutdown] = None,
    setUp: Option[SetUp] = None
) extends caps.SharedCapability {
  import WorkingCopies.*

  private val home = clone.toAbsolutePath.normalize
  private val copies = root.toAbsolutePath.normalize.resolve(repository.name)
  // When this instance last swept, in epoch milliseconds; never, at first.
  private val lastSwept = new AtomicLong(Long.MinValue)

  /** `work`'s copy, made on `{branchPrefix}/{work}` when it has none: the branch as it stands where it
    * exists, else a new branch cut from origin's default branch, fetched first (with no tags).
    * At [[Most]] copies, the least recently used one that is neither held nor holding changes
    * never committed is removed first, its branch kept; [[HostError.NoCopyFree]] when there is
    * none. `Failed`, no copy or branch made, when a new branch is wanted and the clone has no
    * origin, it cannot be fetched, or its default branch cannot be read: never cut from HEAD.
    * `Failed`, naming the path, when its branch is checked out in a worktree elsewhere (a copy
    * left under another root).
    *
    * With `setUp`, a copy is given only once it has passed ([[SetUp.ran]] through `inCopies`):
    * one made now is set up first, and so is one there that never passed (its process killed
    * mid-way, or made before a set-up was declared). Another open of the same run in this process
    * waits for that set-up rather than running its own, and other runs' opens do not wait on it;
    * another process's open of it, bare or held, is refused while it runs (a bare one when that
    * process declares a set-up too). When it fails, `Failed` says why: a copy made now has its builds stopped and is
    * removed, its branch kept; one that was there is kept as it was. Either is set up again at
    * its next open.
    *
    * `Failed`, nothing run in it, when `work`'s copy is there but checked out on a branch other
    * than `{branchPrefix}/{work}`, or on none, as one made under an earlier prefix is.
    */
  def opened(work: WorkName): Either[HostError, Path] = {
    val name = WorkName.value(work)
    val dir = dirOf(name)
    val lock = lockOf(dir)
    val opening = Made.synchronized {
      sweep()
      Option(Pending.get(dir)) match {
        case Some(latch) => Opening.Waiting(latch)
        case None if isCopy(dir) && Files.exists(lock) =>
          (onBranch(work, dir), setUp) match {
            case (Left(why), _) => Opening.Ready(Left(why))
            case (Right(()), None) => Opening.Ready(used(dir))
            case (Right(()), Some(s)) =>
              marker(dir) match {
                case Left(why) => Opening.Ready(Left(why))
                case Right(m) if Files.exists(m) => Opening.Ready(used(dir))
                case Right(_) => pending(dir, lock, s, fresh = false)
              }
          }
        case None =>
          val making = for {
            _ <- cleared(dir)
            _ <- bounded(name)
            _ <- locked(lock)
            _ <- made(work, dir)
          } yield ()
          (making, setUp) match {
            case (Left(why), _) => Opening.Ready(Left(why))
            case (Right(()), None) => Opening.Ready(used(dir))
            case (Right(()), Some(s)) => pending(dir, lock, s, fresh = true)
          }
      }
    }
    opening match {
      case Opening.Ready(at) => at
      case Opening.Waiting(latch) =>
        latch.await()
        opened(work)
      case Opening.SettingUp(s, latch, fresh) => settled(name, dir, lock, s, latch, fresh)
    }
  }

  /** `dir`'s copy entered as being set up by `setUp`, held while it is: under [[Made]]. */
  private def pending(dir: Path, lock: Path, setUp: SetUp, fresh: Boolean): Opening =
    hold(lock) match {
      case Left(why) => Opening.Ready(Left(why))
      case Right(()) =>
        val latch = new CountDownLatch(1)
        val _ = Pending.put(dir, latch)
        Opening.SettingUp(setUp, latch, fresh)
    }

  /** `name`'s copy at `dir` set up by `setUp`, outside [[Made]], and marked set up when it
    * passes; when it fails, removed as far as it can be when `fresh` (made by this open), else
    * kept as it was. Its
    * entry in [[Pending]] and its hold end either way, and `latch` is let go.
    */
  private def settled(
      name: String,
      dir: Path,
      lock: Path,
      setUp: SetUp,
      latch: CountDownLatch,
      fresh: Boolean
  ): Either[HostError, Path] =
    try {
      val readied = for {
        at <- RelPath
          .of(s"${repository.name}/$name")
          .left
          .map(e => HostError.Failed(s"`${repository.name}/$name` is no copy's path: $e"))
        _ <- SetUp.ran(setUp, inCopies, at)
        m <- marker(dir)
        _ <- attempt(Files.writeString(m, ""))
      } yield ()
      Made.synchronized {
        readied match {
          case Right(()) => used(dir)
          case Left(why) if fresh =>
            stoppedIn(name)
            val left = LocalTree.removed(dir)
            pruned()
            Left(
              HostError.Failed(
                if (left.isEmpty)
                  s"Setting up the copy of ${repository.name} for $name failed, so the copy was " +
                    s"removed and its branch kept: ${why.message}"
                else
                  s"Setting up the copy of ${repository.name} for $name failed, and the copy " +
                    s"could not be fully removed; its branch is kept: ${why.message}"
              )
            )
          case Left(why) =>
            Left(
              HostError.Failed(
                s"Setting up the copy of ${repository.name} for $name failed. The copy and the " +
                  "files in it are kept, and the set-up runs again the next time this work is " +
                  s"started: ${why.message}"
              )
            )
        }
      }
    } finally
      Made.synchronized {
        val _ = Pending.remove(dir)
        latch.countDown()
        release(lock, dir)
      }

  /** Where `dir`'s copy is marked as set up: a file in the clone's records of that worktree,
    * which git deletes with them, outside the copy's tree.
    */
  private def marker(dir: Path): Either[HostError, Path] =
    git(dir, "rev-parse", "--absolute-git-dir").map(r =>
      Path.of(r.output.text.trim).resolve(SetUpMarker)
    )

  /** `body` given `work`'s copy, as [[opened]] gives it, held while it runs: neither the bound
    * nor a sweep removes a held copy. The path outlives the hold; the copy may not. `Failed`
    * when another process holds it. Once `body` returns or throws, the copy's builds are stopped
    * ([[stopped]]) before the hold is let go.
    */
  def held[A](work: WorkName)(body: Path => A): Either[HostError, A] = {
    val dir = dirOf(WorkName.value(work))
    val lock = lockOf(dir)
    hold(lock).flatMap { _ =>
      try opened(work).map(body)
      finally {
        stoppedIn(WorkName.value(work))
        release(lock, dir)
      }
    }
  }

  /** `work`'s copy removed, its branch kept, unless it holds changes never committed or another
    * process holds it.
    */
  def removed(work: WorkName): WorkingCopies.Removed = Made.synchronized {
    val name = WorkName.value(work)
    val dir = dirOf(name)
    if (!clean(dir)) WorkingCopies.Removed.Uncommitted(dir)
    else if (free(name)) {
      pruned()
      WorkingCopies.Removed.Gone
    } else WorkingCopies.Removed.Held(dir)
  }

  /** `work`'s copy's builds stopped, when the clone declares a shutdown and its copy is there:
    * what [[Shutdown.ran]] came to there, a failure said through `note`, and nothing else.
    */
  def stopped(work: WorkName): Unit = stoppedIn(WorkName.value(work))

  /** The repository's own instruction file: the first of [[Instructions.Names]] committed at its
    * root as a file on origin's default branch, as the clone last fetched it, never its working
    * tree or its own commits; its lines each ended by `\n` and redacted as `processes` redacts
    * what programs show, cut at [[Instructions.MaxBytes]] on a character boundary. `None` when
    * neither name is committed there. `Failed` when the clone has no origin, its origin is not
    * its target's remote, `refs/remotes/origin/HEAD` names no default branch (nothing is asked
    * of origin), the only one there is a link (never followed), it is over
    * [[Workspace.MaxFileBytes]], it holds a NUL or bytes that are not UTF-8, or git fails or runs
    * past [[GitLongest]].
    */
  def instructionFile(): Either[HostError, Option[RepositoryInstructions]] = Made.synchronized {
    // `ls-tree -l`: "{mode} {type} {sha} {size}\t{name}", one line per name found at the root.
    val Entry = """(\d+) (\w+) ([0-9a-f]+) +(-|\d+)\t(.+)""".r
    for {
      _ <- fetchesFromTarget()
      default <- defaultBranch().flatMap {
        case Some(d) => Right(d)
        case None =>
          Left(
            HostError.Failed(
              s"origin's default branch is not named in the clone at $home (it has no " +
                "refs/remotes/origin/HEAD), so no instruction file is read."
            )
          )
      }
      listed <- git(home, ("ls-tree" +: "-l" +: default +: "--" +: Instructions.Names)*)
      entries = listed.output.text.linesIterator.collect {
        case Entry(mode, kind, sha, size, name) =>
          (name, (mode, kind, sha, size))
      }.toMap
      read <- Instructions.Names.flatMap(n => entries.get(n).map(n -> _)).collectFirst {
        case (name, ("100644" | "100755", "blob", sha, size)) => (name, sha, size.toLong)
      } match {
        case Some((name, _, size)) if size > Workspace.MaxFileBytes =>
          Left(
            HostError.Failed(
              s"$name at the root of ${repository.name} is $size bytes, over the " +
                s"${Workspace.MaxFileBytes} read, so it is not read."
            )
          )
        case Some((name, sha, _)) => blob(name, sha).map(Some(_))
        case None =>
          Instructions.Names.find(n => entries.get(n).exists(_._1 == "120000")) match {
            case Some(link) =>
              Left(
                HostError.Failed(
                  s"$link is committed at the root of ${repository.name} only as a link, which " +
                    "is not followed."
                )
              )
            case None => Right(None)
          }
      }
    } yield read
  }

  /** The blob `sha`, the file `name`, read as [[instructionFile]] reads it. */
  private def blob(name: String, sha: String): Either[HostError, RepositoryInstructions] = {
    val deadline = clock.millis() + GitLongest.toMillis
    def left = FiniteDuration(math.max(0L, deadline - clock.millis()), TimeUnit.MILLISECONDS)
    val most = Instructions.MaxBytes
    @tailrec def lines(kept: StringBuilder, bytes: Int)(using
        s: Started^
    ): Either[HostError, Boolean] =
      if (bytes > most) { s.kill(); Right(true) }
      else
        s.next(left) match {
          case Started.Next.Line(line) =>
            val ended = line + "\n"
            val _ = kept.append(ended)
            lines(kept, bytes + ended.getBytes(java.nio.charset.StandardCharsets.UTF_8).length)
          case Started.Next.Quiet =>
            s.kill()
            Left(HostError.Failed(s"`git cat-file` ran past $GitLongest reading $name."))
          case Started.Next.Ended =>
            s.await(left).flatMap { r =>
              if (r.exit == 0) Right(false)
              else
                Left(
                  HostError
                    .Failed(s"`git cat-file` exited ${r.exit} reading $name: ${r.output.text}")
                )
            }
        }
    for {
      argv <- Argv
        .of("git", "-C", home.toString, "cat-file", "blob", sha)
        .left
        .map(HostError.Failed(_))
      kept = new StringBuilder
      over <- processes
        .started(argv, RelPath.Root)(started => lines(kept, 0)(using started))
        .flatten
      text = kept.toString
      _ <-
        if (text.exists(c => c == '\u0000' || c == '�'))
          Left(
            HostError.Failed(
              s"$name at the root of ${repository.name} is not UTF-8 text, so it is not read."
            )
          )
        else Right(())
      cut = Clipped.prefix(text, most)
      file <- RepositoryInstructions
        .of(name, cut, over || cut.length < text.length)
        .left
        .map(HostError.Failed(_))
    } yield file
  }

  private def dirOf(name: String): Path = copies.resolve(name)

  /** `lock` held by this process, once more when it holds it already. */
  private def hold(lock: Path): Either[HostError, Unit] = Made.synchronized {
    Option(Holds.get(lock)) match {
      case Some(h) => Right { val _ = Holds.put(lock, h.copy(depth = h.depth + 1)) }
      case None =>
        locked(lock).flatMap { _ =>
          attempt(FileChannel.open(lock, StandardOpenOption.WRITE)).flatMap { channel =>
            attempt(Option(channel.tryLock())) match {
              case Right(Some(_)) => Right { val _ = Holds.put(lock, Holding(channel, 1)) }
              case other =>
                channel.close()
                Left(other.left.getOrElse(HostError.Failed(s"Another grit holds `$lock`.")))
            }
          }
        }
    }
  }

  /** One hold of `lock` let go; at the last, `dir` used now and the lock freed. */
  private def release(lock: Path, dir: Path): Unit = Made.synchronized {
    Option(Holds.get(lock)).foreach { h =>
      if (h.depth > 1) { val _ = Holds.put(lock, h.copy(depth = h.depth - 1)) }
      else {
        val _ = Holds.remove(lock)
        if (Files.isDirectory(dir)) { val _ = used(dir) }
        h.channel.close()
      }
    }
  }

  /** `lock` there, made when it is not: never opened, as this process may hold it. */
  private def locked(lock: Path): Either[HostError, Unit] = attempt {
    val _ = Files.createDirectories(copies)
    if (!Files.exists(lock)) { val _ = Files.createFile(lock) }
  }

  /** The names of the copies there are, a lock or a directory each. */
  private def names(): Either[HostError, Set[String]] = attempt {
    if (!Files.isDirectory(copies)) Set.empty
    else {
      val listing = Files.list(copies)
      try listing.iterator.asScala.map(_.getFileName.toString.stripSuffix(".lock")).toSet
      finally listing.close()
    }
  }

  /** Room for `name`'s copy: below [[Most]] others, the least recently used free ones removed,
    * and, when its leftovers are committed, those [[committedAway]] removes.
    */
  private def bounded(name: String): Either[HostError, Unit] =
    names().flatMap { all =>
      val others = all - name
      val over = others.size - Most + 1
      if (over <= 0) Right(())
      else {
        val now = clock.now().toEpochMilli
        val gone = others.toVector
          .sortBy(lastUsed)
          .iterator
          .filter(n => free(n) || committedAway(n, now))
          .take(over)
          .size
        if (gone > 0) pruned()
        if (gone == over) Right(()) else Left(HostError.NoCopyFree(Most))
      }
    }

  /** When `name`'s copy was last used: its directory's time, the start of time without one. */
  private def lastUsed(name: String): Long = {
    val dir = dirOf(name)
    if (Files.isDirectory(dir)) Files.getLastModifiedTime(dir).toMillis else 0L
  }

  /** Whether `name`'s copy was removed: not when held, by this process or another, nor when it
    * holds changes never committed. Its builds are stopped before its lock is taken: a shutdown
    * may spend [[Shutdown.Longest]], and a lock held that long would refuse another process's.
    */
  private def free(name: String): Boolean = {
    val dir = dirOf(name)
    val lock = lockOf(dir)
    !Holds.containsKey(lock) && clean(dir) &&
    (if (Files.exists(lock)) {
       stoppedUnheld(name, lock)
       LocalTree.free(lock)(_ => ())
     } else { stoppedIn(name); LocalTree.removed(dir).isEmpty })
  }

  /** Whether `name`'s copy was removed whatever it holds, said through `note` first: not when
    * held, by this process or another. Its builds are stopped as [[free]] stops them.
    */
  private def discarded(name: String): Boolean = {
    val lock = lockOf(dirOf(name))
    !Holds.containsKey(lock) && {
      stoppedUnheld(name, lock)
      LocalTree.free(lock)(dir =>
        note(s"[main] removing $dir, its changes never committed, unused past $Unpublished")
      )
    }
  }

  /** Whether no process holds `lock`: this one ([[Holds]]), or another ([[LocalTree.unheld]]). */
  private def unheld(lock: Path): Boolean = !Holds.containsKey(lock) && LocalTree.unheld(lock)

  /** `name`'s copy's builds stopped, when `shutdown` is declared and no process holds `lock`.
    */
  private def stoppedUnheld(name: String, lock: Path): Unit =
    if (shutdown.nonEmpty && unheld(lock)) stoppedIn(name)

  /** `name`'s copy's builds stopped, when `shutdown` is declared and the copy is there: what
    * [[Shutdown.ran]] came to there, a failure said through `note`, and nothing else.
    */
  private def stoppedIn(name: String): Unit = shutdown.foreach { stopping =>
    val dir = dirOf(name)
    // `Left` only for a name that leads out of the copies, and a repository's and a run's name
    // are a service's: neither does.
    if (isCopy(dir))
      RelPath.of(s"${repository.name}/$name").foreach { at =>
        Shutdown.ran(stopping, inCopies, at) match {
          case Shutdown.Released.Failed(why) =>
            note(s"[main] stopping the builds in $dir failed: ${why.message}")
          case _ => ()
        }
      }
  }

  /** Whatever `work`'s copy holds never committed, untracked files git does not ignore among it,
    * committed to `{branchPrefix}/{work}` under grit's own name, its message naming the run and `turn`,
    * whatever [[WorkingCopies.Leftovers]] says: `true` when there was any, `false` when there was
    * none or `work` has no copy; `Left` when git fails.
    */
  def committed(work: WorkName, turn: TurnSeq): Either[HostError, Boolean] = Made.synchronized {
    val name = WorkName.value(work)
    val dir = dirOf(name)
    if (clean(dir)) Right(false)
    else
      commitAll(
        dir,
        s"What grit's run $name left uncommitted as its turn ${TurnSeq.value(turn)} ended"
      ).map(_ => true)
  }

  /** Everything in `dir` never committed, added and committed under grit's own name, whatever
    * the clone's user is called, and with no hook run, as `message`.
    */
  private def commitAll(dir: Path, message: String): Either[HostError, Unit] =
    for {
      _ <- git(dir, "add", "--all")
      _ <- git(
        dir,
        "-c",
        "user.name=grit",
        "-c",
        "user.email=grit@localhost",
        "commit",
        "--quiet",
        "--no-verify",
        "-m",
        message
      )
    } yield ()

  /** Whether `dir` holds nothing never committed: no directory, or git showing no change. */
  private def clean(dir: Path): Boolean =
    !isCopy(dir) || git(dir, "status", "--porcelain").exists(_.output.text.trim.isEmpty)

  /** Whether `dir` is a worktree git made: its `.git` there, so git looks no further up. */
  private def isCopy(dir: Path): Boolean = Files.exists(dir.resolve(".git"))

  /** `dir` gone when it is there but no copy, as an interrupted removal leaves it; and the clone's
    * record of it dropped when it is gone, as a copy deleted from under a run leaves it.
    */
  private def cleared(dir: Path): Either[HostError, Unit] =
    if (!Files.exists(dir)) Right(pruned())
    else
      LocalTree.removed(dir) match {
        case left if left.nonEmpty => Left(HostError.Failed(s"`$dir` could not be removed."))
        case _ => Right(pruned())
      }

  /** Runs at most once per [[SweepEvery]]. */
  private def sweep(): Unit = {
    val now = clock.now().toEpochMilli
    val last = lastSwept.get()
    if (
      (last == Long.MinValue || now - last >= SweepEvery.toMillis) && lastSwept.compareAndSet(
        last,
        now
      )
    ) {
      val cutoff = now - Unused.toMillis
      val abandoned = now - Unpublished.toMillis
      val idle = now - Abandoned.toMillis
      var asked = 0
      // A `match`, not `filter`: a lambda over the field's reach capability does not compile
      // (docs/capture-checking.md).
      val offered = branches match {
        case Some(b) if offeredTo(b) => Some(b)
        case _ => None
      }
      names().foreach { all =>
        val dirs = all.toVector
        val gone = dirs.filter { name =>
          val dir = dirOf(name)
          if (Files.exists(lockOf(dir))) {
            val last = lastUsed(name)
            val aged = (last < cutoff && free(name)) || committedAway(name, now)
            val done =
              if (aged || last >= idle) false
              else {
                val (removed, spent) = doneAway(name, offered, asked)
                asked = spent
                removed
              }
            aged || done || (last < abandoned && discarded(name))
          } else { stoppedIn(name); LocalTree.removed(dir).isEmpty }
        }
        // Those kept unused past [[Abandoned]] stop what their builds left running, unless a
        // process holds one: a run's own hold may still be building in it.
        dirs.filterNot(gone.toSet).foreach { name =>
          val lock = lockOf(dirOf(name))
          if (lastUsed(name) < idle && Files.exists(lock)) stoppedUnheld(name, lock)
        }
        if (gone.nonEmpty) pruned()
      }
      branches match {
        case Some(b) => branchesSwept(b, asked)
        case None => branchesSweptHere()
      }
    }
  }

  /** Whether `name`'s copy was removed, its leftovers committed to its branch first and said
    * through `note`: only when they are [[Leftovers.Committed]], it is unused past [[Abandoned]]
    * at `now`, holds changes never committed, and is held by no process. One whose changes
    * cannot be committed is kept, and why is said.
    */
  private def committedAway(name: String, now: Long): Boolean = {
    val dir = dirOf(name)
    leftovers == Leftovers.Committed && lastUsed(name) < now - Abandoned.toMillis &&
    !Holds.containsKey(lockOf(dir)) && isCopy(dir) && !clean(dir) && {
      commitAll(dir, "What a run of grit left uncommitted, kept as its copy was removed") match {
        case Left(e) =>
          note(
            s"[main] keeping $dir: what it left uncommitted could not be committed: ${e.message}"
          )
          false
        case Right(()) =>
          note(
            s"[main] committing what $dir left uncommitted to its branch, unused past $Abandoned, and removing it"
          )
          free(name)
      }
    }
  }

  /** Whether `name`'s copy was removed because its branch is done with, and what of [[SweepAsks]]
    * that judgement spent: only when it is a copy holding nothing never committed, no process
    * holds, and its branch `{branchPrefix}/{name}` holds commits of its own and is done with
    * ([[doneWith]]). A branch nothing was committed to is never done with, and one no pull
    * request was ever opened for is left to the age rules.
    */
  private def doneAway(name: String, offered: Option[Branches^], asked: Int): (Boolean, Int) = {
    val dir = dirOf(name)
    val branch = WorkName.of(name).toOption.map(BranchPrefix.branch(branchPrefix, _))
    val tip = branch
      .filter(_ => isCopy(dir) && clean(dir) && unheld(lockOf(dir)))
      .flatMap(b =>
        ran(home, "rev-parse", "--verify", "--quiet", s"refs/heads/$b").toOption
          .filter((_, r) => r.exit == 0)
          .map((_, r) => r.output.text.trim)
      )
    (tip, branch) match {
      case (Some(t), Some(b)) if !neverCommitted(t) =>
        doneWith(offered, b, t, asked) match {
          case Done.Contained(spent) => (free(name), spent)
          case Done.Merged(_, spent) => (free(name), spent)
          case Done.Closed(_, spent) => (free(name), spent)
          case Done.Not(spent) => (false, spent)
          case Done.NeverOffered(spent) => (false, spent)
          case Done.Unanswered => (false, asked)
        }
      case _ => (false, asked)
    }
  }

  /** Whether `tip` is origin's default branch's own, as last fetched: a branch nothing was
    * committed to. `false` when the clone names no default branch of origin.
    */
  private def neverCommitted(tip: String): Boolean =
    defaultBranch().toOption.flatten.exists { default =>
      ran(home, "rev-parse", "--verify", "--quiet", default).toOption
        .exists((_, r) => r.exit == 0 && r.output.text.trim == tip)
    }

  /** Whether origin's default branch, as last fetched, holds all of `tip`: a branch at it, or
    * behind it, has nothing of its own. `false` when the clone names no default branch of origin.
    */
  private def contained(tip: String): Boolean =
    defaultBranch().toOption.flatten.exists { default =>
      ran(home, "rev-list", "--count", s"$default..$tip").toOption
        .exists((_, r) => r.exit == 0 && r.output.text.trim == "0")
    }

  /** One `{branchPrefix}/{work}` branch the sweep visits: its branch, run, tip and the tip's commit time in
    * epoch seconds.
    */
  private final case class BranchAt(branch: String, work: WorkName, tip: String, at: Long)

  /** A branch one sweep visits: the clone's, read with its commit time, or one only origin has, its
    * tip as listed, its commit time read when the sweep reaches it.
    */
  private enum Visit {
    case Here(swept: BranchAt)
    case There(branch: String, work: WorkName, tip: String)
  }

  /** Each `{branchPrefix}/{work}` branch of the clone, oldest commit first. */
  private def local(): Vector[BranchAt] =
    git(
      home,
      "for-each-ref",
      "--sort=committerdate",
      "--format=%(refname) %(objectname) %(committerdate:unix)",
      BranchPrefix.refs(branchPrefix)
    ).toOption.toVector
      .flatMap(_.output.text.linesIterator.toVector)
      .flatMap { line =>
        line.split(' ') match {
          case Array(ref, tip, at) =>
            (BranchPrefix.work(branchPrefix, ref), at.toLongOption) match {
              case (Some(w), Some(seconds)) =>
                Vector(BranchAt(BranchPrefix.branch(branchPrefix, w), w, tip, seconds))
              case _ => Vector.empty
            }
          case _ => Vector.empty
        }
      }

  /** `branches` without those a copy is there for or a worktree of the clone has checked out;
    * none when either cannot be read.
    */
  private def unclaimed(branches: Vector[BranchAt]): Vector[BranchAt] =
    (names(), checkedOut()) match {
      case (Right(held), Right(out)) =>
        branches.filterNot(swept =>
          held.contains(WorkName.value(swept.work)) || out.contains(swept.branch)
        )
      case _ => Vector.empty
    }

  /** The branches the clone's worktrees have checked out, its own among them; a worktree whose
    * directory is gone (`prunable`) holds none.
    */
  private def checkedOut(): Either[HostError, Set[String]] =
    git(home, "worktree", "list", "--porcelain").map { ran =>
      ran.output.text
        .split("\n\n")
        .toVector
        .map(_.linesIterator.toVector)
        .filterNot(_.exists(_.startsWith("prunable")))
        .flatMap(_.collect {
          case line if line.startsWith("branch refs/heads/") =>
            line.stripPrefix("branch refs/heads/")
        })
        .toSet
    }

  /** `branch` deleted here, whatever it holds. */
  private def deleted(branch: String): Unit = {
    val _ = git(home, "branch", "--quiet", "-D", branch)
  }

  /** Whether the branch `branch`, at tip `tip`, is done with: `askedOf`, a remote
    * repository, says origin's default branch holds all of it, and then whether its pull request
    * was merged or closed with `tip` its head; with none, only what the clone's own default
    * branch, as last fetched, holds. `asked` counts the calls one sweep has made to a remote
    * repository, and each answer adds to it. `Unanswered` when that repository gives none, or the
    * sweep has none of [[SweepAsks]] left.
    */
  private def doneWith(
      askedOf: Option[Branches^],
      branch: String,
      tip: String,
      asked: Int
  ): Done = askedOf match {
    case Some(b) =>
      if (contained(tip)) Done.Contained(asked)
      else if (asked >= SweepAsks) Done.Unanswered
      else
        b.target.repository.pullRequest(branch) match {
          case Left(_) => Done.Unanswered
          case Right(Some(RemoteRepository.PullRequest.Merged(url, head))) if head == tip =>
            Done.Merged(url, asked + 1)
          case Right(Some(RemoteRepository.PullRequest.Closed(url, head))) if head == tip =>
            Done.Closed(url, asked + 1)
          case Right(Some(_)) => Done.Not(asked + 1)
          case Right(None) => Done.NeverOffered(asked + 1)
        }
    case None =>
      if (contained(tip)) Done.Contained(asked) else Done.Not(asked)
  }

  /** At the sweep, with no `branches`: each `{branchPrefix}/{work}` branch with no copy deleted here, said
    * through `note` first, once origin's default branch, as the clone last fetched it, holds all
    * of it, or once its tip was committed past [[Unpublished]] ago. Nothing is asked of origin;
    * a clone naming no default branch of origin keeps every branch.
    */
  private def branchesSweptHere(): Unit = defaultBranch() match {
    case Right(Some(_)) =>
      val cutoff = clock.now().getEpochSecond - Unpublished.toSeconds
      unclaimed(local()).foreach { swept =>
        val BranchAt(branch, _, tip, at) = swept
        val line = doneWith(None, branch, tip, 0) match {
          case Done.Contained(_) =>
            Some(s"[main] deleting $branch here: origin's default branch holds all of it")
          case _ if at < cutoff =>
            Some(
              s"[main] deleting $branch here, its last commit $tip made " +
                s"${java.time.Instant.ofEpochSecond(at)}, past $Unpublished unpublished"
            )
          case _ => None
        }
        line.foreach { l =>
          note(l)
          deleted(branch)
        }
      }
    case _ => ()
  }

  /** Whether the clone's origin is `b`'s target's remote ([[Remote.fetchedBy]]): the only case a
    * sweep asks `b`'s repository about a branch.
    */
  private def offeredTo(b: Branches^): Boolean =
    git(home, "remote", "get-url", "origin").toOption
      .map(_.output.text.linesIterator.nextOption().getOrElse("").trim)
      .exists(b.target.remote.fetchedBy)

  /** Each `{branchPrefix}/{work}` branch the clone's origin has and `here` does not, with its tip as listed,
    * in the order git lists them: one ls-remote of origin, none of its pull requests asked. Empty
    * when origin cannot be read; its branches stay, to be read again at the next sweep.
    */
  private def elsewhere(here: Set[String]): Vector[Visit.There] =
    git(
      home,
      "ls-remote",
      "--heads",
      "origin",
      BranchPrefix.refs(branchPrefix) + "*"
    ).toOption.toVector
      .flatMap(_.output.text.linesIterator.toVector)
      .flatMap { line =>
        line.split('\t') match {
          case Array(tip, ref) =>
            BranchPrefix
              .work(branchPrefix, ref)
              .map(w => (BranchPrefix.branch(branchPrefix, w), w))
              .filterNot((branch, _) => here.contains(branch))
              .map((branch, w) => Visit.There(branch, w, tip): Visit.There)
              .toVector
          case _ => Vector.empty
        }
      }

  /** The commit time, in epoch seconds, of `tip`, after fetching `branch` from the clone's origin.
    * `None` when the fetch fails or `tip` is not there.
    */
  private def fetchedAt(branch: String, tip: String): Option[Long] =
    git(home, "fetch", "--quiet", "--no-tags", "origin", s"refs/heads/$branch").toOption
      .flatMap(_ =>
        ran(home, "log", "-1", "--format=%ct", tip).toOption
          .filter((_, r) => r.exit == 0)
          .flatMap((_, r) => r.output.text.trim.toLongOption)
      )

  // A `{branchPrefix}/{work}` branch with no copy is done with, and deleted, when origin's default branch
  // holds all of it, or its pull request was merged or closed with the branch's tip its head, or,
  // with none opened, its tip was committed past `Unpublished` ago. One someone pushed to since,
  // or whose remote refuses its deletion, is kept, there and here, said. A branch the clone has
  // none of is judged the same, its tip as origin lists it, its objects fetched first, and
  // deleted there alone; one past the head its pull request was merged or closed at is kept,
  // unsaid. The clone's branches go oldest first, then those only origin has in the order git
  // lists them, on from where the last sweep stopped; the first answer it cannot give ends it.
  /** At the sweep, with `branches`: the deletion of runs' branches the class's doc names.
    * `asked` is what the sweep's copies' own asking spent. Each branch costs at most three
    * calls, its pull request's read (none when origin's default holds all of it) and its
    * deletion's one or two, and no deletion is begun without two left. A branch only origin has
    * is fetched there first, for its tip's commit time; when origin's listing comes to nothing,
    * or that fetch does, the sweep ends. The cursor moves past a branch once it is handled, so
    * the one whose answer ended a sweep is the next sweep's first.
    */
  private def branchesSwept(b: Branches^, asked: Int): Unit = {
    if (offeredTo(b)) {
      val cutoff = clock.now().getEpochSecond - Unpublished.toSeconds
      val all = local()
      // One list, so one cursor turns it round: the clone's branches with no copy, then those
      // only origin has, whose commit time is read from there as the sweep reaches each.
      val visit: Vector[Visit] =
        unclaimed(all).map(Visit.Here.apply) ++ elsewhere(all.map(_.branch).toSet)
      def handled(branch: String): Unit = { val _ = attempt(Files.writeString(cursor, branch)) }
      def named(entry: Visit): String = entry match {
        case Visit.Here(swept) => swept.branch
        case Visit.There(branch, _, _) => branch
      }
      val after = attempt(Files.readString(cursor).trim).toOption
      val from = visit.indexWhere(entry => named(entry) == after.getOrElse("")) + 1
      @tailrec def each(left: List[Visit], asked: Int): Unit =
        left match {
          case entry :: rest =>
            // A branch only origin has is fetched for its commit time; when that comes to nothing
            // the sweep ends here, the cursor where it was.
            val reached = entry match {
              case Visit.Here(swept) => Some(swept)
              case Visit.There(branch, w, tip) =>
                fetchedAt(branch, tip).map(at => BranchAt(branch, w, tip, at))
            }
            reached match {
              case None => ()
              case Some(BranchAt(branch, w, tip, at)) =>
                val one = b.of(w)
                val onlyThere = entry match {
                  case Visit.There(_, _, _) => true
                  case Visit.Here(_) => false
                }
                // How the branch is named when it is deleted, and when it is old and never
                // offered.
                val (deleting, aged) =
                  if (onlyThere)
                    (
                      s"[main] deleting $branch on its remote repository",
                      s"[main] deleting $branch on its remote repository, never offered"
                    )
                  else
                    (
                      s"[main] deleting $branch here and on its remote repository",
                      s"[main] deleting $branch, never offered"
                    )
                // What is said before deleting it, `None` when it is not done with, and the calls
                // asked so far; `None` outside when the sweep ends here. The clone's branch is
                // deleted there first and here once it is gone; one only origin has, there alone.
                val judged: Option[(Option[String], Int)] =
                  doneWith(Some(b), branch, tip, asked) match {
                    case Done.Unanswered => None
                    case Done.Contained(spent) =>
                      Some((Some(s"$deleting: origin's default branch holds all of it"), spent))
                    case Done.Merged(url, spent) =>
                      Some((Some(s"$deleting: its pull request $url was merged at its tip"), spent))
                    case Done.Closed(url, spent) =>
                      Some((Some(s"$deleting: its pull request $url was closed at its tip"), spent))
                    case Done.NeverOffered(spent) if at < cutoff =>
                      Some(
                        (
                          Some(
                            s"$aged, its last commit $tip made " +
                              s"${java.time.Instant.ofEpochSecond(at)}, past $Unpublished unpublished"
                          ),
                          spent
                        )
                      )
                    case Done.NeverOffered(spent) => Some((None, spent))
                    case Done.Not(spent) => Some((None, spent))
                  }
                judged match {
                  case None => ()
                  case Some((None, spent)) =>
                    handled(branch)
                    each(rest, spent)
                  // A deletion takes at most two calls, and is begun only when both are left.
                  case Some((Some(line), spent)) if spent + 2 <= SweepAsks =>
                    note(line)
                    // The clone's own branch is deleted here only while it is still at `tip`; one
                    // only origin has has no branch here to check.
                    val ended = if (onlyThere) one.retiredThere(tip) else one.retired(tip)
                    ended match {
                      case Left(_) => ()
                      case Right(LocalBranch.Retired.Deleted) =>
                        if (!onlyThere) deleted(branch)
                        handled(branch)
                        each(rest, spent + 1)
                      case Right(LocalBranch.Retired.Gone) =>
                        if (!onlyThere) deleted(branch)
                        handled(branch)
                        each(rest, spent + 2)
                      case Right(LocalBranch.Retired.Moved(moved)) =>
                        note(s"[main] keeping $branch: its remote branch is at $moved, not $tip")
                        handled(branch)
                        each(rest, spent + 2)
                      case Right(LocalBranch.Retired.Refused(why)) =>
                        note(
                          s"[main] keeping $branch: its remote repository refused the deletion: $why"
                        )
                        handled(branch)
                        each(rest, spent + 1)
                    }
                  case Some(_) => ()
                }
            }
          case Nil => ()
        }
      each((visit.drop(from) ++ visit.take(from)).toList, asked)
    }
  }

  /** Where the sweep keeps the branch it handled last, beside the copies' directory. */
  private def cursor: Path = copies.resolveSibling(s"${repository.name}.swept")

  /** The clone's records of worktrees whose directory is gone, dropped. */
  private def pruned(): Unit = { val _ = git(home, "worktree", "prune") }

  /** Whether `work`'s copy at `dir` is checked out on its branch, `{branchPrefix}/{work}`; `Failed`
    * saying where it is when not, as a copy made under an earlier prefix is.
    */
  private def onBranch(work: WorkName, dir: Path): Either[HostError, Unit] = {
    val wanted = BranchPrefix.branch(branchPrefix, work)
    ran(dir, "symbolic-ref", "--quiet", "--short", "HEAD").flatMap { (_, r) =>
      val on = r.output.text.trim
      if (r.exit == 0 && on == wanted) Right(())
      else
        Left(
          HostError.Failed(
            s"The working copy of run ${WorkName.value(work)} is " +
              (if (r.exit == 0) s"on the branch $on" else "on no branch") +
              s", not on $wanted, where its runs now work; nothing ran in it. It is left for a " +
              "person, or for the sweep once it goes unused."
          )
        )
    }
  }

  /** `dir` made a worktree of the clone, on `{branchPrefix}/{work}`: the branch as it stands when it
    * exists, else a new one cut from [[base]]. The lock beside it exists first.
    */
  private def made(work: WorkName, dir: Path): Either[HostError, Unit] = {
    val branch = BranchPrefix.branch(branchPrefix, work)
    for {
      found <- ran(home, "rev-parse", "--verify", "--quiet", s"refs/heads/$branch")
      _ <-
        if (found._2.exit == 0) git(home, "worktree", "add", "--quiet", dir.toString, branch)
        else
          base().flatMap(from =>
            git(home, "worktree", "add", "--quiet", "--no-track", "-b", branch, dir.toString, from)
          )
    } yield ()
  }

  /** What a new branch is cut from: origin's default branch, fetched now, never the clone's
    * HEAD, which may hold a person's commits never pushed. `origin/HEAD` names the default; when
    * the clone has none, origin is asked once. `Failed` when the clone has no origin, it cannot
    * be fetched, or its default branch cannot be read.
    */
  private def base(): Either[HostError, String] =
    for {
      _ <- fetchesFromTarget()
      _ <- git(home, "fetch", "--quiet", "--no-tags", "origin")
      known <- defaultBranch()
      default <- known match {
        case Some(d) => Right(d)
        case None =>
          git(home, "remote", "set-head", "origin", "--auto").flatMap(_ =>
            defaultBranch().flatMap(
              _.toRight(HostError.Failed("origin's default branch cannot be read after set-head."))
            )
          )
      }
    } yield default

  /** Whether the clone has an origin that is its target's remote ([[declared]]). */
  private def fetchesFromTarget(): Either[HostError, Unit] =
    for {
      origin <- git(home, "remote", "get-url", "origin").left.map(_ =>
        HostError.Failed(s"The clone at $home has no remote origin to cut a run's branch from.")
      )
      _ <- declared(origin.output.text.linesIterator.nextOption().getOrElse("").trim)
    } yield ()

  /** The clone's default branch of origin, as [[DefaultBranch.of]] reads it. */
  private def defaultBranch(): Either[HostError, Option[String]] =
    DefaultBranch.of(args => ran(home, args*).map(_._2))

  /** `dir`, its last use now. */
  private def used(dir: Path): Either[HostError, Path] =
    attempt(Files.setLastModifiedTime(dir, FileTime.from(clock.now())))

  /** `git -C in args`, and what it did; a git that cannot start is a `Left`. */
  private def ran(in: Path, args: String*): Either[HostError, (Argv, Ran)] =
    Argv
      .of("git", ("-C" +: in.toString +: args)*)
      .left
      .map(HostError.Failed(_))
      .flatMap(argv => processes.run(argv, RelPath.Root, GitLongest).map((argv, _)))

  /** Whether the clone's origin, fetched from at `url`, is its target's remote; always, with no
    * `branches`. The refusal shows `url` without its user or password.
    */
  private def declared(url: String): Either[HostError, Unit] = branches match {
    case Some(b) if !b.target.remote.fetchedBy(url) =>
      val to = b.target.remote.written
      Left(
        HostError.Failed(
          s"The clone at $home fetches from ${OriginUrl.shown(url)}, not from the declared " +
            s"$to, and a run's branch is cut only from the declared repository. " +
            s"Point the clone's origin there (git -C $home remote set-url origin " +
            s"$to), or declare the repository it fetches from."
        )
      )
    case _ => Right(())
  }

  /** As [[ran]], a non-zero exit a `Left` carrying git's output. */
  private def git(in: Path, args: String*): Either[HostError, Ran] =
    ran(in, args*).flatMap { (argv, r) =>
      if (r.exit == 0) Right(r)
      else Left(HostError.Failed(s"`${argv.written}` exited ${r.exit}: ${r.output.text}"))
    }
}

object WorkingCopies {

  /** What came of removing a run's copy. */
  enum Removed derives CanEqual {

    /** It is gone, or there was none. */
    case Gone

    /** It is kept at `at`, as it holds changes never committed. */
    case Uncommitted(at: Path)

    /** It is kept at `at`, as another process holds it. */
    case Held(at: Path)
  }

  /** What asking whether one `{branchPrefix}/{work}` branch is done with came to, and the calls to a remote
    * repository it took.
    */
  private[git] enum Done derives CanEqual {

    /** Origin's default branch, as last fetched, holds all of it. */
    case Contained(asked: Int)

    /** Its pull request at `url` was merged, its tip its head. */
    case Merged(url: URI, asked: Int)

    /** Its pull request at `url` was closed, its tip its head. */
    case Closed(url: URI, asked: Int)

    /** It is not done with. */
    case Not(asked: Int)

    /** No pull request was ever opened for it, so only the age of its tip ends it. */
    case NeverOffered(asked: Int)

    /** A remote repository gave no answer, or the sweep had none of [[SweepAsks]] left. */
    case Unanswered
  }

  /** 20: the most calls one sweep makes to the remote repository, its pull-request reads and its
    * branch deletions together.
    */
  val SweepAsks: Int = 20

  /** 90 days: how long work never offered is kept: a branch holding commits origin's default
    * branch lacks, after its last commit; a copy holding changes never committed, after its last
    * use.
    */
  val Unpublished: FiniteDuration = FiniteDuration(90, TimeUnit.DAYS)

  /** What the sweep does with the changes a run left in its copy, never committed; [[committed]]
    * commits them whatever this is.
    */
  enum Leftovers derives CanEqual {

    /** Kept in the copy, which stays until unused for [[Unpublished]]: a person may come back to
      * a run of theirs.
      */
    case Kept

    /** Committed to the copy's branch once the copy is unused for [[Abandoned]], and the copy
      * removed: for runs nobody comes back to once they end.
      */
    case Committed
  }

  /** 1 hour: how long a copy whose leftovers are [[Leftovers.Committed]] goes unused before they
    * are committed and it is removed; longer than a spawned run's whole wait.
    */
  val Abandoned: FiniteDuration = FiniteDuration(1, TimeUnit.HOURS)

  /** 1 hour: how often an instance sweeps, at the first call after this long since its last. */
  val SweepEvery: FiniteDuration = FiniteDuration(1, TimeUnit.HOURS)

  /** 8: the most copies of one repository. */
  val Most: Int = 8

  /** 7 days: how long a copy neither held nor holding changes is kept unused. */
  val Unused: FiniteDuration = FiniteDuration(7, TimeUnit.DAYS)

  /** 2 minutes: the longest a git command runs. */
  val GitLongest: FiniteDuration = FiniteDuration(2, TimeUnit.MINUTES)

  /** What this process's copies are made, held and removed under, one at a time. */
  private object Made

  /** What an open came to under [[Made]]: the copy, or why not; another open's set-up of it to
    * wait on; or its set-up to run.
    */
  private enum Opening {
    case Ready(at: Either[HostError, Path])
    case Waiting(latch: CountDownLatch)
    case SettingUp(setUp: SetUp, latch: CountDownLatch, fresh: Boolean)
  }

  /** The copies being set up in this process, by directory, each with what its waiters wait on:
    * touched only under [[Made]].
    */
  private val Pending = new java.util.HashMap[Path, CountDownLatch]()

  /** The file, in a worktree's records in the clone, that says its copy passed its set-up. */
  private val SetUpMarker = "grit-set-up"

  /** A lock this process holds, and how many holds are open on it. */
  private final case class Holding(channel: FileChannel, depth: Int)

  /** The locks this process holds, by path. Process-wide, not one instance's: a lock is the
    * process's, and opening a lock this process holds lets go of it (POSIX locks), so every
    * instance must see every hold before it touches a lock. Read and changed under [[Made]].
    */
  private val Holds = new java.util.HashMap[Path, Holding]()

  private def lockOf(dir: Path): Path = dir.resolveSibling(s"${dir.getFileName}.lock")
}
