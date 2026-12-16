package grit.host.git

import java.net.URI
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import grit.core.clock.Clock
import grit.core.host.{
  Argv,
  Handing,
  HostError,
  Processes,
  Ran,
  RelPath,
  RemoteRepository,
  Shutdown
}
import grit.core.place.{BranchPrefix, Namespace, Place, Repository, WorkName}
import grit.core.secret.{Secret, TestSecrets, Variable}
import grit.host.checkout.{LocalProcesses, LocalTree, Redaction}

/** A real git repository with one commit on `main`, its clone's `origin` a bare repository of
  * that commit, made in a fresh directory beside a root for working copies, and deleted after.
  * git sees a home of its own in that directory, so no person's configuration reaches it.
  */
object GitFixture {

  /** The repository's clone, the root its copies are made under, git run with the fixture's own
    * home, and `inCopies`, the processes a command in a copy is run by, rooted where the copies
    * are; `origin`, the bare repository the clone fetches from.
    */
  final class Repo(
      val source: Path,
      val root: Path,
      val processes: Processes^,
      val environment: Map[String, String],
      val inCopies: Processes^
  ) {
    val origin: Path = source.resolveSibling("origin.git")
  }

  /** A remote repository pushed to at `pushedTo`, a bare git repository, which keeps its pull
    * requests in memory, numbered from 1, each at `https://remote.invalid/pull/{n}`: one per
    * branch, open until [[close]] or [[merge]]; past `answers` calls, every call `Failed`, as an
    * unreachable one's. As GitHub does, it refuses to open one, `Failed`, from a branch
    * `pushedTo` lacks or one holding nothing past its default branch (`HEAD`).
    */
  final class FakeRemoteRepository(val pushedTo: String) extends RemoteRepository {

    private val bare: Processes^ = new LocalProcesses(
      Path.of(pushedTo),
      Map("PATH" -> sys.env.getOrElse("PATH", "/usr/bin:/bin")),
      Redaction.of(Map.empty)
    )

    /** `git --git-dir pushedTo args`' exit code; `None` when it cannot run. */
    private def exit(args: String*): Option[Int] =
      Argv
        .of("git", ("--git-dir" +: pushedTo +: args)*)
        .toOption
        .flatMap(argv => bare.run(argv, RelPath.Root, 30.seconds).toOption)
        .map(_.exit)

    /** Why a pull request from `branch` cannot be opened, as GitHub refuses one. */
    private def refusal(branch: String): Option[HostError] =
      if (!exit("rev-parse", "--verify", "--quiet", s"refs/heads/$branch").contains(0))
        Some(HostError.Failed(s"$branch is not on the remote repository"))
      else if (exit("merge-base", "--is-ancestor", s"refs/heads/$branch", "HEAD").contains(0))
        Some(HostError.Failed(s"$branch holds no commit past the default branch"))
      else None

    /** Every pull request opened, in order: its branch, title and body. */
    val opens = new java.util.concurrent.CopyOnWriteArrayList[(String, String, String)]()

    /** Every branch whose pull request was asked for, in order. */
    val asked = new java.util.concurrent.CopyOnWriteArrayList[String]()

    /** How many more calls are answered before every call fails. */
    val answers = new java.util.concurrent.atomic.AtomicInteger(Int.MaxValue)

    private def failing: Boolean = answers.getAndDecrement() <= 0

    private val pulls =
      new java.util.concurrent.ConcurrentHashMap[String, RemoteRepository.PullRequest]()

    def open(branch: String, title: String, body: String): Either[HostError, URI] =
      if (failing) Left(HostError.Failed("unreachable"))
      else
        Option(pulls.get(branch)) match {
          case Some(RemoteRepository.PullRequest.Open(at)) => Right(at)
          case _ =>
            refusal(branch).toLeft(recorded(branch, title, body))
        }

    /** A pull request from `branch` opened before `pushedTo` lost the branch, as GitHub deletes
      * one's branch once it is merged: its address, open until [[close]] or [[merge]], whatever
      * `pushedTo` holds now.
      */
    def openedBefore(branch: String): URI = recorded(branch, "Fix", "Fixed.")

    private def recorded(branch: String, title: String, body: String): URI = synchronized {
      val _ = opens.add((branch, title, body))
      val at = URI.create(s"https://remote.invalid/pull/${opens.size}")
      val _ = pulls.put(branch, RemoteRepository.PullRequest.Open(at))
      at
    }

    def pullRequest(branch: String): Either[HostError, Option[RemoteRepository.PullRequest]] = {
      val _ = asked.add(branch)
      if (failing) Left(HostError.Failed("unreachable")) else Right(Option(pulls.get(branch)))
    }

    /** `branch`'s open pull request closed unmerged with its head at `head`, as a person
      * closes one.
      */
    def close(branch: String, head: String): Unit =
      ended(branch)(RemoteRepository.PullRequest.Closed(_, head))

    /** `branch`'s open pull request merged with its head at `head`. */
    def merge(branch: String, head: String): Unit =
      ended(branch)(RemoteRepository.PullRequest.Merged(_, head))

    private def ended(branch: String)(as: URI => RemoteRepository.PullRequest): Unit =
      Option(pulls.get(branch)) match {
        case Some(RemoteRepository.PullRequest.Open(at)) => val _ = pulls.put(branch, as(at))
        case _ => ()
      }
  }

  /** `remoteRepository` as a push target, pushed to at its own address. */
  def targetOf(remoteRepository: FakeRemoteRepository): PushTarget^ =
    PushTarget.of(remoteRepository) match {
      case Right(t) => t
      case Left(why) => throw new java.lang.AssertionError(why)
    }

  /** The repository every test's copies are of. */
  val repository: Repository =
    Repository.of("grit").getOrElse(throw new IllegalArgumentException("grit"))

  /** `s` as a run's name, which a test writes valid. */
  def work(s: String): WorkName = WorkName.of(s).getOrElse(throw new IllegalArgumentException(s))

  /** `body` over a fresh repository, deleted after. */
  def inRepository[A](body: Repo^ => A): A = {
    val dir = Files.createTempDirectory("grit-git")
    try {
      val clone = Files.createDirectories(dir.resolve("clone"))
      val home = Files.createDirectories(dir.resolve("home"))
      val environment =
        Map("PATH" -> sys.env.getOrElse("PATH", "/usr/bin:/bin"), "HOME" -> home.toString)
      val copies = Files.createDirectories(dir.resolve("copies"))
      val processes = new LocalProcesses(dir, environment, Redaction.of(Map.empty))
      val repo =
        new Repo(
          clone,
          copies,
          processes,
          environment,
          new LocalProcesses(copies, environment, Redaction.of(Map.empty))
        )
      val _ = git(repo, clone, "init", "--quiet", "-b", "main")
      val _ = committed(repo, clone, "first", allowEmpty = true)
      val _ = git(repo, dir, "clone", "--quiet", "--bare", clone.toString, repo.origin.toString)
      val _ = git(repo, clone, "remote", "add", "origin", repo.origin.toString)
      val _ = git(repo, clone, "fetch", "--quiet", "origin")
      val _ = git(repo, clone, "remote", "set-head", "origin", "main")
      body(repo)
    } finally { val _ = LocalTree.removed(dir) }
  }

  /** `git -C in args` in `repo`, which must exit 0. */
  def git(repo: Repo^, in: Path, args: String*): Ran = {
    val argv = Argv
      .of("git", ("-C" +: in.toString +: args)*)
      .getOrElse(throw new IllegalArgumentException(args.mkString(" ")))
    repo.processes.run(argv, RelPath.Root, 30.seconds) match {
      case Right(r) if r.exit == 0 => r
      case other => throw new AssertionError(s"${argv.written}: $other")
    }
  }

  /** What `in` has staged committed as `message`, by the fixture's own identity, unsigned; with
    * `allowEmpty`, a commit changing nothing.
    */
  def committed(repo: Repo^, in: Path, message: String, allowEmpty: Boolean = false): Ran =
    git(
      repo,
      in,
      (Seq(
        "-c",
        "user.name=grit",
        "-c",
        "user.email=grit@example.invalid",
        "-c",
        "commit.gpgsign=false",
        "commit",
        "--quiet"
      ) ++ Option.when(allowEmpty)("--allow-empty") ++ Seq("-m", message))*
    )

  /** `repo`'s clone left as a person's checkout may be: `tracked.txt` committed and then changed,
    * `staged.txt` staged, and `untracked.txt` neither.
    */
  def dirtied(repo: Repo^): Unit = {
    val clone = repo.source
    Files.writeString(clone.resolve("tracked.txt"), "committed\n")
    val _ = git(repo, clone, "add", "tracked.txt")
    val _ = committed(repo, clone, "tracked")
    Files.writeString(clone.resolve("tracked.txt"), "changed\n")
    Files.writeString(clone.resolve("staged.txt"), "staged\n")
    val _ = git(repo, clone, "add", "staged.txt")
    val _ = Files.writeString(clone.resolve("untracked.txt"), "untracked\n")
  }

  /** What a run must leave as it found it in `checkout`: HEAD's commit, the branch it names, the
    * staged entries (read through `ls-files --stage`, never the index's bytes, whose stat cache
    * `git status` rewrites) and the status of every file.
    */
  def checkoutState(repo: Repo^, checkout: Path): (String, String, String, String) = (
    git(repo, checkout, "rev-parse", "HEAD").output.text,
    git(repo, checkout, "symbolic-ref", "HEAD").output.text,
    git(repo, checkout, "ls-files", "--stage").output.text,
    git(repo, checkout, "status", "--porcelain", "-uall").output.text
  )

  /** The token the fixture's branches are pushed with, planted to be looked for. */
  val token = "ghs_plantedRemoteToken123"

  /** The variable a remote repository's token is read from. */
  val tokenVariable: Variable = Variable("GRIT_REMOTE_REPOSITORY_TOKEN")

  /** [[token]] as the remote repository's secret. */
  val secret: Secret = TestSecrets.of(tokenVariable, token)

  /** `acme/app` at its GitHub place, its token in [[tokenVariable]], every open handing back
    * `remote`, so a test reads what each run asked of it.
    */
  def declared(remote: FakeRemoteRepository^): RemoteRepository.Declared =
    new RemoteRepository.Declared(
      "acme/app",
      Place.under(Namespace.Service, Vector("github", "acme", "app")),
      tokenVariable
    ) {
      def open(secret: Secret, clock: Clock^): Either[String, RemoteRepository^] = Right(remote)
    }

  /** The branches under `prefix` of `repo`'s clone, pushed with [[secret]] and offered on
    * `remoteRepository`, at its own address.
    */
  def branchesOf(
      repo: Repo^,
      remoteRepository: FakeRemoteRepository,
      prefix: BranchPrefix = BranchPrefix.Grit
  ): Branches^ =
    Branches.at(
      repo.source,
      prefix,
      targetOf(remoteRepository),
      secret,
      repo.environment,
      Redaction.of(Map.empty)
    )

  /** As [[branchesOf]], the secret handed by `by`. */
  def handedBy(repo: Repo^, remoteRepository: FakeRemoteRepository, by: Handing^): Branches^ =
    new Branches(
      targetOf(remoteRepository),
      BranchPrefix.Grit,
      new LocalProcesses(repo.source, repo.environment, Redaction.of(Map.empty)),
      by,
      secret
    )

  /** The shutdown that runs `command` with `sh -c`, in whatever copy it is run in. */
  def shutdownOf(command: String): Shutdown = {
    val argv = Argv
      .of("sh", "-c", command)
      .fold(why => throw new java.lang.AssertionError(why), identity)
    Shutdown(argv, None)
  }

  /** Whether `in` has the local branch `branch`. */
  def hasBranch(repo: Repo^, in: Path, branch: String): Boolean = {
    val argv = Argv
      .of("git", "-C", in.toString, "rev-parse", "--verify", "--quiet", s"refs/heads/$branch")
      .getOrElse(throw new IllegalArgumentException(branch))
    repo.processes.run(argv, RelPath.Root, 30.seconds).exists(_.exit == 0)
  }
}
