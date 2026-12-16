package grit.host.git

import java.net.URI
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import grit.core.clock.SetClock
import grit.core.host.{
  Argv,
  Branch,
  Handing,
  HostError,
  RelPath,
  RemoteRepository,
  Started,
  Variables
}
import grit.core.secret.Secret
import grit.host.checkout.{LocalHanding, Redaction}
import grit.host.git.GitFixture.*

import utest.*

/** [[LocalBranch]] over a real clone, its declared repository the fixture's bare origin, and a
  * remote repository kept in memory.
  */
object LocalBranchTests extends TestSuite {

  /** A [[Handing]] that keeps each argv it builds, and the variables it is given. */
  private final class Recording(inner: Handing^) extends Handing {
    val argvs = new java.util.concurrent.CopyOnWriteArrayList[Argv]()
    val variables = new java.util.concurrent.CopyOnWriteArrayList[Map[String, String]]()
    def startedAll[A](dir: RelPath, secrets: Vector[Secret], vars: Variables)(
        argv: Vector[String] -> Either[String, Argv]
    )(body: Started^ => A): Either[HostError, A] = {
      val _ = variables.add(vars.values)
      inner.startedAll(dir, secrets, vars) { paths =>
        val built = argv(paths)
        built.foreach(a => argvs.add(a))
        built
      }(body)
    }
  }

  private def handing(repo: Repo^): LocalHanding =
    new LocalHanding(repo.source, repo.environment, Redaction.of(Map.empty))

  private def branch(repo: Repo^, remoteRepository: FakeRemoteRepository): LocalBranch^ =
    handedBy(repo, remoteRepository, handing(repo))

  /** `grit/w1` of `repo`'s clone, git run there, handed `secret` by `by`. */
  private def handedBy(
      repo: Repo^,
      remoteRepository: FakeRemoteRepository,
      by: Handing^
  ): LocalBranch^ = GitFixture.handedBy(repo, remoteRepository, by).of(work("w1"))

  private val commit = Seq("-c", "user.name=g", "-c", "user.email=g@example.invalid")

  /** `grit/w1` in the clone, one commit `subject` past main, the clone left on main. */
  private def onBranch(repo: Repo^, subject: String): Unit = {
    val _ = git(repo, repo.source, "checkout", "--quiet", "-B", "grit/w1")
    val _ = git(repo, repo.source, (commit ++ Seq("commit", "--allow-empty", "-qm", subject))*)
    val _ = git(repo, repo.source, "checkout", "--quiet", "main")
  }

  private def refs(repo: Repo^, in: Path): Vector[String] =
    git(repo, in, "for-each-ref", "--format=%(refname)").output.text.linesIterator.toVector

  private def at(repo: Repo^, in: Path, ref: String): String =
    git(repo, in, "rev-parse", ref).output.text.trim

  /** The address an offer that opened a pull request, or found one open, answers. */
  private def opened(e: Either[HostError, Branch.OfferAnswer]): URI = e match {
    case Right(Branch.OfferAnswer.Requested(RemoteRepository.PullRequest.Open(at))) => at
    case other => throw new java.lang.AssertionError(s"not open: $other")
  }

  private def right[A](e: Either[HostError, A]): A =
    e.fold(why => throw new java.lang.AssertionError(why.message), identity)

  val tests = Tests {
    test("offer pushes grit/{work} alone to the declared repository, and opens its pull request") {
      inRepository { repo =>
        onBranch(repo, "fix")
        val _ = git(repo, repo.source, "branch", "other")
        val _ = git(repo, repo.source, "tag", "v1")
        val _ = git(repo, repo.source, "config", "push.followTags", "true")
        val remoteRepository = new FakeRemoteRepository(repo.origin.toString)
        val offered = branch(repo, remoteRepository).offer("Fix it", "Fixed.")
        (
          offered,
          refs(repo, repo.origin),
          at(repo, repo.origin, "refs/heads/grit/w1") == at(repo, repo.source, "grit/w1"),
          remoteRepository.opens.asScala.toVector
        ) ==> (
          Right(
            Branch.OfferAnswer
              .Requested(
                RemoteRepository.PullRequest.Open(URI.create("https://remote.invalid/pull/1"))
              )
          ),
          Vector("refs/heads/grit/w1", "refs/heads/main"),
          true,
          Vector(("grit/w1", "Fix it", "Fixed."))
        )
      }
    }
    test(
      "an offer of a branch holding nothing origin's default lacks pushes nothing and opens nothing"
    ) {
      inRepository { repo =>
        val _ = git(repo, repo.source, "branch", "grit/w1", "main")
        val remoteRepository = new FakeRemoteRepository(repo.origin.toString)
        val offered = branch(repo, remoteRepository).offer("Fix it", "Fixed.")
        (
          offered,
          refs(repo, repo.origin),
          remoteRepository.opens.asScala.toVector,
          remoteRepository.asked.asScala.toVector
        ) ==> (
          Right(Branch.OfferAnswer.NothingAhead),
          Vector("refs/heads/main"),
          Vector.empty,
          Vector.empty
        )
      }
    }
    test(
      "a branch the repository holds diverged from is refused, never forced, and nothing opens; the refusal says to report it, or else offer again"
    ) {
      inRepository { repo =>
        onBranch(repo, "first")
        val _ = git(repo, repo.source, "push", "--quiet", "origin", "grit/w1")
        val held = at(repo, repo.origin, "refs/heads/grit/w1")
        val _ = git(repo, repo.source, "branch", "-f", "grit/w1", "main")
        onBranch(repo, "rewritten")
        val remoteRepository = new FakeRemoteRepository(repo.origin.toString)
        val offered = branch(repo, remoteRepository).offer("Fix it", "Fixed.")
        (
          offered.left.map { e =>
            // git's refusal, in its words; its advice after them differs between its versions.
            val m = e.message
            m.startsWith(s"Pushing grit/w1 to ${repo.origin} exited 1: ") &&
            m.contains("[rejected]") && m.contains("grit/w1 -> grit/w1 (non-fast-forward)") &&
            m.endsWith(
              ". No pull request was opened. If the repository rejected the branch, report it " +
                "in your reply; otherwise call offer_pull_request again."
            )
          },
          at(repo, repo.origin, "refs/heads/grit/w1"),
          remoteRepository.opens.size
        ) ==> (Left(true), held, 0)
      }
    }
    test("offered again while open, it pushes what was committed since and opens none") {
      inRepository { repo =>
        onBranch(repo, "first")
        val remoteRepository = new FakeRemoteRepository(repo.origin.toString)
        val first = branch(repo, remoteRepository).offer("Fix it", "Fixed.")
        val _ = git(repo, repo.source, "checkout", "--quiet", "grit/w1")
        val _ = git(repo, repo.source, (commit ++ Seq("commit", "--allow-empty", "-qm", "more"))*)
        val second = branch(repo, remoteRepository).offer("Fix it again", "Again.")
        (
          first == second,
          at(repo, repo.origin, "refs/heads/grit/w1") == at(repo, repo.source, "grit/w1"),
          remoteRepository.opens.size
        ) ==> (true, true, 1)
      }
    }
    test("offered after its pull request closed, it answers so, pushes nothing and opens none") {
      inRepository { repo =>
        onBranch(repo, "first")
        val remoteRepository = new FakeRemoteRepository(repo.origin.toString)
        val b = branch(repo, remoteRepository)
        val _ = right(b.offer("Fix it", "Fixed."))
        val pushed = at(repo, repo.origin, "refs/heads/grit/w1")
        remoteRepository.close("grit/w1", pushed)
        val _ = git(repo, repo.source, "checkout", "--quiet", "grit/w1")
        val _ = git(repo, repo.source, (commit ++ Seq("commit", "--allow-empty", "-qm", "more"))*)
        val again = b.offer("Fix it again", "Again.")
        (
          again,
          at(repo, repo.origin, "refs/heads/grit/w1") == pushed,
          remoteRepository.opens.size
        ) ==> (
          Right(
            Branch.OfferAnswer.Requested(
              RemoteRepository.PullRequest
                .Closed(URI.create("https://remote.invalid/pull/1"), pushed)
            )
          ),
          true,
          1
        )
      }
    }
    test(
      "a branch stands Unpushed, Pushed with none opened, its pull request open once offered, closed or merged whatever was committed since"
    ) {
      inRepository { repo =>
        onBranch(repo, "first")
        val remoteRepository = new FakeRemoteRepository(repo.origin.toString)
        val b = branch(repo, remoteRepository)
        val before = b.stands
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/w1")
        val pushed = b.stands
        val offered = opened(b.offer("Fix it", "Fixed."))
        val open = b.stands
        val head = at(repo, repo.origin, "refs/heads/grit/w1")
        val _ = git(repo, repo.source, "checkout", "--quiet", "grit/w1")
        val _ = git(repo, repo.source, (commit ++ Seq("commit", "--allow-empty", "-qm", "more"))*)
        val _ = git(repo, repo.source, "checkout", "--quiet", "main")
        val unpushed = b.stands
        remoteRepository.close("grit/w1", head)
        val closed = b.stands
        val merging = new FakeRemoteRepository(repo.origin.toString)
        val m = branch(repo, merging)
        val merged = opened(m.offer("Fix it", "Fixed."))
        val mergedHead = at(repo, repo.origin, "refs/heads/grit/w1")
        merging.merge("grit/w1", mergedHead)
        (before, pushed, open, unpushed, closed, m.stands) ==> (
          Right(Branch.Stands.Unpushed),
          Right(Branch.Stands.Pushed),
          Right(Branch.Stands.Requested(RemoteRepository.PullRequest.Open(offered))),
          Right(Branch.Stands.Unpushed),
          Right(Branch.Stands.Requested(RemoteRepository.PullRequest.Closed(offered, head))),
          Right(Branch.Stands.Requested(RemoteRepository.PullRequest.Merged(merged, mergedHead)))
        )
      }
    }
    test(
      "the token reaches git only by the helper's file, asked for the declared repository alone, hooks off"
    ) {
      inRepository { repo =>
        onBranch(repo, "first")
        val recording = new Recording(handing(repo))
        val _ = right(
          handedBy(repo, new FakeRemoteRepository(repo.origin.toString), recording)
            .offer("Fix it", "Fixed.")
        )
        val pushed = recording.argvs.asScala.toVector.headOption.map(_.args).getOrElse(Nil)
        val declared = repo.origin.toString
        (
          pushed.exists(_.contains(token)),
          recording.variables.asScala.exists(_.values.exists(_.contains(token))),
          pushed.take(6).map(_.takeWhile(_ != '!')),
          pushed.drop(6)
        ) ==> (
          false,
          false,
          List(
            "-c",
            "credential.helper=",
            "-c",
            s"credential.$declared.helper=",
            "-c",
            "core.hooksPath=/dev/null"
          ),
          List(
            "push",
            "--quiet",
            "--no-follow-tags",
            declared,
            "refs/heads/grit/w1:refs/heads/grit/w1"
          )
        )
      }
    }
    test("the helper, asked for a credential, answers the password read from its file") {
      val dir = Files.createTempDirectory("grit-helper")
      try {
        val file = Files.writeString(dir.resolve("secret"), token)
        val shell = LocalBranch.helper(file.toString).stripPrefix("!")
        val p = new ProcessBuilder("sh", "-c", s"$shell get").redirectErrorStream(true).start()
        val said = new String(p.getInputStream.readAllBytes())
        (p.waitFor(), said) ==> (0, s"username=x-access-token\npassword=$token\n")
      } finally {
        Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete)
      }
    }
    test("a handed path the helper could not name unquoted is refused, and nothing runs") {
      val to = Remote.of("/srv/repo.git")
      (
        to.flatMap(LocalBranch.argv(_, "/tmp/a b/secret", "push")).isLeft,
        to.flatMap(LocalBranch.argv(_, "/tmp/a;rm/secret", "push")).isLeft,
        to.flatMap(LocalBranch.argv(_, "/tmp/grit-handed-1/secret", "push")).isRight
      ) ==> (true, true, true)
    }
    test("a remote is an https address with no user in it, or an absolute path") {
      Vector(
        "https://github.com/acme/app.git",
        "/srv/app.git",
        "http://github.com/acme/app.git",
        "https://x:ghs_t@github.com/acme/app.git",
        "relative/app.git",
        "origin",
        "https://github.com/acme/app.git\n"
      ).map(Remote.of(_).isRight) ==> Vector(true, true, false, false, false, false, false)
    }
    test(
      "git fetches from a remote only at its own host and path, by https, or ssh as git on port 22"
    ) {
      val github = Remote.of("https://github.com/acme/app.git").fold(sys.error, identity)
      val path = Remote.of("/srv/app.git").fold(sys.error, identity)
      Vector(
        github -> "https://github.com/acme/app.git",
        github -> "https://GitHub.com/acme/app",
        github -> "https://github.com/acme/app/",
        github -> "git@github.com:acme/app.git",
        github -> "ssh://git@github.com/acme/app.git",
        github -> "ssh://git@github.com:22/acme/app",
        path -> "/srv/app.git",
        github -> "https://github.com/acme/App.git",
        github -> "https://github.com/acme/app.git.git",
        github -> "https://www.github.com/acme/app.git",
        github -> "http://github.com/acme/app.git",
        github -> "git://github.com/acme/app.git",
        github -> "https://x:ghs_t@github.com/acme/app.git",
        github -> "https://github.com:443/acme/app.git",
        github -> "me@github.com:acme/app.git",
        github -> "ssh://git@github.com:2222/acme/app.git",
        github -> "ssh://me@github.com/acme/app.git",
        github -> "https://github.com/acme/app.git/x",
        path -> "/srv/other.git",
        path -> "file:///srv/app.git"
      ).map((remote, url) => remote.fetchedBy(url)) ==>
        Vector.fill(7)(true) ++ Vector.fill(13)(false)
    }

    test("a remote at a port is fetched from by its own address as written, and by no other") {
      val ported = Remote.of("https://git.example.com:8443/acme/app.git").fold(sys.error, identity)
      Vector(
        "https://git.example.com:8443/acme/app.git",
        "https://git.example.com:8443/acme/app",
        "https://git.example.com/acme/app.git"
      ).map(ported.fetchedBy) ==> Vector(true, false, false)
    }
    test("a remote's address is shown without the user and password in it") {
      Vector(
        "https://x:ghs_secret@github.com/acme/app.git",
        "https://ghs_secret@github.com/acme/app.git",
        "git@github.com:acme/app.git",
        "/srv/app.git"
      ).map(OriginUrl.shown) ==> Vector(
        "https://github.com/acme/app.git",
        "https://github.com/acme/app.git",
        "git@github.com:acme/app.git",
        "/srv/app.git"
      )
    }
    test(
      "a copy whose .git a run rewrote still pushes the clone's branch to the declared repository"
    ) {
      inRepository { repo =>
        val copies = new WorkingCopies(
          repository,
          repo.source,
          repo.root,
          grit.core.place.BranchPrefix.Grit,
          repo.processes,
          repo.inCopies,
          new SetClock(java.time.Instant.EPOCH)
        )
        val copy = right(copies.opened(work("w1")))
        val _ = git(repo, copy, (commit ++ Seq("commit", "--allow-empty", "-qm", "in copy"))*)
        val elsewhere = Files.createDirectories(repo.root.resolveSibling("planted"))
        Files.writeString(copy.resolve(".git"), s"gitdir: $elsewhere\n")
        val _ = right(
          branch(repo, new FakeRemoteRepository(repo.origin.toString)).offer("Fix it", "Fixed.")
        )
        at(repo, repo.origin, "refs/heads/grit/w1") ==> at(repo, repo.source, "grit/w1")
      }
    }
    test("the clone's hooks do not run when its branch is pushed") {
      inRepository { repo =>
        onBranch(repo, "first")
        val ran = repo.root.resolveSibling("hook-ran")
        val hook = repo.source.resolve(".git").resolve("hooks").resolve("pre-push")
        Files.createDirectories(hook.getParent)
        Files.writeString(hook, s"#!/bin/sh\ntouch $ran\n")
        hook.toFile.setExecutable(true)
        val offered =
          branch(repo, new FakeRemoteRepository(repo.origin.toString)).offer("Fix it", "Fixed.")
        (offered.isRight, Files.exists(ran)) ==> (true, false)
      }
    }
    test(
      "retired deletes the remote's branch at its tip, is Gone where the remote lacks it, and keeps one moved past it"
    ) {
      inRepository { repo =>
        onBranch(repo, "fix")
        val tip = at(repo, repo.source, "grit/w1")
        val b = branch(repo, new FakeRemoteRepository(repo.origin.toString))
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/w1")
        val deleted = b.retired(tip)
        val afterDeleted = refs(repo, repo.origin)
        val gone = b.retired(tip)
        val _ = git(repo, repo.source, "checkout", "--quiet", "-b", "theirs", "grit/w1")
        val _ = git(repo, repo.source, (commit ++ Seq("commit", "--allow-empty", "-qm", "theirs"))*)
        val _ = git(repo, repo.source, "checkout", "--quiet", "main")
        val theirs = at(repo, repo.source, "theirs")
        val _ =
          git(
            repo,
            repo.source,
            "push",
            "--quiet",
            repo.origin.toString,
            "theirs:refs/heads/grit/w1"
          )
        (
          deleted,
          afterDeleted,
          gone,
          b.retired(tip),
          at(repo, repo.origin, "refs/heads/grit/w1")
        ) ==> (
          Right(LocalBranch.Retired.Deleted),
          Vector("refs/heads/main"),
          Right(LocalBranch.Retired.Gone),
          Right(LocalBranch.Retired.Moved(theirs)),
          theirs
        )
      }
    }
    test("retired is Refused, with the remote's reason, when the remote declines the deletion") {
      inRepository { repo =>
        onBranch(repo, "fix")
        val tip = at(repo, repo.source, "grit/w1")
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/w1")
        // The bare origin's own hook, as a server's protected branch declines.
        val hook = repo.origin.resolve("hooks").resolve("update")
        Files.writeString(hook, "#!/bin/sh\nexit 1\n")
        val _ = hook.toFile.setExecutable(true)
        (
          branch(repo, new FakeRemoteRepository(repo.origin.toString)).retired(tip),
          at(repo, repo.origin, "refs/heads/grit/w1")
        ) ==> (Right(LocalBranch.Retired.Refused("[remote rejected] (hook declined)")), tip)
      }
    }
    test(
      "retired fails, deleting nothing, when the remote cannot be reached or the clone's branch is not at the tip"
    ) {
      inRepository { repo =>
        onBranch(repo, "fix")
        val tip = at(repo, repo.source, "grit/w1")
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/w1")
        val b = branch(repo, new FakeRemoteRepository(repo.origin.toString))
        val away = repo.origin.resolveSibling("away.git")
        Files.move(repo.origin, away)
        val unreachable = b.retired(tip)
        Files.move(away, repo.origin)
        val main = at(repo, repo.source, "main")
        (
          unreachable.left.map(
            _.message.startsWith(
              s"Deleting grit/w1 at ${repo.origin} exited 128: fatal: '${repo.origin}' does not " +
                "appear to be a git repository"
            )
          ),
          b.retired(main),
          at(repo, repo.origin, "refs/heads/grit/w1")
        ) ==> (
          Left(true),
          Left(HostError.Failed(s"grit/w1 is at $tip in the clone, not $main.")),
          tip
        )
      }
    }
    test(
      "retiredThere deletes the remote's branch at its tip though the clone has none, and keeps one moved past it"
    ) {
      inRepository { repo =>
        onBranch(repo, "fix")
        val tip = at(repo, repo.source, "grit/w1")
        val b = branch(repo, new FakeRemoteRepository(repo.origin.toString))
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/w1")
        val _ = git(repo, repo.source, "branch", "-D", "grit/w1")
        val deleted = b.retiredThere(tip)
        val afterDeleted = refs(repo, repo.origin)
        val gone = b.retiredThere(tip)
        val noBranch = b.retired(tip)
        val _ = git(repo, repo.source, "checkout", "--quiet", "-b", "theirs", tip)
        val _ = git(repo, repo.source, (commit ++ Seq("commit", "--allow-empty", "-qm", "theirs"))*)
        val _ = git(repo, repo.source, "checkout", "--quiet", "main")
        val theirs = at(repo, repo.source, "theirs")
        val _ =
          git(
            repo,
            repo.source,
            "push",
            "--quiet",
            repo.origin.toString,
            "theirs:refs/heads/grit/w1"
          )
        (
          deleted,
          afterDeleted,
          gone,
          noBranch,
          b.retiredThere(tip),
          at(repo, repo.origin, "refs/heads/grit/w1")
        ) ==> (
          Right(LocalBranch.Retired.Deleted),
          Vector("refs/heads/main"),
          Right(LocalBranch.Retired.Gone),
          Left(HostError.Failed("The clone has no branch grit/w1.")),
          Right(LocalBranch.Retired.Moved(theirs)),
          theirs
        )
      }
    }
    test(
      "the delete is handed the token as the push is, by the helper's file, hooks off, in git's C locale"
    ) {
      inRepository { repo =>
        onBranch(repo, "fix")
        val tip = at(repo, repo.source, "grit/w1")
        val _ = git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/w1")
        val recording = new Recording(handing(repo))
        val _ = right(
          handedBy(repo, new FakeRemoteRepository(repo.origin.toString), recording).retired(tip)
        )
        val deleting = recording.argvs.asScala.toVector.headOption.map(_.args).getOrElse(Nil)
        val declared = repo.origin.toString
        (
          deleting.exists(_.contains(token)),
          deleting.take(6).map(_.takeWhile(_ != '!')),
          deleting.drop(6),
          recording.variables.asScala.toVector.map(_.get("LC_ALL"))
        ) ==> (
          false,
          List(
            "-c",
            "credential.helper=",
            "-c",
            s"credential.$declared.helper=",
            "-c",
            "core.hooksPath=/dev/null"
          ),
          List(
            "push",
            "--porcelain",
            s"--force-with-lease=refs/heads/grit/w1:$tip",
            declared,
            ":refs/heads/grit/w1"
          ),
          Vector(Some("C"))
        )
      }
    }
  }
}
