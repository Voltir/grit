package grit.app.main

import java.nio.file.{Files, Path}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

import grit.core.agent.{Subagent, Subagents}
import grit.core.clock.Clock
import grit.core.files.PagedText
import grit.core.host.{Allowlist, Argv, MachineName, RemoteRepository, SetUp}
import grit.core.id.{AgentType, SourceId, WorkflowId}
import grit.core.identity.Account
import grit.core.message.{Message, SpendCap, Tokens}
import grit.core.model.{Assignment, Ladder, Policy}
import grit.core.period.LifecycleSettings
import grit.core.persona.Persona
import grit.core.place.{Namespace, Place}
import grit.core.secret.{Secret, Variable as SecretVariable}
import grit.core.speech.Speaking
import grit.core.spend.Budget
import grit.core.store.{Origin, Tx}
import grit.core.visibility.{
  Cap,
  Cleared,
  Compartment,
  Compartments,
  DeclaredLabel,
  Integrity,
  Label,
  Labelled,
  Level,
  Party,
  RoomLabels,
  Visibility
}
import grit.dbos.engine.LiveEngine
import grit.dbos.sql.{DbConfig, LiveDb, TestPostgres}
import grit.host.checkout.Redaction
import grit.host.git.GitFixture
import grit.kit.deployment.{
  Assembly,
  Deployment,
  Offer,
  Offered,
  Placer,
  PullRequests,
  RepositoryWork
}
import grit.kit.environment.Secrets
import grit.kit.run.Kit
import grit.models.{StubModels, StubProvider}
import grit.turn.{Turn, TurnLoop}

import utest.*

/** Against Postgres and DBOS, over a real git clone: a served deployment ([[Kit.opened]]) hosts the
  * repository its coding subagent works in, so a child a task's turn delegates to runs its tools
  * in a working copy of its own, on its own branch. The stub model calls what each message names.
  */
object ServedRepositoryLiveTests extends TestSuite {

  private def ok[A](e: Either[String, A]): A =
    e.fold(why => throw new java.lang.AssertionError(why), identity)

  // The stub's pair, so a visibility can clear it as a party.
  private val assigned = Assignment(StubModels.Ref, 100, None)

  /** A coder's allowlist as a deployment declares one: `git add` and `git commit` alone among
    * git's commands, and a build.
    */
  private val allowlist: Allowlist = allowing()

  /** [[allowlist]]'s rules, `cleared` among them. */
  private def allowing(cleared: Vector[Allowlist.Rule] = Vector.empty): Allowlist = ok(
    Allowlist.of(
      Vector(
        Allowlist.Rule.Leading(ok(Argv.of("git", "add"))),
        Committing,
        Allowlist.Rule.Leading(ok(Argv.of("./mill")))
      ),
      10.minutes,
      cleared
    )
  )

  private lazy val Committing = Allowlist.Rule.Leading(ok(Argv.of("git", "commit")))

  private val coder: AgentType = ok(AgentType.of("coder"))

  /** Hosting `work`'s repository on the engine's machine, or on the one `machines` names, its one
    * subagent a coder working there.
    */
  private[main] def deployment(
      work: RepositoryWork,
      machines: Option[(MachineName, Int)] = None,
      visibility: Visibility = Visibility.Shipped,
      permitted: Allowlist = allowlist
  ): Deployment = {
    val coding = ok(
      Subagent.of(
        coder,
        ok(Persona.of("Coder")),
        Ladder.one(assigned),
        Subagent.Tools.Coding(Vector.empty, work.repository, permitted),
        ok(SpendCap.of(BigDecimal("0.05"))),
        Integrity.WritesOut
      )
    )
    Deployment
      .of(
        plugins = Vector.empty,
        policy = Policy.one(assigned, assigned, assigned, assigned),
        offer = Offer(Offered.Read, TurnLoop.Rounds.of(3).getOrElse(sys.error("rounds"))),
        assembly = Assembly.Linear(Tokens(4000)),
        placer = Placer.Off("no classifier here"),
        lifecycle = LifecycleSettings.Default,
        budget = Budget(java.time.ZoneOffset.UTC, None),
        speaking = Speaking.Off,
        sweep = 30.seconds,
        persona = grit.core.persona.Persona.Grit,
        formats = PagedText.formats,
        subagents = ok(Subagents.of(Vector(coding))),
        repositories = Vector(work),
        holding = machines.toVector.map((m, _) => work.repository -> m),
        runs = machines.toMap,
        visibility = visibility
      )
      .fold(r => sys.error(r.message), identity)
  }

  /** The copies under `copies` for the repository, each a directory, its lock beside it. */
  private def made(copies: Path): Vector[Path] =
    if (!Files.isDirectory(copies)) Vector.empty
    else {
      val listing = Files.list(copies)
      try listing.iterator.asScala.filter(Files.isDirectory(_)).toVector
      finally listing.close()
    }

  private val TokenVar = "GRIT_REMOTE_REPOSITORY_TOKEN"

  private val Trial = ok(Compartment.of("trial"))

  /** The environment of a machine holding `repo`'s source checkout as its clone, its copies under
    * `repo`'s root.
    */
  private[main] def holding(repo: GitFixture.Repo^): Map[String, String] =
    Map(
      "GRIT_REPOSITORIES" -> s"${GitFixture.repository.name}=${repo.source}",
      "GRIT_COPIES" -> repo.root.toString
    )

  /** Work in `repo`, every run of it pushing to `remote`, each copy made holding one commit past
    * origin's default branch, as a run that committed its change leaves it.
    */
  private def pushingClone(
      repo: GitFixture.Repo^,
      remote: GitFixture.FakeRemoteRepository
  ): RepositoryWork = {
    // A copy is a worktree of the clone, so it commits under the clone's own identity.
    val _ = GitFixture.git(repo, repo.source, "config", "user.name", "t")
    val _ = GitFixture.git(repo, repo.source, "config", "user.email", "t@example.com")
    // `open` hands back the one fake, so the test reads what the run asked of it: a capability
    // only handed back is not charged to a declaration (docs/capture-checking.md).
    val declared = new RemoteRepository.Declared(
      "acme/app",
      Place.under(Namespace.Service, Vector("github", "acme", "app")),
      SecretVariable(TokenVar)
    ) {
      def open(secret: Secret, clock: Clock^): Either[String, RemoteRepository^] = Right(remote)
    }
    RepositoryWork(
      GitFixture.repository,
      None,
      pullRequests = PullRequests.FromEveryRun(declared),
      setUp =
        Some(ok(SetUp.of(ok(Argv.of("git", "commit", "--allow-empty", "-qm", "fix")), 1.minute)))
    )
  }

  /** The branches under `grit/` that `repo`'s origin holds. */
  private def onOrigin(repo: GitFixture.Repo^): Vector[String] =
    GitFixture
      .git(repo, repo.origin, "branch", "--list", "--format=%(refname:short)", "grit/*")
      .output
      .text
      .linesIterator
      .map(_.trim)
      .filter(_.nonEmpty)
      .toVector

  /** A task's turn in `d`, served over a fresh database named `name` with `env` beside its own
    * (its clones among it),
    * delegating `task` to the coder; `after` once that turn ended, before the deployment closes.
    */
  private def delegated[A](name: String, d: Deployment, env: Map[String, String], task: String)(
      after: DbConfig => A
  ): A = {
    val config = TestPostgres.freshDatabase(name)
    val engine = LiveEngine.open(config, Turn.Epoch, visibility = d.visibility)
    try {
      val all = env ++ Map(
        DbConfig.UrlVar -> config.jdbcUrl,
        DbConfig.UserVar -> config.user,
        DbConfig.PasswordVar -> config.password
      )
      val secrets =
        Secrets.of(all, d, Right("test-machine")).fold(r => sys.error(r.message), identity)
      val hosted =
        Kit
          .cloned(d, secrets.clones, d.machines.engine, Redaction.of(Map.empty))
          .fold(f => sys.error(f.message), identity)
      val delegate = ujson.Obj("agent" -> "coder", "task" -> task)
      val turn = (for {
        turn <- engine.inbox.ingest(
          Origin.Task("served", "parent"),
          SourceId("served-1"),
          Message.User(s"hand it on ${StubProvider.calling("delegate")}${delegate.render()}"),
          Account.Local,
          None
        )
        _ <- engine.inbox.startTurn(turn)
      } yield turn).fold(e => sys.error(s"inbox: $e"), identity)
      val log = org.slf4j.LoggerFactory.getLogger("grit.serve")
      Kit.opened(
        engine,
        d,
        hosted,
        secrets,
        all,
        Clock.system(),
        _ => (),
        log,
        grit.core.host.Admissions.unbounded
      ) match {
        case Left(failure) => sys.error(failure.toString)
        case Right(opened) =>
          try {
            val id = WorkflowId.value(turn.workflowId)
            val limit = 2.minutes
            if (!ended(config, id, limit))
              sys.error(s"the delegating turn $id has not ended in $limit")
            val _ = engine.awaitTurn(turn)
            after(config)
          } finally opened.close()
      }
    } finally engine.close()
  }

  /** Whether workflow `id`'s run in the database `config` names ends within `limit`, polled
    * every 50 ms, so a turn that never ends fails its test rather than hanging the suite.
    */
  private def ended(config: DbConfig, id: String, limit: FiniteDuration): Boolean = {
    def done = LiveDb.transaction(config) { (tx: Tx^) ?=>
      val conn: java.sql.Connection^{tx} = Tx.connection(tx)
      Using.resource(
        conn.prepareStatement("SELECT status FROM dbos.workflow_status WHERE workflow_uuid = ?")
      ) { ps =>
        ps.setString(1, id)
        Using.resource(ps.executeQuery()) { rs =>
          rs.next() && rs.getString(1) != "PENDING" && rs.getString(1) != "ENQUEUED"
        }
      }
    }
    val until = System.nanoTime() + limit.toNanos
    var held = done
    while (!held && System.nanoTime() < until) {
      Thread.sleep(50)
      held = done
    }
    held
  }

  /** The integrity level of each kept result of an offer that opened a pull request, in the
    * database `config` names.
    */
  private def offerBelieved(config: DbConfig): Vector[Int] =
    LiveDb.transaction(config) { (tx: Tx^) ?=>
      val conn: java.sql.Connection^{tx} = Tx.connection(tx)
      Using.resource(
        conn.prepareStatement(
          "SELECT l.level FROM grit.entries e JOIN grit.integrity_labels l ON l.id = " +
            "e.integrity_id WHERE e.payload #>> '{message,content}' LIKE ? ORDER BY e.seq"
        )
      ) { ps =>
        ps.setString(1, "%The branch is pushed; its pull request is open at%")
        Using.resource(ps.executeQuery()) { rs =>
          val out = Vector.newBuilder[Int]
          while (rs.next()) out += rs.getInt(1)
          out.result()
        }
      }
    }

  /** The task that has the coder offer its branch, and nothing else. */
  private val offering: String = {
    val offer = ujson.Obj("title" -> "Fix", "body" -> "Fixed.", "to" -> "acme/app")
    s"Offer the change.\n${StubProvider.calling("offer_pull_request")}${offer.render()}\n"
  }

  val tests = Tests {
    test(
      "a served child whose clone's every run pushes opens one pull request from its branch, pushed to origin, and its sweep deletes a merged run's branch there"
    ) {
      GitFixture.inRepository { repo =>
        val remote = new GitFixture.FakeRemoteRepository(repo.origin.toString)
        val _ = GitFixture.git(repo, repo.source, "checkout", "--quiet", "-B", "grit/done", "main")
        val _ = GitFixture.git(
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
          "done"
        )
        val tip = GitFixture.git(repo, repo.source, "rev-parse", "HEAD").output.text.trim
        val _ = GitFixture.git(repo, repo.source, "checkout", "--quiet", "main")
        val _ =
          GitFixture.git(repo, repo.source, "push", "--quiet", repo.origin.toString, "grit/done")
        val _ = remote.open("grit/done", "Done", "Done.")
        remote.merge("grit/done", tip)
        // The repository capped at member, as a deployment's declared repositories are.
        val capped = Visibility
          .of(
            Compartments.Shipped,
            RoomLabels.Public,
            Vector.empty,
            Vector.empty,
            caps = Vector(Cap(GitFixture.repository.place, Integrity.Member))
          )
          .fold(e => throw new java.lang.AssertionError(e.toString), identity)
        val d = deployment(
          pushingClone(repo, remote),
          visibility = capped,
          permitted = allowing(Vector(Committing))
        )
        delegated("served_push", d, holding(repo) + (TokenVar -> GitFixture.token), offering) {
          config =>
            val opened = remote.opens.asScala.toVector.map(_._1).filter(_ != "grit/done")
            (
              opened.size,
              opened.forall(_.startsWith("grit/s")),
              onOrigin(repo) == opened,
              offerBelieved(config)
            ) ==> (1, true, true, Vector(Integrity.Level.Member.ordinal))
        }
      }
    }

    test(
      "a served child's offer is refused when its run is classified above its remote's place, and nothing is pushed or opened; at its remote's label it opens one"
    ) {
      // The same deployment twice, but for the repository's label: the remote's place is
      // internal, as every unmapped place is, and the stub is cleared for both labels.
      def offered(repository: DeclaredLabel, name: String): (Int, Int, Int) =
        GitFixture.inRepository { repo =>
          val remote = new GitFixture.FakeRemoteRepository(repo.origin.toString)
          val visibility = (for {
            compartments <- Compartments.of(Vector(Trial)).left.map(_.toString)
            rooms <- RoomLabels
              .of(
                Vector(GitFixture.repository.place -> repository),
                Labelled.Mapped(Label.at(Level.Internal))
              )
              .left
              .map(_.toString)
            stub <- Party.of(StubModels.Ref).toRight("the stub's party")
            v <- Visibility
              .of(
                compartments,
                rooms,
                Vector.empty,
                Vector.empty,
                clearances = Vector(Cleared(stub, Label.at(Level.Confidential, Trial)))
              )
              .left
              .map(_.toString)
          } yield v).fold(e => throw new java.lang.AssertionError(e), identity)
          val d = deployment(
            pushingClone(repo, remote),
            visibility = visibility,
            permitted = allowing(Vector(Committing))
          )
          delegated(name, d, holding(repo) + (TokenVar -> GitFixture.token), offering) { _ =>
            (
              made(repo.root.resolve(GitFixture.repository.name)).size,
              remote.opens.size,
              onOrigin(repo).size
            )
          }
        }
      (
        offered(Label.at(Level.Confidential, Trial), "served_push_above"),
        offered(Label.at(Level.Internal), "served_push_level")
      ) ==> ((1, 0, 0), (1, 1, 1))
    }

    test(
      "a served deployment's coding child, delegated to from a task's turn, writes in a working copy of its own on its own branch"
    ) {
      GitFixture.inRepository { repo =>
        val d = deployment(RepositoryWork(GitFixture.repository, None))
        val write = ujson.Obj("path" -> "hello.txt", "content" -> "hello\n")
        val task = s"Write the greeting.\n${StubProvider.calling("write")}${write.render()}\n"
        delegated("served_repository", d, holding(repo), task) { _ =>
          val copies = made(repo.root.resolve(GitFixture.repository.name))
          val seen = copies.map { copy =>
            val name = copy.getFileName.toString
            val branch =
              GitFixture.git(repo, copy, "rev-parse", "--abbrev-ref", "HEAD").output.text.trim
            (
              branch == s"grit/$name",
              name.startsWith("s"),
              Option.when(Files.exists(copy.resolve("hello.txt")))(
                Files.readString(copy.resolve("hello.txt"))
              )
            )
          }
          (seen, Files.exists(repo.source.resolve("hello.txt"))) ==> (
            Vector((true, true, Some("hello\n"))),
            false
          )
        }
      }
    }
  }
}
