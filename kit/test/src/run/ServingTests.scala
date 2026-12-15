package grit.kit.run

import scala.concurrent.duration.{DurationInt, FiniteDuration}

import grit.core.admin.InMemoryAdministration
import grit.core.agent.{SubagentFixtures, Subagents}
import grit.core.clock.{Clock, SetClock}
import grit.core.document.InMemoryDocuments
import grit.core.edge.InMemoryJoins
import grit.core.edge.{
  Attesting,
  EdgeRefusal,
  EdgeStores,
  InMemoryAcknowledgements,
  InMemoryDeliveries,
  InMemoryEdges,
  InMemoryOrigins,
  ServedEdge,
  Variable
}
import grit.core.edge.{Desk, DeskError, Desks, ToolRequest}
import grit.core.files.NoIntake
import grit.core.host.{Admissions, Allowlist, Argv, MachineName, RemoteRepository}
import grit.core.id.{CallSlot, EdgeName, PrincipalId}
import grit.core.inbox.InMemoryInbox
import grit.core.place.{Namespace, Place}
import grit.core.prompt.Fragment
import grit.core.review.InMemoryReviews
import grit.core.secret.Secret
import grit.core.spend.Budget
import grit.core.store.{InMemoryVoucher, Origin, StoreError, TestJot}
import grit.core.tool.{Outcome, ToolSet}
import grit.core.visibility.{Cap, Compartments, Integrity, RoomLabels, Visibility}
import grit.host.checkout.Redaction
import grit.host.git.GitFixture
import grit.kit.deployment.{Deployment, Deployments, PullRequests, RepositoryWork}
import grit.kit.environment.{CloneSource, HeldClone, MachineClones, Secrets}
import grit.tools.Versioning

import utest.*

/** [[Serving]]: a deployment's edges opened, delivered to and closed, over fakes that record
  * what was asked of them.
  */
object ServingTests extends TestSuite {

  /** A clock for an edge opened here; none of them reads it. */
  private def stopped(): Clock^ = new SetClock(java.time.Instant.EPOCH)

  // Fresh for each use: a suite object cannot hold a capability as a field.
  private def stores: EdgeStores^ = advertisingTo(None)

  /** [[stores]], each place's last advertised tools kept in `seen` when given. */
  private def advertisingTo(
      seen: Option[java.util.concurrent.ConcurrentHashMap[Place, ToolSet]]
  ): EdgeStores^ = {
    val desks: Desks^ = seen match {
      case Some(kept) => new Advertising(new InMemoryEdges, kept)
      case None => new InMemoryEdges
    }
    val inbox = InMemoryInbox.fresh(Budget(java.time.ZoneOffset.UTC, None))
    EdgeStores(
      inbox,
      InMemoryAdministration.none(),
      InMemoryJoins.none(),
      inbox.principals,
      new InMemoryDeliveries,
      inbox.ledger,
      new InMemoryAcknowledgements,
      InMemoryReviews.over(inbox),
      new InMemoryOrigins(inbox.conversations),
      (new InMemoryDocuments).reviews.of,
      TestJot(),
      desks,
      new Attesting(InMemoryVoucher.none(), TestJot(), _ => ()),
      new NoIntake
    )
  }

  /** An edge named `called` that records, in `seen`, each open, deliver, look and close; it
    * refuses to open when `refuse` is set, its deliveries fail when `unreadable`, and its looks
    * when `unattestable`.
    */
  private final class Fake(
      called: String,
      seen: java.util.concurrent.ConcurrentLinkedQueue[String],
      refuse: Option[EdgeRefusal] = None,
      unreadable: Boolean = false,
      unattestable: Boolean = false
  ) extends ServedEdge {
    def name: EdgeName = EdgeName(called)
    def needs: Vector[Variable] = Vector.empty
    def asks: ServedEdge.Asks = ServedEdge.Asks.Unanswered
    def open(
        stores: EdgeStores^,
        env: Map[String, String],
        clock: Clock^,
        log: String => Unit
    ): Either[EdgeRefusal, ServedEdge.Open^{stores, clock, log, caps.any}] =
      refuse match {
        case Some(r) => Left(r)
        case None =>
          seen.add(s"open $called")
          Right(new ServedEdge.Open {
            def deliver(): Either[StoreError, Int] = {
              seen.add(s"deliver $called")
              if (unreadable) Left(StoreError.Invalid("gone")) else Right(0)
            }
            override def attest(): Either[StoreError, Int] = {
              seen.add(s"attest $called")
              if (unattestable) Left(StoreError.Invalid("lost")) else Right(1)
            }
            def close(): Unit = { val _ = seen.add(s"close $called") }
          })
      }
  }

  private def log() = new java.util.concurrent.ConcurrentLinkedQueue[String]()

  private val TokenVar = "GRIT_REMOTE_REPOSITORY_TOKEN"

  /** `repo`'s origin as a remote repository, its token in [[TokenVar]]. */
  private def remoteOf(repo: GitFixture.Repo^): RemoteRepository.Declared = {
    val origin = repo.origin.toString
    new RemoteRepository.Declared(
      "acme/app",
      Place.under(Namespace.Service, Vector("github", "acme", "app")),
      grit.core.secret.Variable(TokenVar)
    ) {
      def open(secret: Secret, clock: Clock^): Either[String, RemoteRepository^] =
        Right(new GitFixture.FakeRemoteRepository(origin))
    }
  }

  /** The edge serving `repo`'s clone, for a coding type over it, its runs pushing as
    * `pullRequests` says.
    */
  private def servedEdge(repo: GitFixture.Repo^, pullRequests: PullRequests): ServedEdge^ = {
    val deployment = served(pullRequests)
    val secrets = Secrets
      .of(
        Map("GRIT_DATABASE_URL" -> "jdbc:postgresql://localhost:5432/grit_test"),
        deployment,
        Right("test-machine")
      )
      .fold(r => sys.error(r.toString), identity)
    deployment.hosted.toList match {
      case h :: Nil => LocalEdge.served(h, held(repo), deployment, secrets, Admissions.unbounded)
      case other => sys.error(s"hosted: $other")
    }
  }

  /** A deployment hosting the fixture's repository for a coding type over it under `allowlist`,
    * its runs pushing as `pullRequests` says.
    */
  private def served(
      pullRequests: PullRequests,
      allowlist: Allowlist = SubagentFixtures.coding.allowlist
  ): Deployment = {
    val coding =
      SubagentFixtures.coding.copy(repository = GitFixture.repository, allowlist = allowlist)
    val subagents = SubagentFixtures.ok(
      Subagents.of(
        Vector(
          SubagentFixtures.ok(
            SubagentFixtures.subagent(SubagentFixtures.coder, coding, Integrity.Member)
          )
        )
      )
    )
    val work = RepositoryWork(GitFixture.repository, None, pullRequests = pullRequests)
    Deployments
      .of(subagents = subagents, repositories = Vector(work))
      .fold(r => sys.error(r.message), identity)
  }

  /** [[Kit.serving]] of a deployment hosting `scratch` for a coding type on its one machine, over
    * `env` and a database never reached, and whether this machine's admissions were opened.
    */
  private def servingScratch(env: Map[String, String]): (Either[KitFailure, Unit], Boolean) = {
    val subagents = SubagentFixtures.ok(
      Subagents.of(
        Vector(
          SubagentFixtures.ok(
            SubagentFixtures.subagent(
              SubagentFixtures.coder,
              SubagentFixtures.coding,
              Integrity.Member
            )
          )
        )
      )
    )
    val deployment = Deployments
      .of(
        subagents = subagents,
        repositories = Vector(RepositoryWork(SubagentFixtures.scratch, None))
      )
      .fold(r => sys.error(r.message), identity)
    val admissions = java.nio.file.Files.createTempDirectory("serving").resolve("admissions")
    val all = env ++ Map(
      "GRIT_DATABASE_URL" -> "jdbc:postgresql://127.0.0.1:1/unreached",
      "GRIT_ADMISSIONS" -> admissions.toString,
      "GRIT_COPIES" -> "/copies"
    )
    val secrets =
      Secrets.of(all, deployment, Right("box")).fold(r => sys.error(r.toString), identity)
    (
      Kit.serving(
        deployment,
        secrets,
        all,
        Clock.system(),
        new java.util.concurrent.CountDownLatch(1)
      ),
      java.nio.file.Files.exists(admissions)
    )
  }

  /** `repo`'s source checkout as this machine's clone of it, its copies under its root. */
  private def held(repo: GitFixture.Repo^): HeldClone =
    HeldClone(GitFixture.repository, CloneSource.Existing(repo.source), repo.root)

  /** `edges`' desks, the tools each place was last advertised with kept in `seen`. */
  private final class Advertising(
      edges: InMemoryEdges,
      seen: java.util.concurrent.ConcurrentHashMap[Place, ToolSet]
  ) extends Desks {
    def register(principal: PrincipalId, places: Set[Place]): Either[DeskError, Desk^] =
      edges.register(principal, places) match {
        case Left(e) => Left(e)
        case Right(desk) =>
          Right(new Desk {
            def registration = desk.registration
            def await(within: FiniteDuration): Boolean = desk.await(within)
            def open(): Either[DeskError, Vector[ToolRequest]] = desk.open()
            def claim(request: ToolRequest): Either[DeskError, Boolean] = desk.claim(request)
            def origin(request: ToolRequest): Either[DeskError, Option[Origin]] =
              desk.origin(request)
            def answer(slot: CallSlot, outcome: Outcome): Either[DeskError, Boolean] =
              desk.answer(slot, outcome)
            def orphans(): Either[DeskError, Vector[ToolRequest]] = desk.orphans()
            def advertise(
                place: Place,
                tools: ToolSet,
                instructions: Vector[Fragment]
            ): Either[DeskError, Unit] = {
              val _ = seen.put(place, tools)
              desk.advertise(place, tools, instructions)
            }
          })
      }
  }

  import scala.jdk.CollectionConverters.*

  val tests = Tests {
    test("an edge that refuses to open closes those opened before it, and is the failure") {
      val seen = log()
      val refused = EdgeRefusal.Refused("no")
      val edges = List(new Fake("a", seen), new Fake("b", seen), new Fake("c", seen, Some(refused)))
      val failure =
        Serving.open(edges, { val s = stores; _ => s }, Map.empty, stopped(), _ => ()) match {
          case Left(f) => Some(f)
          case Right(_) => None
        }
      (failure, seen.asScala.toVector) ==> (
        Some(KitFailure.Edge(EdgeName("c"), refused)),
        Vector("open a", "open b", "close b", "close a")
      )
    }

    test(
      "each round asks every edge in order, naming one whose replies could not be read, until stopped; closing closes each once, the last opened first"
    ) {
      val seen = log()
      val warned = log()
      val edges = List(new Fake("a", seen, unreadable = true), new Fake("b", seen))
      Serving.open(edges, { val s = stores; _ => s }, Map.empty, stopped(), _ => ()) match {
        case Left(f) => throw new java.lang.AssertionError(f.message)
        case Right(opened) =>
          val rounds = new java.util.concurrent.atomic.AtomicInteger(2)
          Serving.deliver(
            opened,
            () => rounds.get == 0,
            () => false,
            () => { val _ = rounds.decrementAndGet() },
            w => { val _ = warned.add(w) }
          )
          opened.close()
      }
      (seen.asScala.toVector, warned.asScala.toVector) ==> (
        Vector(
          "open a",
          "open b",
          "deliver a",
          "deliver b",
          "deliver a",
          "deliver b",
          "close b",
          "close a"
        ),
        Vector.fill(2)("a: replies not read: Invalid(gone)")
      )
    }

    test(
      "a look asks every edge once, in order, naming one whose store failed and still asking the next"
    ) {
      val seen = log()
      val warned = log()
      val edges = List(new Fake("a", seen, unattestable = true), new Fake("b", seen))
      Serving.open(edges, { val s = stores; _ => s }, Map.empty, stopped(), _ => ()) match {
        case Left(f) => throw new java.lang.AssertionError(f.message)
        case Right(opened) =>
          opened.attest(w => { val _ = warned.add(w) })
          opened.close()
      }
      (seen.asScala.toVector, warned.asScala.toVector) ==> (
        Vector("open a", "open b", "attest a", "attest b", "close b", "close a"),
        Vector("a: accounts not attested: Invalid(lost)")
      )
    }

    test("delivering asks for a look before each round its look says is due, and only then") {
      val seen = log()
      val edges = List(new Fake("a", seen))
      Serving.open(edges, { val s = stores; _ => s }, Map.empty, stopped(), _ => ()) match {
        case Left(f) => throw new java.lang.AssertionError(f.message)
        case Right(opened) =>
          val rounds = new java.util.concurrent.atomic.AtomicInteger(3)
          Serving.deliver(
            opened,
            () => rounds.get == 0,
            () => rounds.get != 2,
            () => { val _ = rounds.decrementAndGet() },
            _ => ()
          )
          opened.close()
      }
      seen.asScala.toVector ==> Vector(
        "open a",
        "attest a",
        "deliver a",
        "deliver a",
        "attest a",
        "deliver a",
        "close a"
      )
    }

    test("each edge is opened over the stores built for it") {
      val seen = log()
      val built = log()
      val edges = List(new Fake("a", seen), new Fake("b", seen))
      val opened = Serving.open(
        edges,
        { val s = stores; e => { val _ = built.add(EdgeName.value(e.name)); s } },
        Map.empty,
        stopped(),
        _ => ()
      )
      opened.foreach(_.close())
      built.asScala.toVector ==> Vector("a", "b")
    }
    test("a served repository's edge, once closed, stops reading its adverts again") {
      import grit.core.agent.{SubagentFixtures, Subagents}
      import grit.host.git.GitFixture
      GitFixture.inRepository { repo =>
        val coding = SubagentFixtures.coding.copy(repository = GitFixture.repository)
        val subagents = SubagentFixtures.ok(
          Subagents.of(
            Vector(
              SubagentFixtures.ok(
                SubagentFixtures.subagent(
                  SubagentFixtures.coder,
                  coding,
                  grit.core.visibility.Integrity.Member
                )
              )
            )
          )
        )
        val deployment = grit.kit.deployment.Deployments
          .of(
            subagents = subagents,
            repositories = Vector(RepositoryWork(GitFixture.repository, None))
          )
          .fold(r => sys.error(r.message), identity)
        val hosted = deployment.hosted
        val secrets = grit.kit.environment.Secrets
          .of(
            Map("GRIT_DATABASE_URL" -> "jdbc:postgresql://localhost:5432/grit_test"),
            deployment,
            Right("test-machine")
          )
          .fold(r => sys.error(r.toString), identity)
        val name = s"grit-advert ${GitFixture.repository.place.written}"
        def advertising: Boolean =
          scala.jdk.CollectionConverters
            .SetHasAsScala(Thread.getAllStackTraces.keySet)
            .asScala
            .exists(t => t.getName == name && t.isAlive)
        val edge = hosted.toList match {
          case h :: Nil =>
            LocalEdge.served(
              h,
              held(repo),
              deployment,
              secrets,
              Admissions.unbounded,
              every = 10.millis
            )
          case other => sys.error(s"hosted: $other")
        }
        val before = edge.open(stores, Map.empty, Clock.system(), _ => ()) match {
          case Left(r) => sys.error(r.message)
          case Right(opened) =>
            val was = advertising
            opened.close()
            was
        }
        val deadline = System.nanoTime() + 2.seconds.toNanos
        while (advertising && System.nanoTime() < deadline) Thread.sleep(10)
        (before, advertising) ==> (true, false)
      }
    }

    test(
      "a repository held on another machine is served by that machine's edge, not the engine's"
    ) {
      import grit.core.agent.{SubagentFixtures, Subagents}
      import grit.core.either.Got.got
      import grit.core.host.MachineName
      val desktop = got(MachineName.of("desktop"))
      val laptop = got(MachineName.of("laptop"))
      val scratch = SubagentFixtures.scratch
      val subagents = SubagentFixtures.ok(
        Subagents.of(
          Vector(
            SubagentFixtures.ok(
              SubagentFixtures.subagent(
                SubagentFixtures.coder,
                SubagentFixtures.coding,
                grit.core.visibility.Integrity.Member
              )
            )
          )
        )
      )
      val deployment = grit.kit.deployment.Deployments
        .of(
          subagents = subagents,
          repositories = Vector(RepositoryWork(scratch, None)),
          machine = desktop,
          holding = Vector(scratch -> laptop),
          runs = Map(laptop -> 1)
        )
        .fold(r => sys.error(r.message), identity)
      val here = java.nio.file.Files.createTempDirectory("clone")
      val clones = MachineClones
        .of(Vector(HeldClone(scratch, CloneSource.Existing(here), here.resolve("copies"))))
        .fold(sys.error, identity)
      (
        Kit
          .cloned(deployment, clones, desktop, Redaction.of(Map.empty))
          .map(_.map(_._1.work.repository)),
        Kit
          .cloned(deployment, clones, laptop, Redaction.of(Map.empty))
          .map(_.map(_._1.work.repository))
      ) ==> (Right(Vector.empty), Right(Vector(scratch)))
    }

    test(
      "serve whose machine is not the declared engine's, where several are declared, is refused before anything opens"
    ) {
      import grit.core.either.Got.got
      val desktop = got(MachineName.of("desktop"))
      val laptop = got(MachineName.of("laptop"))
      val scratch = SubagentFixtures.scratch
      val subagents = SubagentFixtures.ok(
        Subagents.of(
          Vector(
            SubagentFixtures.ok(
              SubagentFixtures.subagent(
                SubagentFixtures.coder,
                SubagentFixtures.coding,
                Integrity.Member
              )
            )
          )
        )
      )
      val deployment = Deployments
        .of(
          subagents = subagents,
          repositories = Vector(RepositoryWork(scratch, None)),
          machine = desktop,
          holding = Vector(scratch -> laptop),
          runs = Map(laptop -> 1)
        )
        .fold(r => sys.error(r.message), identity)
      val admissions = java.nio.file.Files.createTempDirectory("serving").resolve("admissions")
      val env = Map(
        "GRIT_DATABASE_URL" -> "jdbc:postgresql://127.0.0.1:1/unreached",
        "GRIT_ADMISSIONS" -> admissions.toString
      )
      val secrets =
        Secrets.of(env, deployment, Right("laptop")).fold(r => sys.error(r.toString), identity)
      (
        Kit.serving(
          deployment,
          secrets,
          env,
          Clock.system(),
          new java.util.concurrent.CountDownLatch(1)
        ),
        java.nio.file.Files.exists(admissions)
      ) ==> (Left(KitFailure.NotEngineMachine(laptop, desktop)), false)
    }

    test("serve hosting a repository its clones lack is refused, naming both") {
      val (refused, opened) = servingScratch(Map.empty)
      (refused, refused.left.map(_.message), opened) ==> (
        Left(KitFailure.Uncloned(SubagentFixtures.scratch, MachineName.Local)),
        Left(
          "the deployment hosts scratch on this machine, local, and it holds no clone of it: " +
            "declare one in GRIT_REPOSITORIES or GRIT_OWNED"
        ),
        false
      )
    }

    test("an owned clone that cannot be made refuses serve, naming it") {
      val clones = java.nio.file.Files.createTempDirectory("serving-clones")
      val (refused, opened) = servingScratch(
        Map("GRIT_OWNED" -> "scratch=/nowhere/origin.git", "GRIT_CLONES" -> clones.toString)
      )
      (
        refused.left.map {
          case KitFailure.CloneUnready(repository, why) =>
            (
              repository,
              why.startsWith(
                s"`git clone --quiet -- /nowhere/origin.git ${clones.resolve("scratch")}` exited"
              ),
              why.endsWith("The origin must fetch with the key named, or with none.")
            )
          case other => other
        },
        opened
      ) ==> (Left((SubagentFixtures.scratch, true, true)), false)
    }

    test("an Existing clone that is no directory refuses serve, naming it") {
      val (refused, opened) = servingScratch(Map("GRIT_REPOSITORIES" -> "scratch=/nowhere/scratch"))
      (refused, refused.left.map(_.message), opened) ==> (
        Left(
          KitFailure.CloneUnready(
            SubagentFixtures.scratch,
            "its clone at /nowhere/scratch is no directory"
          )
        ),
        Left("scratch: its clone at /nowhere/scratch is no directory"),
        false
      )
    }
    test("serve opens a machine listener that LocalListening names") {
      val dir = java.nio.file.Files.createTempDirectory("serving").resolve("admissions")
      val env = Map(
        "GRIT_DATABASE_URL" -> "jdbc:postgresql://localhost:5432/grit_test",
        "GRIT_ADMISSIONS" -> dir.toString
      )
      val secrets = grit.kit.environment.Secrets
        .of(env, grit.kit.deployment.Deployments.accepted(), Right("test-machine"))
        .fold(r => sys.error(r.toString), identity)
      val answered = Launch.serving(
        secrets,
        MachineName.Local,
        env,
        Clock.system(),
        org.slf4j.LoggerFactory.getLogger("grit.serve")
      ) { _ =>
        // Read as an outside build reads them: the token, then each listening entry's address.
        val token = java.nio.file.Files.readString(dir.resolve("token"))
        val listening = dir.resolve("listening")
        val addresses =
          if (!java.nio.file.Files.isDirectory(listening)) Vector.empty
          else
            java.nio.file.Files
              .list(listening)
              .iterator
              .asScala
              .toVector
              .map(p => java.nio.file.Files.readString(p).trim)
        Right(addresses.map { address =>
          val (host, port) = address.splitAt(address.lastIndexOf(':'))
          val socket = new java.net.Socket(host, port.drop(1).toInt)
          try {
            socket.setSoTimeout(3000)
            socket.getOutputStream.write(
              (s"GET /command/machine_capacity HTTP/1.1\r\nHost: $host\r\n" +
                s"Authorization: Bearer $token\r\nConnection: close\r\n\r\n").getBytes("ISO-8859-1")
            )
            val text = new String(socket.getInputStream.readAllBytes(), "UTF-8")
            (text.takeWhile(_ != '\r'), text.contains("\r\n\r\nTotal "))
          } finally socket.close()
        })
      }
      (
        answered,
        java.nio.file.Files.isExecutable(dir.resolve("grit"))
      ) ==> (Right(Vector(("HTTP/1.1 200 OK", true))), true)
    }

    test(
      "a served clone whose every run pushes offers offer_pull_request at its place; one whose grit work alone pushes does not"
    ) {
      GitFixture.inRepository { repo =>
        def offered(pullRequests: PullRequests): Option[Boolean] = {
          val seen = new java.util.concurrent.ConcurrentHashMap[Place, ToolSet]()
          servedEdge(repo, pullRequests).open(
            advertisingTo(Some(seen)),
            Map(TokenVar -> "t0ken"),
            Clock.system(),
            _ => ()
          ) match {
            case Left(r) => sys.error(r.message)
            case Right(opened) =>
              opened.close()
              Option(seen.get(GitFixture.repository.place))
                .map(_.named(Versioning.Name).isDefined)
          }
        }
        (
          offered(PullRequests.FromEveryRun(remoteOf(repo))),
          offered(PullRequests.FromWorkCommand(remoteOf(repo)))
        ) ==> (Some(true), Some(false))
      }
    }

    test(
      "a coding child at a repository whose every run pushes reads its pull request at member where the repository is capped at member; one whose grit work alone pushes is offered no offer_pull_request"
    ) {
      GitFixture.inRepository { repo =>
        val capped = Visibility
          .of(
            Compartments.Shipped,
            RoomLabels.Public,
            Vector.empty,
            Vector.empty,
            caps = Vector(Cap(GitFixture.repository.place, Integrity.Member))
          )
          .fold(e => sys.error(e.toString), identity)
        val answer = Outcome.Done(
          "The branch is pushed; its pull request is open at https://github.com/acme/app/pull/7."
        )
        // What a child's turn believes the answer of its offer_pull_request at, as the engine
        // describes the tool to it.
        def believed(pullRequests: PullRequests): Option[Integrity] =
          Launch
            .spawnable(served(pullRequests), hosts = true)(SubagentFixtures.coder)
            .flatMap(_.hosted.find(_.name == Versioning.Name))
            .map(t =>
              capped.believedAt(
                GitFixture.repository.place,
                t.output.at(Integrity.Authority, answer)
              )
            )
        (
          believed(PullRequests.FromEveryRun(remoteOf(repo))),
          believed(PullRequests.FromWorkCommand(remoteOf(repo)))
        ) ==> (Some(Integrity.Member), None)
      }
    }

    test(
      "a coding child, as a job's run is, believes a run under its type's outside rule untrusted, and one under no outside rule member"
    ) {
      GitFixture.inRepository { _ =>
        def rule(words: String*) = Allowlist.Rule.Exactly(
          Argv.of(words.head, words.tail*).fold(e => sys.error(e), identity)
        )
        val (status, probe) = (rule("git", "status"), rule("rates", "probe"))
        val list = Allowlist
          .of(Vector(status, probe), 1.minute, outside = Vector(probe))
          .fold(e => sys.error(e), identity)
        val box = grit.core.tool.Toolbox
          .of(
            Launch
              .spawnable(served(PullRequests.Off, list), hosts = true)(
                SubagentFixtures.coder
              )
              .fold(Vector.empty)(_.hosted)*
          )
          .fold(d => sys.error(d.toString), identity)
        def believed(program: String, arg: String): Option[grit.core.tool.Believed] =
          box
            .bind(
              grit.core.flow.TestTainted.authority(
                grit.core.message.AssistantBlock.ToolCall(
                  grit.core.id.ToolCallId("c1"),
                  "run",
                  ujson.Obj("program" -> program, "args" -> ujson.Arr(arg))
                )
              ),
              grit.core.tool.Repairs.All
            )
            .toOption
            .collect { case h: grit.core.tool.Bound.Hosted => h.output }
        (believed("rates", "probe"), believed("git", "status")) ==> (
          Some(grit.core.tool.Believed.At(Integrity.Untrusted)),
          Some(grit.core.tool.Believed.At(Integrity.Member))
        )
      }
    }

    test(
      "a served clone whose every run pushes is refused at open while its remote's token is unset, naming it"
    ) {
      GitFixture.inRepository { repo =>
        servedEdge(repo, PullRequests.FromEveryRun(remoteOf(repo)))
          .open(stores, Map.empty, Clock.system(), _ => ()) match {
          case Left(refused) => Some(refused)
          case Right(opened) =>
            opened.close()
            None
        }
      } ==> Some(
        EdgeRefusal.Failed(
          "the clone of grit: its served runs push to acme/app, and its token, " +
            "GRIT_REMOTE_REPOSITORY_TOKEN is not set"
        )
      )
    }
  }
}
