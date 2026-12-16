package grit.app.main

import grit.core.clock.Clock
import grit.core.edge.{EdgeRefusal, EdgeStores, ServedEdge, Variable}
import grit.core.id.EdgeName
import grit.core.identity.{Account, Domain}
import grit.core.place.{Namespace, Place, Reaches, Service, WorksIn}
import grit.core.spend.DailyCap
import grit.core.visibility.{Accounted, Group, Integrity, Itemised, Label, Party, Provenance, Room}
import grit.kit.deployment.Offered
import grit.knowledge.plugin.TopicDocuments
import grit.mcp.analytics.{PropertyId, PropertyName}
import grit.mcp.client.{Credential, KeyFiles}
import grit.mcp.wire.McpCalled
import grit.slack.edge.{Backfill, ReplyNote, SlackAccounts, SlackCommand, SlackEdge}
import grit.slack.event.{TeamId, UserId}

import utest.*

/** What the reference deployment reads for `grit serve` and `grit backfill`, before it
  * touches the database or Slack.
  */
object ServeChoiceTests extends TestSuite {

  private val Grit: SlackCommand =
    SlackCommand.of("/grit").fold(e => throw new java.lang.AssertionError(e), identity)

  /** An edge that is never opened here. */
  private object Quiet extends ServedEdge {
    def name: EdgeName = EdgeName("slack")
    def needs: Vector[Variable] = Vector.empty
    def asks: ServedEdge.Asks = ServedEdge.Asks.Unanswered
    def open(
        stores: EdgeStores^,
        env: Map[String, String],
        clock: Clock^,
        log: String => Unit
    ): Either[EdgeRefusal, ServedEdge.Open^{stores, clock, log, caps.any}] =
      Left(EdgeRefusal.Refused("never opened here"))
  }

  /** What the deployment `env` makes declares of `service` and the place `inside` it: whether
    * that place is invited, the service's room label, the integrity its output is believed at,
    * and its clearance.
    */
  private def declaredOf(service: String, inside: String)(env: Map[String, String]) = {
    val at = Service.of(service).fold(sys.error, identity)
    val within = Place.read(inside).fold(sys.error, identity)
    Deploying
      .deployment(env, Offered.Read, Vector(Quiet), Vector.empty, java.time.ZoneOffset.UTC)
      .map { d =>
        val v = d.visibility
        (
          v.invites(within),
          Label.written(v.rooms.label(Room(at.place, None)).label),
          Integrity.written(v.outputOf(at)),
          Label.written(v.clearances.of(Party.Service(at)))
        )
      }
  }

  val tests = Tests {
    test(
      "serving an edge caps a day at $1.00 when GRIT_DAILY_USD is unset; the chat does not"
    ) {
      def of(edges: Vector[ServedEdge]) =
        Deploying
          .deployment(Map.empty, Offered.Read, edges, Vector.empty, java.time.ZoneOffset.UTC)
          .map(_.budget.cap)
      (of(Vector(Quiet)), of(Vector.empty)) ==> (
        Right(DailyCap.of("1.00").toOption),
        Right(None)
      )
    }

    test(
      "serve declares the knowledge plugin's sync when GRIT_PLUGINS names it with GitHub's repository, and refuses to start, naming the variable, without it"
    ) {
      val github = Map(
        "GRIT_PLUGINS" -> "knowledge",
        "GITHUB_MCP_TOKEN" -> "token",
        "GRIT_GITHUB_OWNER" -> "octocat",
        "GRIT_GITHUB_REPO" -> "Hello-World",
        "GRIT_GITHUB_REF" -> "main"
      )
      def declared(env: Map[String, String]) =
        Deploying
          .deployment(env, Offered.Read, Vector(Quiet), Vector.empty, java.time.ZoneOffset.UTC)
          .map(_.declared.map((_, d) => grit.core.id.ScheduleKey.value(d.key)))
      (declared(github), declared(github - "GRIT_GITHUB_OWNER")) ==> (
        Right(Vector("github-daily")),
        Left(
          "GRIT_PLUGINS: knowledge reads the repository GRIT_GITHUB_OWNER names, and it is unset or blank"
        )
      )
    }

    test("the domains GRIT_CLAIMED_DOMAINS lists are the deployment's own; unset, it claims none") {
      def claimed(env: Map[String, String]) =
        Deploying
          .deployment(env, Offered.Read, Vector(Quiet), Vector.empty, java.time.ZoneOffset.UTC)
          .map(_.identities.domains.map(Domain.value))
      (claimed(Map("GRIT_CLAIMED_DOMAINS" -> "example.com,other.org")), claimed(Map.empty)) ==>
        (Right(Set("example.com", "other.org")), Right(Set()))
    }

    test(
      "serving Slack installed in a team trusts the Slack attester for that team's accounts; with no team, nothing is trusted"
    ) {
      def trusted(slackIn: Option[TeamId]) =
        Deploying
          .deployment(
            Map.empty,
            Offered.Read,
            Vector(
              SlackEdge.serving(
                Grit,
                Backfill.Default,
                ReplyNote.Off,
                grit.slack.edge.Conversations.PerThread
              )
            ),
            Vector.empty,
            java.time.ZoneOffset.UTC,
            slackIn
          )
          .map(_.identities.realmsOf(SlackAccounts.Attester))
      (trusted(Some(TeamId("T0FAKE"))), trusted(None)) ==>
        (SlackAccounts.realm(TeamId("T0FAKE")).map(Set(_)), Right(Set.empty))
    }

    test(
      "Slack's posting service's results are believed at member and GitHub's at untrusted, with admins named or not"
    ) {
      val github = Service.of("github").fold(sys.error, identity)
      def outputs(env: Map[String, String], slackIn: Option[TeamId]) =
        Deploying
          .deployment(
            env,
            Offered.Read,
            Vector(
              SlackEdge.serving(
                Grit,
                Backfill.Default,
                ReplyNote.Off,
                grit.slack.edge.Conversations.PerThread
              )
            ),
            Vector.empty,
            java.time.ZoneOffset.UTC,
            slackIn
          )
          .map(d =>
            Vector(SlackEdge.PostsAt, github)
              .map(s => (s.name, Integrity.written(d.visibility.outputOf(s))))
          )
      val declared = Right(Vector(("slack", "member"), ("github", "untrusted")))
      (
        outputs(Map("GRIT_ADMINS" -> "U012AB34"), Some(TeamId("T0FAKE"))),
        outputs(Map.empty, None)
      ) ==> (declared, declared)
    }

    test(
      "GRIT_ADMINS names Slack users by id, comma-separated, none when unset; refused naming the variable at one that is not a user's id"
    ) {
      (
        Clearances.admins(Map("GRIT_ADMINS" -> " U012AB34, W056CD78 ")),
        Clearances.admins(Map.empty),
        Clearances.admins(Map("GRIT_ADMINS" -> "U012AB34, @nick")),
        Clearances.admins(Map("GRIT_ADMINS" -> "C012AB34"))
      ) ==> (
        Right(Vector(UserId("U012AB34"), UserId("W056CD78"))),
        Right(Vector.empty),
        Left(
          "GRIT_ADMINS: @nick is not a Slack user's id (U… or W…, as their profile's Copy member ID gives it)"
        ),
        Left(
          "GRIT_ADMINS: C012AB34 is not a Slack user's id (U… or W…, as their profile's Copy member ID gives it)"
        )
      )
    }

    test(
      "serving Slack, GRIT_ADMINS declares the administrators group of the team's accounts; unset, or with no Slack, there are none"
    ) {
      def declared(env: Map[String, String], slackIn: Option[TeamId]) =
        Deploying
          .deployment(
            env,
            Offered.Read,
            Vector(
              SlackEdge.serving(
                Grit,
                Backfill.Default,
                ReplyNote.Off,
                grit.slack.edge.Conversations.PerThread
              )
            ),
            Vector.empty,
            java.time.ZoneOffset.UTC,
            slackIn
          )
          .map(d => (d.visibility.administrators, d.visibility.groups))
      val admins = Map("GRIT_ADMINS" -> "U012AB34")
      (
        declared(admins, Some(TeamId("T0FAKE"))),
        declared(Map.empty, Some(TeamId("T0FAKE"))),
        declared(admins, None)
      ) ==> (
        Right(
          (
            Some(Clearances.Administrators),
            Vector(
              Group(
                Clearances.Administrators,
                Set[Account](
                  SlackAccounts
                    .account(TeamId("T0FAKE"), UserId("U012AB34"))
                    .fold(e => throw new java.lang.AssertionError(e), identity)
                )
              )
            )
          )
        ),
        Right((None, Vector.empty)),
        Right((None, Vector.empty))
      )
    }

    test(
      "with no administrators named, serve says no one can lower a label, label a public channel or set a baseline"
    ) {
      (
        Clearances.unadministered(Vector.empty),
        Clearances.unadministered(Vector(UserId("U012AB34")))
      ) ==> (
        Some(
          "GRIT_ADMINS is unset: no one can lower a room's label, label a public channel or set a room's baseline"
        ),
        None
      )
    }

    test(
      "the slash command answered is GRIT_SLACK_COMMAND, /grit when unset, refused naming the variable when Slack would not take it"
    ) {
      (
        ServedEdges.slackCommand(Map.empty).map(_.name),
        ServedEdges.slackCommand(Map("GRIT_SLACK_COMMAND" -> " /acme ")).map(_.name),
        ServedEdges.slackCommand(Map("GRIT_SLACK_COMMAND" -> "acme"))
      ) ==> (
        Right("/grit"),
        Right("/acme"),
        Left("GRIT_SLACK_COMMAND: acme: a slash command is / then 1 to 32 of a-z, 0-9, - and _")
      )
    }

    test(
      "the reply note is GRIT_SLACK_REPLY_NOTE, strength when unset, each word its note, any other refused naming the words"
    ) {
      Vector(None, Some("off"), Some(" strength-cost "), Some("cost"))
        .map(v =>
          ServedEdges.replyNote(v.fold(Map.empty)(w => Map("GRIT_SLACK_REPLY_NOTE" -> w)))
        ) ==>
        Vector(
          Right(ReplyNote.Strength),
          Right(ReplyNote.Off),
          Right(ReplyNote.StrengthAndCost),
          Left("GRIT_SLACK_REPLY_NOTE is one of off, strength, strength-cost, not 'cost'")
        )
    }

    test(
      "Slack's conversations are GRIT_SLACK_CONVERSATIONS, threads when unset, each word its own, any other refused naming the words"
    ) {
      Vector(None, Some("threads"), Some(" rooms "), Some("room"))
        .map(v =>
          ServedEdges.slackConversations(
            v.fold(Map.empty)(w => Map("GRIT_SLACK_CONVERSATIONS" -> w))
          )
        ) ==>
        Vector(
          Right(grit.slack.edge.Conversations.PerThread),
          Right(grit.slack.edge.Conversations.PerThread),
          Right(grit.slack.edge.Conversations.PerRoom),
          Left("GRIT_SLACK_CONVERSATIONS is one of threads, rooms, not 'room'")
        )
    }

    test(
      "backfill topics reads --days, --per-run and --yes in any order, PerRun topics a run when --per-run is absent"
    ) {
      (
        Backfills.backfillTopics(Vector("--yes", "--days", "3")),
        Backfills.backfillTopics(Vector("--days", "90", "--per-run", "4"))
      ) ==> (
        Right(Backfills.BackfillTopics(3, TopicDocuments.PerRun, yes = true)),
        Right(Backfills.BackfillTopics(90, 4, yes = false))
      )
    }

    test(
      "backfill topics refuses days missing or outside 1 to 90, a per-run under 1, and anything else, by name"
    ) {
      (
        Backfills.backfillTopics(Vector()),
        Backfills.backfillTopics(Vector("--days", "91")),
        Backfills.backfillTopics(Vector("--days", "2", "--per-run", "0")),
        Backfills.backfillTopics(Vector("--days", "2", "--what"))
      ) ==> (
        Left("--days is required: a whole number of days from 1 to 90"),
        Left("--days is a whole number of days from 1 to 90, not '91'"),
        Left("--per-run is a whole number of topics above zero, not '0'"),
        Left("backfill topics takes --days, --per-run and --yes, not '--what'")
      )
    }

    test(
      "github's caps hold the member repositories at member, and the rest of GitHub at untrusted; a repository not owner/name is refused naming the variable"
    ) {
      def capped(env: Map[String, String]) =
        Deploying
          .deployment(env, Offered.Read, Vector.empty, Vector.empty, java.time.ZoneOffset.UTC)
          .map(d =>
            Vector(
              "service:github/octo/widgets",
              "service:github/octo/gadgets",
              "service:github/octo/other",
              "service:github"
            ).map(p => Place.read(p).toOption.flatMap(d.visibility.capOf).map(Integrity.written))
          )
      (
        capped(Map("GRIT_GITHUB_MEMBER_REPOS" -> " Octo/Widgets , octo/gadgets ,")),
        capped(Map.empty),
        capped(Map("GRIT_GITHUB_MEMBER_REPOS" -> "widgets"))
      ) ==> (
        Right(Vector(Some("member"), Some("member"), Some("untrusted"), Some("untrusted"))),
        Right(Vector.fill(4)(Some("untrusted"))),
        Left("GRIT_GITHUB_MEMBER_REPOS: a repository is {owner}/{name}, not 'widgets'")
      )
    }

    test("the GitHub server reads its answers' items by their authors") {
      val issue = ujson.Obj(
        "issue" -> ujson.Obj(
          "author_association" -> "MEMBER",
          "html_url" -> "https://github.com/octo/widgets/issues/1"
        )
      )
      val result =
        ujson.Obj("content" -> ujson.Arr(ujson.Obj("type" -> "text", "text" -> ujson.write(issue))))
      val called = McpCalled("issue_read", ujson.Obj("method" -> "get"), result)
      ServedEdges
        .githubServer(Map("GITHUB_MCP_TOKEN" -> "never-read"))
        .map(_.accounts.items(called)) ==> Right(
        Itemised.Whole(
          Accounted.of(
            Vector(
              Provenance(
                Place.read("service:github/octo/widgets").fold(sys.error, identity),
                Integrity.Member
              )
            )
          )
        )
      )
    }

    test("with GITHUB_MCP_TOKEN unset, serve serves no GitHub edge") {
      ServedEdges.github(Map("GRIT_GITHUB_TOOLS" -> "get_me")) ==> Right(None)
    }

    test(
      "with it set, serve serves GitHub's read-only MCP endpoint, offering the ten tools, and Slack's conversations work there"
    ) {
      val env = Map("GITHUB_MCP_TOKEN" -> "never-read")
      (
        ServedEdges
          .githubServer(env)
          .map(s => (s.name, s.transport.endpoint.toString, s.transport.credential, s.allow)),
        ServedEdges
          .github(env)
          .map(
            _.map(g =>
              (
                EdgeName.value(g.edge.name),
                g.edge.needs,
                g.worksIn.within.written,
                g.worksIn.service.place.written
              )
            )
          )
      ) ==> (
        Right(
          (
            "github",
            "https://api.githubcopilot.com/mcp/readonly",
            Credential.static(Variable("GITHUB_MCP_TOKEN")),
            Set(
              "get_file_contents",
              "list_commits",
              "get_commit",
              "search_code",
              "issue_read",
              "list_issues",
              "search_issues",
              "pull_request_read",
              "list_pull_requests",
              "search_pull_requests"
            )
          )
        ),
        Right(Some(("github", Vector(Variable("GITHUB_MCP_TOKEN")), "slack:", "service:github")))
      )
    }

    test(
      "GRIT_GITHUB_MCP_URL and GRIT_GITHUB_TOOLS replace the defaults; a URL MCP refuses, or a list naming no tool, is refused naming its variable"
    ) {
      val env = Map("GITHUB_MCP_TOKEN" -> "never-read")
      def server(more: (String, String)*) =
        ServedEdges.githubServer(env ++ more).map(s => (s.transport.endpoint.toString, s.allow))
      (
        server(
          "GRIT_GITHUB_MCP_URL" -> "http://127.0.0.1:8082/mcp",
          "GRIT_GITHUB_TOOLS" -> " get_me, issue_read "
        ),
        server("GRIT_GITHUB_MCP_URL" -> "http://example.com/mcp"),
        server("GRIT_GITHUB_TOOLS" -> " , ")
      ) ==> (
        Right(("http://127.0.0.1:8082/mcp", Set("get_me", "issue_read"))),
        Left(
          "GRIT_GITHUB_MCP_URL: github's endpoint must be https (http only on a loopback host): 'http://example.com/mcp'"
        ),
        Left("GRIT_GITHUB_TOOLS names no tool")
      )
    }

    test(
      "with GRIT_DRIVE_SA_KEY set, serve serves Drive at service:drive, reached from Slack's conversations, and its folders named by their links; an unclaimed domain, or a writer that is no address, is refused naming its variable; unset, no Drive edge"
    ) {
      val env = DriveEnv
      (
        ServedEdges
          .drive(env, KeyFiles.Local)
          .map(
            _.map(d =>
              (
                EdgeName.value(d.beside.edge.name),
                d.beside.edge.needs,
                d.beside.reaches.within.written,
                d.beside.reaches.service.place.written,
                d.names
                  .place("https://drive.google.com/drive/folders/0AbCdEfGhIjKlUk9PVA")
                  .map(_.written)
              )
            )
          ),
        ServedEdges
          .drive(env + ("GRIT_DRIVE_DOMAIN" -> "elsewhere.com"), KeyFiles.Local)
          .map(_ => ()),
        ServedEdges
          .drive(
            env + ("GRIT_DRIVE_WRITERS" -> "bot@vendor.example, not-an-address"),
            KeyFiles.Local
          )
          .map(_ => ()),
        ServedEdges.drive(env - "GRIT_DRIVE_SA_KEY", KeyFiles.Local)
      ) ==> (
        Right(
          Some(
            (
              "drive",
              Vector(Variable("GRIT_DRIVE_SA_KEY")),
              "slack:",
              "service:drive",
              Some("service:drive/0AbCdEfGhIjKlUk9PVA")
            )
          )
        ),
        Left("GRIT_DRIVE_DOMAIN: Drive's domain elsewhere.com is not one the deployment claims"),
        Left(
          "GRIT_DRIVE_WRITERS: an email address is one @ with something on either side: not-an-address"
        ),
        Right(None)
      )
    }

    test(
      "serving GitHub, Drive and Search Console, a Slack conversation works in GitHub and its addressed turns reach Drive and Search Console beside it"
    ) {
      val conversation = Place.under(Namespace.Slack, Vector("T0123", "C0456"))
      val served = for {
        github <- ServedEdges.github(Map("GITHUB_MCP_TOKEN" -> "never-read"))
        drive <- ServedEdges.drive(DriveEnv, KeyFiles.Local)
        console <- ServedEdges.console(ConsoleEnv, KeyFiles.Local)
      } yield {
        val (worksIn, reaches) = ServedEdges.links(github, drive.map(_.beside).toVector ++ console)
        (
          WorksIn.of(worksIn, conversation).map(_.place.written),
          Reaches.of(reaches, conversation).map(_.place.written)
        )
      }
      served ==> Right(
        (Some("service:github"), Vector("service:drive", "service:search_console"))
      )
    }

    test(
      "GRIT_CONSOLE_SITE is served as Search Console at service:search_console, reached from Slack, when its key opens; otherwise refused naming the variable at fault"
    ) {
      def served(env: Map[String, String]) =
        ServedEdges
          .console(env, KeyFiles.Local)
          .map(
            _.map(c =>
              (
                EdgeName.value(c.edge.name),
                c.edge.needs,
                c.reaches.within.written,
                c.reaches.service.place.written
              )
            )
          )
      val notServiceAccount = java.nio.file.Files.createTempFile("grit-user-key-", ".json")
      notServiceAccount.toFile.deleteOnExit()
      val _ = java.nio.file.Files.writeString(notServiceAccount, """{"type":"authorized_user"}""")
      (
        served(ConsoleEnv),
        served(ConsoleEnv - "GRIT_DRIVE_SA_KEY"),
        served(ConsoleEnv + ("GRIT_CONSOLE_SITE" -> "example.com")),
        served(ConsoleEnv + ("GRIT_DRIVE_SA_KEY" -> "/nonexistent/grit-key.json")),
        served(ConsoleEnv + ("GRIT_DRIVE_SA_KEY" -> notServiceAccount.toString)),
        served(ConsoleEnv - "GRIT_CONSOLE_SITE")
      ) ==> (
        Right(
          Some(
            (
              "search_console",
              Vector(Variable("GRIT_DRIVE_SA_KEY")),
              "slack:",
              "service:search_console"
            )
          )
        ),
        Left(
          "GRIT_CONSOLE_SITE is set, but GRIT_DRIVE_SA_KEY, whose service account reads it, is unset"
        ),
        Left(
          "GRIT_CONSOLE_SITE: example.com is neither sc-domain: and a host nor an http(s) URL ending in /"
        ),
        Left("GRIT_DRIVE_SA_KEY: no file is at its path"),
        Left("GRIT_DRIVE_SA_KEY: its JSON names no client_email"),
        Right(None)
      )
    }

    test(
      "GRIT_ANALYTICS_PROPERTIES declares each comma-separated name=id:holds, split at its first = and first :, as a web property; refused naming the variable at an item that is not one"
    ) {
      def declared(listed: String) =
        ServedEdges
          .analyticsProperties(Map("GRIT_ANALYTICS_PROPERTIES" -> listed))
          .map(_.all.map(p => (PropertyName.value(p.name), PropertyId.value(p.id), p.holds)))
      (
        declared(AnalyticsEnv.getOrElse("GRIT_ANALYTICS_PROPERTIES", "")),
        declared("shop=123456789:visits, docs"),
        declared("Shop=123456789:visits"),
        declared("shop=G-123:visits"),
        declared("shop=123456789: "),
        declared("shop=1:visits,shop=2:orders"),
        declared(" , ")
      ) ==> (
        Right(
          Vector(
            ("shop", "123456789", "the shop's visits"),
            ("docs", "987654321", "the docs site by page=path:query")
          )
        ),
        Left("GRIT_ANALYTICS_PROPERTIES: \"docs\" is not name=id:what the property holds"),
        Left(
          "GRIT_ANALYTICS_PROPERTIES: A property's name is 1 to 40 lower-case letters, digits or dashes; \"Shop\" is not."
        ),
        Left(
          "GRIT_ANALYTICS_PROPERTIES: A property's id is its digits, as Google Analytics shows it; \"G-123\" is not."
        ),
        Left("GRIT_ANALYTICS_PROPERTIES: shop says nothing of what the property holds"),
        Left(
          "GRIT_ANALYTICS_PROPERTIES: Two properties are named shop; each needs a name of its own."
        ),
        Left("GRIT_ANALYTICS_PROPERTIES: No property is declared.")
      )
    }

    test(
      "GRIT_ANALYTICS_PROPERTIES is served as Analytics at service:analytics, reached from Slack, when its key opens; otherwise refused naming the variable at fault"
    ) {
      def served(env: Map[String, String]) =
        ServedEdges
          .analytics(env, KeyFiles.Local)
          .map(
            _.map(a =>
              (
                EdgeName.value(a.edge.name),
                a.edge.needs,
                a.reaches.within.written,
                a.reaches.service.place.written
              )
            )
          )
      (
        served(AnalyticsEnv),
        served(AnalyticsEnv - "GRIT_DRIVE_SA_KEY"),
        served(AnalyticsEnv + ("GRIT_ANALYTICS_PROPERTIES" -> "shop")),
        served(AnalyticsEnv + ("GRIT_DRIVE_SA_KEY" -> "/nonexistent/grit-key.json")),
        served(AnalyticsEnv - "GRIT_ANALYTICS_PROPERTIES")
      ) ==> (
        Right(
          Some(("analytics", Vector(Variable("GRIT_DRIVE_SA_KEY")), "slack:", "service:analytics"))
        ),
        Left(
          "GRIT_ANALYTICS_PROPERTIES is set, but GRIT_DRIVE_SA_KEY, whose service account reads them, is unset"
        ),
        Left("GRIT_ANALYTICS_PROPERTIES: \"shop\" is not name=id:what the property holds"),
        Left("GRIT_DRIVE_SA_KEY: no file is at its path"),
        Right(None)
      )
    }

    test(
      "with GRIT_ANALYTICS_PROPERTIES set, the deployment declares service:analytics an internal service read at member; unset, nothing of it"
    ) {
      val declared = declaredOf("analytics", "service:analytics/property")
      (declared(AnalyticsEnv), declared(Map.empty)) ==> (
        // The shipped compartments' top: every level, and what no one has labelled yet.
        Right((true, "internal", "member", "restricted+unmapped")),
        Right((false, "public", "untrusted", "public"))
      )
    }

    test(
      "with GRIT_CONSOLE_SITE set, the deployment declares service:search_console an internal service read at member; unset, nothing of it"
    ) {
      val declared = declaredOf("search_console", "service:search_console/property")
      (declared(ConsoleEnv), declared(Map.empty)) ==> (
        // The shipped compartments' top: every level, and what no one has labelled yet.
        Right((true, "internal", "member", "restricted+unmapped")),
        Right((false, "public", "untrusted", "public"))
      )
    }

    test(
      "with GRIT_DRIVE_SA_KEY set, the deployment declares service:drive an internal service read at member; unset, nothing of it"
    ) {
      val declared = declaredOf("drive", "service:drive/folder")
      (declared(DriveEnv), declared(Map.empty)) ==> (
        // The shipped compartments' top: every level, and what no one has labelled yet.
        Right((true, "internal", "member", "restricted+unmapped")),
        Right((false, "public", "untrusted", "public"))
      )
    }
  }

  /** The path of a service account's key file, as Google issues one, for a fresh RSA key pair:
    * a temporary file, deleted when the JVM exits.
    */
  private lazy val DriveKey: String = {
    val generator = java.security.KeyPairGenerator.getInstance("RSA")
    generator.initialize(2048)
    val pem = java.util.Base64
      .getMimeEncoder(64, "\n".getBytes(java.nio.charset.StandardCharsets.UTF_8))
      .encodeToString(generator.generateKeyPair().getPrivate.getEncoded)
    val file = java.nio.file.Files.createTempFile("grit-drive-key-", ".json")
    file.toFile.deleteOnExit()
    val _ = java.nio.file.Files.writeString(
      file,
      ujson.write(
        ujson.Obj(
          "type" -> "service_account",
          "client_email" -> "grit-drive@project.iam.example",
          "private_key" -> s"-----BEGIN PRIVATE KEY-----\n$pem\n-----END PRIVATE KEY-----\n",
          "token_uri" -> "https://oauth2.example/token"
        )
      )
    )
    file.toAbsolutePath.toString
  }

  /** Drive declared: its key, a claimed domain, and one writer that is no person. */
  private lazy val DriveEnv: Map[String, String] = Map(
    "GRIT_DRIVE_SA_KEY" -> DriveKey,
    "GRIT_CLAIMED_DOMAINS" -> "example.com",
    "GRIT_DRIVE_DOMAIN" -> "example.com",
    "GRIT_DRIVE_WRITERS" -> "bot@vendor.example"
  )

  /** Search Console declared: a property, read with Drive's key. */
  private lazy val ConsoleEnv: Map[String, String] = Map(
    "GRIT_DRIVE_SA_KEY" -> DriveKey,
    "GRIT_CONSOLE_SITE" -> "sc-domain:example.com"
  )

  /** Analytics declared: two properties, read with Drive's key. */
  private lazy val AnalyticsEnv: Map[String, String] = Map(
    "GRIT_DRIVE_SA_KEY" -> DriveKey,
    "GRIT_ANALYTICS_PROPERTIES" ->
      "shop=123456789:the shop's visits, docs = 987654321 : the docs site by page=path:query"
  )
}
