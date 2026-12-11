package grit.commands.edge

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

import grit.commands.caller.{Caller, Callers}
import grit.commands.declare.OwnCommand
import grit.commands.routes.RouteFixtures.*
import grit.core.clock.SetClock
import grit.core.edge.Adapter
import grit.core.edge.{EdgeContracts, EdgeRefusal, PluginCommands, ScriptedCommands, Variable}
import grit.core.either.Got.got
import grit.core.id.{AttesterName, EdgeName, Harness}
import grit.core.identity.{Account, Realm, Standing, TestAccounts, Vouched}
import grit.core.plugin.CommandOutcome
import grit.core.provider.ToolSchema
import grit.core.store.{InMemoryVoucher, LastWord, StoreError, Tx, Voucher}
import grit.core.tool.ToolName
import grit.core.visibility.{Integrity, Visibility}
import grit.edge.http.{Hosts, Listen}
import grit.mcp.client.{Credential, KeyFiles, McpClient, McpServer}
import grit.mcp.scope.McpScope
import grit.mcp.wire.McpError

import utest.*
import EdgeFixtures.*

/** [[CommandsEdge]]: what `of` and `open` refuse, and the edge served over a real socket. */
object CommandsEdgeTests extends TestSuite {

  private val realm: Realm = got(Realm.of("slack", "T1"))
  private val loopback: Listen = got(Listen.parse("127.0.0.1:0"))
  private val done = ToolName("done")

  private def edge(
      at: Listen = loopback,
      hosts: Hosts = Hosts.loopback,
      callers: Callers = Owners,
      own: Vector[OwnCommand] = Vector.empty,
      adapters: Vector[Adapter] = Vector.empty
  ): Either[String, CommandsEdge] =
    CommandsEdge.of(
      EdgeName("commands"),
      at,
      hosts,
      EdgeContracts.Room,
      realm,
      AttesterName("desk"),
      callers,
      Server,
      own,
      None,
      adapters
    )

  val tests = Tests {
    test("the machines it names are its callers' machines") {
      edge(callers = Credentialed).map(_.machines) ==> Right(Set(Machine, Laptop))
    }

    test(
      "of refuses two own commands of one name, a caller outside its realm, an address beyond loopback, and with no credential a name beyond loopback's"
    ) {
      val twice = Vector(
        OwnCommand.added(ToolName("hello"), Integrity.Member, (ran, a) => ran(done, a)),
        OwnCommand.guarding(ToolName("hello"), Integrity.Member, (ran, a) => ran(done, a))
      )
      val outsider =
        Callers.owner(Caller(TestAccounts.account("slack:T2/U9"), Integrity.Member, Machine))
      Vector(
        edge(own = twice),
        edge(callers = outsider),
        edge(at = got(Listen.parse("0.0.0.0:7317"))),
        edge(hosts = got(Hosts.of(Vector("localhost", "box.lan")))),
        edge(at = got(Listen.parse("0.0.0.0:7317")), callers = Credentialed),
        edge(hosts = got(Hosts.of(Vector("localhost", "box.lan"))), callers = Credentialed)
      ).map(_.left.toOption) ==> Vector(
        Some("two own commands are named hello"),
        Some("slack:T2/U9 is no account of slack:T1/"),
        Some(
          "a request with no credential is the owner's, so the edge listens on loopback alone, not 0.0.0.0:7317"
        ),
        Some(
          "a request with no credential is the owner's, so the edge admits loopback's names alone"
        ),
        Some(
          "a credential crosses the network in clear, so the edge listens on loopback alone, not 0.0.0.0:7317"
        ),
        None
      )
    }

    test("of refuses two adapters of one harness") {
      val madeUp = got(Harness.of("made-up"))
      edge(adapters = Vector(Adapter(madeUp, "one"), Adapter(madeUp, "two"))).left.toOption ==>
        Some("two adapters are given for the harness made-up")
    }

    test(
      "open refuses a guard of no offered command, and an added one a plugin offers, before vouching"
    ) {
      val commands =
        scripted(Vector(listed("done", reads = false)))((_, _) => Right(CommandOutcome.Done("")))
      val voucher = new InMemoryVoucher(Set(realm), Set.empty, Visibility.Shipped)
      def opened(own: OwnCommand) =
        got(edge(own = Vector(own)))
          .open(
            stores(commands, voucher),
            Map.empty,
            new SetClock(Now),
            _ => ()
          ) match {
          case Left(refusal) => Some(refusal)
          case Right(open) => open.close(); None
        }
      (
        opened(OwnCommand.guarding(ToolName("absent"), Integrity.Member, (ran, a) => ran(done, a))),
        opened(OwnCommand.added(done, Integrity.Member, (ran, a) => ran(done, a)))
      ) ==> (
        Some(EdgeRefusal.Refused("the own command absent guards no offered command")),
        Some(EdgeRefusal.Refused("the own command done is added, but a plugin offers it"))
      )
      voucher.vouched ==> Vector.empty
    }

    test("open refuses an offered command that /mcp cannot list") {
      val odd = ScriptedCommands.Offered(
        PluginCommands.Listed(ToolSchema("odd", "Runs odd.", ujson.Arr()), reads = true),
        Said
      )
      val commands = scripted(Vector(odd))((_, _) => Right(CommandOutcome.Done("")))
      got(edge()).open(
        stores(commands, InMemoryVoucher.none()),
        Map.empty,
        new SetClock(Now),
        _ => ()
      ) match {
        case Left(refusal) =>
          refusal ==> EdgeRefusal.Refused(
            "an offered command cannot be listed at /mcp: odd's parameters are not a JSON object"
          )
        case Right(open) =>
          open.close()
          throw new java.lang.AssertionError("opened with a command /mcp cannot list")
      }
    }

    test("open fails when a caller's account cannot be vouched, and listens on nothing") {
      val unreadable = new Voucher {
        def realms: Set[Realm] = Set(realm)
        def vouch(v: Vouched)(using Tx^) = Left(StoreError.DatabaseError("down"))
        def lastWord(account: Account)(using Tx^): Either[StoreError, LastWord] =
          Left(StoreError.DatabaseError("down"))
        def lastWords(r: Realm)(using Tx^) = Left(StoreError.DatabaseError("down"))
      }
      val log = new ConcurrentLinkedQueue[String]()
      // A port free a moment ago, so that a listener left open there would answer the probe.
      val port = {
        val probe = new java.net.ServerSocket(0, 1, java.net.InetAddress.getLoopbackAddress)
        try probe.getLocalPort
        finally probe.close()
      }
      got(edge(at = got(Listen.parse(s"127.0.0.1:$port")))).open(
        stores(scripted(Vector.empty)((_, _) => Right(CommandOutcome.Done(""))), unreadable),
        Map.empty,
        new SetClock(Now),
        l => { val _ = log.add(l) }
      ) match {
        case Left(refusal) =>
          refusal ==> EdgeRefusal.Failed(
            "slack:T1/U-reader could not be vouched: down"
          )
          log.asScala.toVector ==> Vector.empty
          assert(scala.util.Try(sent(port, "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")).isFailure)
        case Right(open) =>
          open.close()
          throw new java.lang.AssertionError("opened over a voucher that cannot be read")
      }
    }

    test(
      "opened, it vouches its callers and answers on its socket, refusing another site's Host, until closed"
    ) {
      val commands = scripted(Vector(listed("done", reads = false))) { (_, args) =>
        Right(CommandOutcome.Done(s"did ${args("text").str}"))
      }
      val voucher = new InMemoryVoucher(Set(realm), Set.empty, Visibility.Shipped)
      val port = served(got(edge()), stores(commands, voucher), new SetClock(Now)) { p =>
        (
          post(p, s"127.0.0.1:$p", "/command/done", """{"text":"it"}"""),
          post(p, s"rebound.example:$p", "/command/done", """{"text":"it"}""")
        ) ==> (
          ("HTTP/1.1 200 OK", "did it"),
          ("HTTP/1.1 403 Forbidden", "refused: the request's Host or Origin is not this edge's")
        )
        voucher.vouched ==> Vector(Vouched(EdgeContracts.Reader, Standing.Full(None)))
        p
      }
      assert(scala.util.Try(sent(port, "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n")).isFailure)
    }

    test("open refuses an own or an offered command named as a tool of the edge's runs") {
      val voucher = new InMemoryVoucher(Set(realm), Set.empty, Visibility.Shipped)
      def opened(commands: ScriptedCommands, own: Vector[OwnCommand]) =
        got(edge(own = own)).open(
          stores(commands, voucher),
          Map.empty,
          new SetClock(Now),
          _ => ()
        ) match {
          case Left(refusal) => Some(refusal)
          case Right(open) => open.close(); None
        }
      val delegate = ToolName("delegate")
      (
        opened(
          scripted(Vector.empty)((_, _) => Right(CommandOutcome.Done(""))),
          Vector(OwnCommand.added(delegate, Integrity.Member, (ran, a) => ran(done, a)))
        ),
        opened(
          scripted(Vector(listed("delegate_status", reads = true)))((_, _) =>
            Right(CommandOutcome.Done(""))
          ),
          Vector.empty
        )
      ) ==> (
        Some(EdgeRefusal.Refused("the own command delegate is named as a tool of the edge's runs")),
        Some(
          EdgeRefusal.Refused(
            "an offered command is named delegate_status, as a tool of the edge's runs is"
          )
        )
      )
      voucher.vouched ==> Vector.empty
    }

    test("an edge built without runs answers delegate_status with their refusal") {
      val commands = scripted(Vector.empty)((_, _) => Right(CommandOutcome.Done("")))
      val voucher = new InMemoryVoucher(Set(realm), Set.empty, Visibility.Shipped)
      val body = ujson.write(
        ujson.Obj(
          "jsonrpc" -> "2.0",
          "id" -> 1,
          "method" -> "tools/call",
          "params" -> ujson.Obj(
            "name" -> "delegate_status",
            "arguments" -> ujson.Obj("run" -> "scratch/fix-typo")
          )
        )
      )
      served(got(edge()), stores(commands, voucher), new SetClock(Now)) { p =>
        val (_, answer) = sent(
          p,
          s"POST /mcp HTTP/1.1\r\nHost: 127.0.0.1:$p\r\nConnection: close\r\n" +
            "Content-Type: application/json\r\nMCP-Protocol-Version: 2025-11-25\r\n" +
            s"Content-Length: ${body.getBytes(java.nio.charset.StandardCharsets.UTF_8).length}" +
            s"\r\n\r\n$body"
        )
        ujson
          .read(answer)
          .obj
          .get("result")
          .map(r => (r("content")(0)("text").str, r("isError").bool)) ==> Some(
          ("There is no run scratch/fix-typo to report: this edge was built without runs.", true)
        )
      }
    }

    test(
      "grit's own MCP client, bearing a credential, lists the edge's tools at /mcp and calls one; bearing another it is 401, and a request bearing none is 401"
    ) {
      val commands = scripted(Vector(listed("done", reads = true))) { (_, args) =>
        Right(CommandOutcome.Done(s"did ${args("text").str}"))
      }
      val voucher = new InMemoryVoucher(Set(realm), Set.empty, Visibility.Shipped)
      served(got(edge(callers = Credentialed)), stores(commands, voucher), new SetClock(Now)) {
        port =>
          val token = Variable("COMMANDS_TOKEN")
          val server = got(
            McpServer.of(
              "commands",
              s"http://127.0.0.1:$port/mcp",
              Credential.static(token),
              McpScope.Open,
              Set("done")
            )
          )
          def client(bearer: String): McpClient^ =
            Credential
              .open(
                server.transport.credential,
                Map("COMMANDS_TOKEN" -> bearer),
                KeyFiles.Local
              ) match {
              case Left(r) => throw new java.lang.AssertionError(r.message)
              case Right(a) => McpClient(server, a, new SetClock(Now))
            }
          val agent = client(AgentText)
          val listed = agent.tools().map(_.tools)
          val called = listed.flatMap(
            _.headOption
              .toRight(McpError.Unreadable("unlisted"))
              .flatMap(agent.call(_, ujson.Obj("text" -> "it")))
              .map(a => (a.text, a.isError))
          )
          (
            listed.map(_.map(_.name)),
            called,
            client("another-0123456789abcdefghijklmnopqrstuvwxyz").tools().map(_.tools.map(_.name))
          ) ==> (
            Right(Vector("done")),
            Right(("did it", false)),
            Left(McpError.Unauthorized(Some("Bearer error=\"invalid_token\"")))
          )
          post(
            port,
            s"127.0.0.1:$port",
            "/mcp",
            """{"jsonrpc":"2.0","id":1,"method":"tools/list","params":{}}"""
          ) ==>
            (
              "HTTP/1.1 401 Unauthorized",
              "refused: this edge needs a credential: send Authorization: Bearer <your credential>"
            )
      }
    }
  }
}
