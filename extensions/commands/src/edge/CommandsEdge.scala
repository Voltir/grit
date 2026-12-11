package grit.commands.edge

import grit.commands.caller.Callers
import grit.commands.declare.{HoldingWatch, OwnCommand}
import grit.commands.routes.{DelegationTools, Routes}
import grit.core.clock.Clock
import grit.core.edge.Adapter
import grit.core.edge.{Attesting, EdgeRefusal, EdgeStores, RealmSource, ServedEdge, Variable}
import grit.core.host.MachineName
import grit.core.id.{AttesterName, EdgeName, Harness}
import grit.core.identity.{Account, Realm}
import grit.core.place.Place
import grit.core.store.StoreError
import grit.core.tool.ToolName
import grit.edge.http.{Answer, Hosts, Listen, Listener}
import grit.mcp.wire.ServerInfo
import grit.std.collect.Collect.firstRepeat

/** The commands edge (ADR 0062): an outside harness's way to a deployment's plugins over HTTP at
  * `at`, each request in `room`, each first admitted by `hosts` (403 otherwise):
  *   - `POST /command/<name>`: the command `name` (a plugin's, or one of `own`) with its body, a
  *     JSON object (empty: none; else 400), in the session the `Grit-Session: <harness>:<local>`
  *     header names (none, 400; two, or one naming no session, 400), a write of a key another
  *     session's claim works refused ([[grit.core.plugin.KeepingCommand.run]]);
  *   - `POST /mcp`, one MCP message: `tools/list` lists the offered commands and, when its
  *     stores' `spawns` lists a coding type, `delegate`, `delegate_status` and
  *     `delegate_findings`; `tools/call` runs one as `/command` would, or starts, reads or sends
  *     findings back to one of those runs, refused below member belief
  *     ([[grit.commands.routes.DelegationTools]]);
  *   - `POST /wait`: blocks on the store for a commit, or for what `holding` reads, the whole
  *     wait; a body it does not read is 400 ([[grit.commands.routes.Waited.watchOf]]);
  *   - `GET /holder?harness=&dir=[&session=&type=]`: the claim holder a session in `dir`, or an
  *     agent of `type` it starts, works as ([[grit.commands.machine.ClaimHolders.of]]);
  *   - `GET /brief?harness=&session=&dir=&start=fresh|resume[&agent=&type=][&part=brief|digest]`
  *     as text: the holder's brief, or with `part=digest` what its newest session did lately,
  *     empty when that session last did something over 24 hours ago (`Briefing.Recent`);
  *   - `POST /events?harness=`: one session's event lines, as the caller
  *     ([[grit.commands.events.Lines.read]]): 200 `{"recorded": <lines logged>, "refused":
  *     [{"line": <its number>, "why": ...}]}`, a line sent before not logged twice; 400 refused
  *     whole (no `harness`, grit's own, another parameter, no line, two sessions); 403 the store
  *     refusing caller or session, not helped by resending; 413 over
  *     [[grit.edge.http.Listener.BodyMost]] (split the batch); 503 the database not written, so
  *     resending is safe; 500 any other store failure; nothing kept but on 200;
  *   - `GET /join/<harness>`: `adapters`' join script for that harness, as text, or 404.
  * No caller ([[Callers.from]]) is 401 with its challenge; a verb its route does not serve is 405;
  * a parameter it does not read 400, named; any other path 404. It attests `realm` as `attester`,
  * each of `callers` a full member, holding no conversation, asking nothing.
  */
final class CommandsEdge private (
    val name: EdgeName,
    at: Listen,
    hosts: Hosts,
    room: Place,
    realm: Realm,
    attesterName: AttesterName,
    callers: Callers,
    server: ServerInfo,
    own: Vector[OwnCommand],
    holding: Option[HoldingWatch],
    adapters: Vector[Adapter]
) extends ServedEdge {

  def needs: Vector[Variable] = Vector.empty

  def asks: ServedEdge.Asks = ServedEdge.Asks.Never

  override def attester: Option[AttesterName] = Some(attesterName)

  override def machines: Set[MachineName] = callers.machines

  /** Listens at `at` once each caller's account is vouched. `Refused` when a guarding own command
    * names no offered plugin command, an added one names an offered command, an own or offered
    * command is named `delegate` or `delegate_status`, or an offered command cannot be listed at
    * `/mcp`, each before any account is vouched, or when `at` cannot
    * be listened on; `Failed` when a caller's account cannot be
    * vouched. When the deployment does not trust `attester` for `realm`, nothing is vouched and
    * it listens all the same: a caller's account no person is linked to is then 403 on every
    * request ([[grit.core.edge.CommandError.NotVouched]]).
    */
  def open(
      stores: EdgeStores^,
      env: Map[String, String],
      clock: Clock^,
      log: String => Unit
  ): Either[EdgeRefusal, ServedEdge.Open^{stores, clock, log, caps.any}] = {
    val offered = stores.commands.offered.map(_.schema.name).toSet
    for {
      _ <- own
        .collectFirst {
          case o if o.guards && !offered.contains(ToolName.value(o.name)) =>
            s"the own command ${ToolName.value(o.name)} guards no offered command"
          case o if !o.guards && offered.contains(ToolName.value(o.name)) =>
            s"the own command ${ToolName.value(o.name)} is added, but a plugin offers it"
          case o if DelegationTools.Names(o.name) =>
            s"the own command ${ToolName.value(o.name)} is named as a tool of the edge's runs"
        }
        .map(EdgeRefusal.Refused(_))
        .toLeft(())
      routes <- Routes
        .of(
          stores.commands,
          stores.watch,
          stores.sessions,
          stores.spawns,
          clock,
          room,
          hosts,
          callers,
          own,
          holding,
          adapters,
          server
        )
        .left
        .map(EdgeRefusal.Refused(_))
      source = callers.source(realm)
      _ <- CommandsEdge.vouched(stores, source, callers.accounts)
      listener <- Listener.open(at, (request, _) => Answer.Whole(routes.answer(request)), log)
    } yield {
      log(s"${EdgeName.value(name)}: serving on http://${listener.at.shown}")
      new CommandsEdge.Serving(listener, stores, source)
    }
  }
}

object CommandsEdge {

  /** The edge, or why not: two of `own` of one name; two of `adapters` of one harness; a caller's
    * account `realm` does not hold; `at` not loopback ([[Listen.loopback]]), since a credential
    * crosses it in clear and any process reaching an uncredentialed edge is its owner; or, while
    * `callers` take a request with no credential ([[Callers.uncredentialed]]), `hosts` other than
    * [[Hosts.loopback]].
    */
  def of(
      name: EdgeName,
      at: Listen,
      hosts: Hosts,
      room: Place,
      realm: Realm,
      attester: AttesterName,
      callers: Callers,
      server: ServerInfo,
      own: Vector[OwnCommand],
      holding: Option[HoldingWatch],
      adapters: Vector[Adapter] = Vector.empty
  ): Either[String, CommandsEdge] = {
    firstRepeat(own.map(_.name))
      .map(n => s"two own commands are named ${ToolName.value(n)}")
      .orElse(
        firstRepeat(adapters.map(_.harness))
          .map(h => s"two adapters are given for the harness ${Harness.value(h)}")
      )
      .orElse(
        callers.accounts
          .find(a => !realm.holds(a))
          .map(a => s"${Account.written(a)} is no account of ${realm.namespace}:${realm.within}/")
      )
      .orElse(
        Option.when(!at.loopback)(
          if (callers.uncredentialed)
            s"a request with no credential is the owner's, so the edge listens on loopback alone, not ${at.shown}"
          else
            s"a credential crosses the network in clear, so the edge listens on loopback alone, not ${at.shown}"
        )
      )
      .orElse(
        Option.when(callers.uncredentialed && hosts != Hosts.loopback)(
          "a request with no credential is the owner's, so the edge admits loopback's names alone"
        )
      )
      .toLeft(
        new CommandsEdge(
          name,
          at,
          hosts,
          room,
          realm,
          attester,
          callers,
          server,
          own,
          holding,
          adapters
        )
      )
  }

  /** Each of `accounts` vouched through `source` before a request is answered; `Failed` naming
    * the first that cannot be.
    */
  private def vouched(
      stores: EdgeStores^,
      source: RealmSource,
      accounts: Vector[Account]
  ): Either[EdgeRefusal, Unit] =
    accounts.foldLeft[Either[EdgeRefusal, Unit]](Right(())) { (done, account) =>
      done.flatMap(_ =>
        stores.attesting
          .before(source, account)
          .left
          .map {
            case Attesting.Unchecked.Unattested(_, why) =>
              EdgeRefusal.Failed(s"${Account.written(account)} is not vouched: $why")
            case Attesting.Unchecked.Store(error) =>
              EdgeRefusal.Failed(
                s"${Account.written(account)} could not be vouched: ${error.described}"
              )
          }
      )
    }

  /** The edge while served: `listener` until [[close]], and a look through `source` when asked. */
  private final class Serving(
      listener: Listener^,
      stores: EdgeStores^,
      source: RealmSource
  ) extends ServedEdge.Open {
    def deliver(): Either[StoreError, Int] = Right(0)
    override def attest(): Either[StoreError, Int] = stores.attesting.round(source)
    def close(): Unit = listener.close()
  }
}
