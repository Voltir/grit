package grit.mcp.google

import grit.core.clock.Clock
import grit.core.edge.{EdgeRefusal, EdgeStores, ServedEdge, Variable}
import grit.core.id.EdgeName
import grit.core.place.Service
import grit.core.prompt.Fragment
import grit.core.tool.ToolSet
import grit.edge.desk.{Server, Tools}
import grit.mcp.client.{Authorizer, Credential, KeyFiles}

/** What the edges reading one Google API share. */
object GoogleEdge {

  /** The edge named for `service`, reading the API named `api` ("Drive") with `credential`'s
    * tokens, its key read from this machine's files ([[KeyFiles.Local]]). It needs the
    * credential's variables, is never asked, and delivers no replies. Opened, `tools`, given the
    * credential's authorizer and the deployment's environment, builds the API's tools, which
    * serve `offered` at the service's place under `declared`, as [[Server.open]] serves. Opening
    * is refused as the credential refuses, as `tools` refuses, or with a [[GoogleFailure]] `tools`
    * met, worded for the operator and, for no token, naming the credential's variables.
    */
  def serving(
      api: String,
      credential: Credential,
      service: Service,
      offered: ToolSet,
      declared: Fragment
  )(
      tools: (
          authorizer: Authorizer,
          env: Map[String, String],
          clock: Clock^,
          stores: EdgeStores^
      ) -> Either[GoogleFailure | EdgeRefusal, Tools^{clock, stores}]
  ): ServedEdge = new ServedEdge {

    def name: EdgeName = EdgeName(service.name)

    def needs: Vector[Variable] = credential.needs

    def asks: ServedEdge.Asks = ServedEdge.Asks.Never

    def open(
        stores: EdgeStores^,
        env: Map[String, String],
        clock: Clock^,
        log: String => Unit
    ): Either[EdgeRefusal, ServedEdge.Open^{stores, clock, log, caps.any}] =
      // Matches, not flatMap: a lambda's result may not hold the fresh capability open's does.
      Credential.open(credential, env, KeyFiles.Local) match {
        case Left(refusal) => Left(refusal)
        case Right(authorizer) =>
          tools(authorizer, env, clock, stores) match {
            case Left(refusal: EdgeRefusal) => Left(refusal)
            case Left(GoogleFailure.NoToken(why)) =>
              val check = credential.needs.map(Variable.value).mkString(", ")
              Left(EdgeRefusal.Refused(s"$api gave no access ($why); check $check"))
            // The operator reads a refusal: its cause, and the model's words only where it has none.
            case Left(failure: GoogleFailure) =>
              Left(
                EdgeRefusal.Refused(
                  failure.logged(api).getOrElse(s"$api could not be read: ${failure.message(api)}")
                )
              )
            case Right(served) =>
              Server.open(stores.desks, service.place, log) { desk =>
                desk
                  .advertise(service.place, offered, Vector(declared))
                  .map(_ => new Server.Advertised(offered, served))
              }
          }
      }
  }
}
