package grit.mcp.google

import grit.core.clock.Clock
import grit.core.edge.{EdgeRefusal, EdgeStores, ServedEdge, Variable}
import grit.core.place.Place
import grit.core.prompt.Fragment
import grit.core.tool.ToolSet
import grit.edge.desk.{Server, Tools}
import grit.mcp.client.{Authorizer, Credential, KeyFiles}

/** What the edges reading one Google API share. */
object GoogleEdge {

  /** [[ServedEdge.open]] for an edge reading the API named `api` ("Drive") with `credential`'s
    * tokens: `tools`, given the credential's authorizer, builds the API's tools, and they serve
    * `offered` at `place` under `declared`, as [[Server.open]] serves. Refused as the credential
    * refuses, as `tools` refuses, or with a [[GoogleFailure]] `tools` met, worded for the operator
    * and, for no token, naming the credential's variables to check.
    */
  def open(api: String, credential: Credential, place: Place, offered: ToolSet, declared: Fragment)(
      stores: EdgeStores^,
      env: Map[String, String],
      clock: Clock^,
      log: String => Unit
  )(
      tools: (authorizer: Authorizer, clock: Clock^, stores: EdgeStores^) -> Either[
        GoogleFailure | EdgeRefusal,
        Tools^{clock, stores}
      ]
  ): Either[EdgeRefusal, ServedEdge.Open^{stores, clock, log, caps.any}] =
    // Matches, not flatMap: a lambda's result may not hold the fresh capability open's does.
    Credential.open(credential, env, KeyFiles.Local) match {
      case Left(refusal) => Left(refusal)
      case Right(authorizer) =>
        tools(authorizer, clock, stores) match {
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
            Server.open(stores.desks, place, log) { desk =>
              desk
                .advertise(place, offered, Vector(declared))
                .map(_ => new Server.Advertised(offered, served))
            }
        }
    }
}
