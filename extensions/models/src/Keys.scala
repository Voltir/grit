package grit.models

import grit.core.message.Message
import grit.core.model.{ModelRef, Pinned, Policy}
import grit.core.provider.{ModelRequest, Provider, ProviderError}
import grit.core.secret.{Secret, Variable}

/** The keys of the gateways grit calls models through, at least one of them set: OpenRouter's
  * ([[OpenRouterConfig.KeyVar]]) and each [[MessagesApi]]'s ([[MessagesApi.keyVar]]).
  */
final class Keys private (openRouter: Option[Secret], direct: Map[MessagesApi, MessagesApi.Key]) {

  /** A provider whose every call is made under `pinned`, through the gateway that serves its
    * pair: [[AnthropicProvider]] for a pair a [[MessagesApi]] serves ([[MessagesApi.serving]]),
    * [[OpenRouterProvider]] for any other. When that gateway's key is not set here, every call
    * is [[grit.core.provider.ProviderError.Refused]] with [[Keys.Unkeyed.message]], and none is
    * made. An Anthropic model's requests are marked for caching as [[CacheMarks]] says.
    */
  def provider(pinned: Pinned): Provider^ =
    keyed(pinned.assignment.ref) match {
      case Left(unkeyed) =>
        new Provider {
          def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] =
            Left(ProviderError.Refused(unkeyed.message))
        }
      case Right(Left(key)) => new AnthropicProvider(key, pinned)
      case Right(Right(key)) => new OpenRouterProvider(key, OpenRouterConfig.of(pinned))
    }

  /** The first pair `policy` assigns, role by role and rung by rung, whose gateway's key is not
    * set here; `None` when every pair's is.
    */
  def missing(policy: Policy): Option[Keys.Unkeyed] =
    policy.ladders
      .flatMap(_.rungs)
      .map(rung => keyed(rung.assignment.ref))
      .collectFirst { case Left(unkeyed) => unkeyed }

  /** The key `ref`'s gateway is called with, a Messages API's or OpenRouter's, or the variable
    * it is missing from.
    */
  private def keyed(ref: ModelRef): Either[Keys.Unkeyed, Either[MessagesApi.Key, Secret]] =
    MessagesApi.serving(ref) match {
      case Some(api) =>
        direct.get(api).map(Left(_)).toRight(Keys.Unkeyed(api.keyVar, ref))
      case None => openRouter.map(Right(_)).toRight(Keys.Unkeyed(OpenRouterConfig.KeyVar, ref))
    }

  override def toString: String =
    (("openRouter" -> openRouter.isDefined) +: MessagesApi.values.toVector.map { api =>
      api.toString.toLowerCase -> direct.contains(api)
    }).map((name, set) => s"$name: ${if (set) "set" else "unset"}").mkString("Keys(", ", ", ")")
}

object Keys {

  /** `ref` is called through a gateway whose key, read from `variable`, is not set. */
  final case class Unkeyed(variable: Variable, ref: ModelRef) {
    def message: String =
      s"${Variable.value(variable)} is not set, but the model catalog calls $ref, which needs it"
  }

  /** `env`'s keys, each read as [[Secret.read]] reads one, but optional: an unset variable is no
    * key, and one set but blank is refused. `None` when none is set: the stub model, so no key,
    * no spend.
    */
  def of(env: Map[String, String]): Either[Secret.Refusal, Option[Keys]] =
    for {
      openRouter <- optional(Secret.read(env, OpenRouterConfig.KeyVar))
      direct <- MessagesApi.values.toVector
        .foldLeft[Either[Secret.Refusal, Map[MessagesApi, MessagesApi.Key]]](Right(Map.empty)) {
          (acc, api) =>
            acc.flatMap(keys =>
              optional(MessagesApi.Key.read(env, api)).map(_.fold(keys)(keys.updated(api, _)))
            )
        }
    } yield Option.when(openRouter.isDefined || direct.nonEmpty)(new Keys(openRouter, direct))

  /** `read`, an unset variable as no key. */
  private def optional[A](read: Either[Secret.Refusal, A]): Either[Secret.Refusal, Option[A]] =
    read match {
      case Right(key) => Right(Some(key))
      case Left(Secret.Refusal.Unset(_)) => Right(None)
      case Left(refused) => Left(refused)
    }
}
