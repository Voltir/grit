package grit.models

import java.net.URI

import grit.core.model.{ModelRef, Upstream}
import grit.core.secret.{Secret, Variable}

/** A vendor's Messages API that grit calls directly, in Anthropic's wire format
  * ([[AnthropicProvider]]): the upstream whose pairs it serves, where its requests go, the
  * variable its key is read from, and the prefix its models are named under in grit, the id
  * sent being what follows it.
  */
enum MessagesApi(
    val upstream: Upstream,
    val endpoint: URI,
    val keyVar: Variable,
    val prefix: String
) {

  /** Anthropic's own. */
  case Anthropic
      extends MessagesApi(
        Upstream.AnthropicApi,
        URI.create("https://api.anthropic.com/v1/messages"),
        Variable("ANTHROPIC_API_KEY"),
        "anthropic/"
      )

  /** DeepSeek's Anthropic-compatible API. It answers any `claude*` model with one of its own,
    * so only a model under its prefix is sent.
    */
  case DeepSeek
      extends MessagesApi(
        Upstream.DeepSeekApi,
        URI.create("https://api.deepseek.com/anthropic/v1/messages"),
        Variable("DEEPSEEK_API_KEY"),
        "deepseek/"
      )
}

object MessagesApi {

  /** The API serving `ref`'s upstream; `None` for a pair OpenRouter routes. */
  def serving(ref: ModelRef): Option[MessagesApi] =
    values.find(api => ref.upstream.contains(api.upstream))

  /** A key to `api`. */
  final case class Key private (api: MessagesApi, secret: Secret)

  object Key {

    /** `api`'s key, read from `env` as [[Secret.read]] reads its [[MessagesApi.keyVar]]. */
    def read(env: Map[String, String], api: MessagesApi): Either[Secret.Refusal, Key] =
      Secret.read(env, api.keyVar).map(Key(api, _))
  }
}
