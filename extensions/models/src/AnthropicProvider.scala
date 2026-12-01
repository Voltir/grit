package grit.models

import java.net.URI
import java.net.http.{HttpClient, HttpRequest}
import java.time.Duration

import grit.core.message.Message
import grit.core.model.{Effort, ModelId, Pinned, Upstream}
import grit.core.provider.{Delta, ModelRequest, Provider, ProviderError}
import grit.core.secret.Reveal

/** [[Provider]] over a [[MessagesApi]], `key`'s, one request per call, streamed or not, no
  * retries, under `pinned`'s model (its id after the API's prefix), budget and effort
  * ([[AnthropicProvider.DefaultEffort]] when it asks none), thinking adaptive and summarised,
  * earlier thinking sent back as its settings' replay says. Caches `tools` and `system`, and the
  * request's repeated prefixes ([[CacheMarks.marked]]), with a breakpoint after each. Each reply
  * records the API's upstream as the one that served it, and its cost at `pinned`'s pricing,
  * unknown when no profile gives one.
  *
  * A failure to connect, a timeout or a connection lost is [[ProviderError.Unavailable]]; an
  * HTTP error is classed as [[AnthropicJson.error]] says, an error in a stream as
  * [[AnthropicStream.fold]] says; a decline by the model's safeguards is
  * [[ProviderError.Refused]] naming its category. A pair the key's API does not serve, or a
  * model not under its prefix, is [[ProviderError.Refused]] with no call made.
  */
final class AnthropicProvider(
    key: MessagesApi.Key,
    pinned: Pinned
) extends Provider {

  private val revealed = Reveal.text(key.secret)

  private val timeout = Duration.ofMinutes(5)

  private val http = HttpClient.newBuilder().connectTimeout(timeout).build()

  def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] =
    post(request, streamed = false).flatMap { sent =>
      ProviderHttp.complete(
        http,
        sent,
        AnthropicJson.response(_, pinned.settings.pricing, key.api.upstream),
        AnthropicJson.error
      )
    }

  /** The response streamed ([[AnthropicStream]]), read line by line as it arrives. The timeout
    * bounds the wait for the response to begin, not the whole of it.
    */
  override def stream(
      request: ModelRequest,
      onDelta: Delta => Unit
  ): Either[ProviderError, Message.Assistant] =
    post(request, streamed = true).flatMap { sent =>
      ProviderHttp.stream(
        http,
        sent,
        AnthropicStream.fold(_, onDelta),
        AnthropicJson.response(_, pinned.settings.pricing, key.api.upstream),
        AnthropicJson.error
      )
    }

  private def post(request: ModelRequest, streamed: Boolean): Either[ProviderError, HttpRequest] =
    AnthropicProvider.wire(key.api, revealed, pinned, request).map { call =>
      if (streamed) call.body("stream") = true
      ProviderHttp.post(call.endpoint, timeout, call.headers, call.body)
    }
}

object AnthropicProvider {

  /** The effort asked under a pin that asks none: every request names one, so that a model
    * whose own default is higher (`high` on most) never applies it unasked.
    */
  val DefaultEffort: Effort = Effort.Medium

  /** Where a call goes, and the headers and body it is sent with. */
  private[models] final case class Call(
      endpoint: URI,
      headers: Seq[(String, String)],
      body: ujson.Value
  )

  /** The headers a request is sent with under `key`, besides its content type: under
    * [[AnthropicJson.BindingBeta]] too when it asks [[AnthropicJson.request]]'s `dropBlock`.
    */
  private[models] def headers(key: String, dropBlock: Boolean): Seq[(String, String)] =
    Seq("x-api-key" -> key, "anthropic-version" -> AnthropicJson.Version) ++
      Option.when(dropBlock)("anthropic-beta" -> AnthropicJson.BindingBeta)

  /** A plain call of `request` to `api` under `key`, on `pinned`'s model (the API's own id,
    * after its prefix), budget, effort and replay, its breakpoints as [[CacheMarks.marked]]
    * places; asking `dropBlock` for a model in [[DropsMismatchedThinking]]. `Refused` when
    * `api` does not serve `pinned`'s pair, or its model is not under the API's prefix.
    */
  private[models] def wire(
      api: MessagesApi,
      key: String,
      pinned: Pinned,
      request: ModelRequest
  ): Either[ProviderError, Call] =
    modelOf(api, pinned).map { model =>
      val dropBlock = DropsMismatchedThinking.exists(AnthropicJson.isOrSnapshotOf(model, _))
      val body = AnthropicJson.request(
        model,
        pinned.assignment.maxTokens,
        pinned.assignment.effort.getOrElse(DefaultEffort),
        pinned.settings.replay,
        dropBlock,
        request
      )
      Call(api.endpoint, headers(key, dropBlock), body)
    }

  /** The models (Anthropic's ids) whose requests ask the API to drop a thinking block an
    * earlier edit invalidated, rather than refuse the request ([[AnthropicJson.request]]'s
    * `dropBlock`): those a live call (the test sources' `AnthropicLiveProbe`) showed accepting
    * it. Anthropic documents it for adaptive thinking on Claude Haiku 5.5 alone. A dated
    * snapshot of a model here asks it too.
    */
  val DropsMismatchedThinking: Set[String] = Set("claude-haiku-5-5")

  private def modelOf(api: MessagesApi, pinned: Pinned): Either[ProviderError, String] = {
    val ref = pinned.assignment.ref
    val named = ModelId.value(ref.model)
    if (!ref.upstream.contains(api.upstream))
      Left(ProviderError.Refused(s"$ref is not served by ${Upstream.value(api.upstream)}"))
    else
      Option
        .when(named.startsWith(api.prefix))(named.drop(api.prefix.length))
        .toRight(ProviderError.Refused(s"$named is not one of $api's models (${api.prefix}...)"))
  }
}
