package grit.models

import java.net.URI

import grit.core.message.Message
import grit.core.model.{
  Assignment,
  CatalogVersion,
  Effort,
  Grade,
  ModelId,
  ModelRef,
  Pinned,
  Settings,
  Upstream
}
import grit.core.provider.{ModelRequest, ProviderError}

import utest.*

object AnthropicProviderTests extends TestSuite {

  private def pinned(model: String, upstream: Upstream = Upstream.AnthropicApi): Option[Pinned] =
    ModelId.of(model).map { id =>
      Pinned(
        CatalogVersion("v"),
        Grade.Standard,
        Assignment(ModelRef(id, Some(upstream)), 64, None),
        Settings.of(None)
      )
    }

  private val asked = ModelRequest("s", Vector(Message.User("hi")))

  private def wire(api: MessagesApi, model: String, upstream: Upstream) =
    pinned(model, upstream).map(AnthropicProvider.wire(api, "k", _, asked))

  val tests = Tests {

    test(
      "a pin at api.deepseek.com is sent to DeepSeek's endpoint under its key, as DeepSeek's own id; one at api.anthropic.com to Anthropic's"
    ) {
      def target(api: MessagesApi, model: String, upstream: Upstream) =
        wire(api, model, upstream).map(_.map(c => (c.endpoint, c.headers, c.body("model").str)))
      val headers = Seq("x-api-key" -> "k", "anthropic-version" -> AnthropicJson.Version)
      target(MessagesApi.DeepSeek, "deepseek/deepseek-flash", Upstream.DeepSeekApi) ==> Some(
        Right(
          (URI.create("https://api.deepseek.com/anthropic/v1/messages"), headers, "deepseek-flash")
        )
      )
      target(MessagesApi.Anthropic, "anthropic/claude-sonnet-5-5", Upstream.AnthropicApi) ==> Some(
        Right((URI.create("https://api.anthropic.com/v1/messages"), headers, "claude-sonnet-5-5"))
      )
    }

    test(
      "a model not under its API's prefix is refused, a Claude model at DeepSeek's among them"
    ) {
      wire(MessagesApi.Anthropic, "openai/claude-haiku-5-5", Upstream.AnthropicApi) ==> Some(
        Left(
          ProviderError.Refused(
            "openai/claude-haiku-5-5 is not one of Anthropic's models (anthropic/...)"
          )
        )
      )
      wire(MessagesApi.DeepSeek, "anthropic/claude-haiku-5-5", Upstream.DeepSeekApi) ==> Some(
        Left(
          ProviderError.Refused(
            "anthropic/claude-haiku-5-5 is not one of DeepSeek's models (deepseek/...)"
          )
        )
      )
    }

    test(
      "a key to Anthropic's API under a pin at DeepSeek's sends nothing: every call is refused"
    ) {
      val refused = Left(
        ProviderError.Refused(
          "deepseek/deepseek-flash @ api.deepseek.com is not served by api.anthropic.com"
        )
      )
      val calls = for {
        key <- MessagesApi.Key
          .read(Map("ANTHROPIC_API_KEY" -> "sk-test"), MessagesApi.Anthropic)
          .toOption
        pin <- pinned("deepseek/deepseek-flash", Upstream.DeepSeekApi)
      } yield {
        val provider = new AnthropicProvider(key, pin)
        (provider.complete(asked), provider.stream(asked, _ => ()))
      }
      calls ==> Some((refused, refused))
    }

    test(
      "a Claude Haiku 5.5 request asks a mismatched thinking block dropped, under the binding beta; a Sonnet 5.5 one neither"
    ) {
      // A live call (AnthropicLiveProbe, 2026-10-29) found Haiku 5.5 refusing an edited history
      // without drop_block ("The block is bound to a different conversation") and answering
      // with it.
      def sent(model: String): Option[Either[ProviderError, (Option[String], ujson.Value)]] =
        wire(MessagesApi.Anthropic, s"anthropic/$model", Upstream.AnthropicApi).map(_.map { c =>
          (
            c.headers.collectFirst { case ("anthropic-beta", beta) => beta },
            c.body("thinking").obj.getOrElse("block_binding", ujson.Null)
          )
        })
      (sent("claude-haiku-5-5"), sent("claude-sonnet-5-5")) ==> (
        Some(
          Right(
            (
              Some("thinking-binding-controls-2026-08-01"),
              ujson.Obj("prefix_mismatch_behavior" -> "drop_block")
            )
          )
        ),
        Some(Right((None, ujson.Null)))
      )
    }

    test("a dated snapshot asks a mismatched thinking block dropped as its alias does") {
      val alias = "claude-haiku-5-5"
      val snapshot = s"$alias-20261001"
      def sent(model: String) =
        wire(MessagesApi.Anthropic, s"anthropic/$model", Upstream.AnthropicApi)
      // The alias's endpoint, headers and body, sent under the snapshot's id.
      val asAlias = sent(alias).map(_.map { c =>
        val renamed = ujson.copy(c.body)
        renamed("model") = snapshot
        (c.endpoint, c.headers.toVector, renamed)
      })
      sent(snapshot).map(_.map(c => (c.endpoint, c.headers.toVector, c.body))) ==> asAlias
    }

    test(
      "a pin asking no effort is sent medium, never the API's default; one asking its own sends it"
    ) {
      def effortSent(p: Pinned) =
        AnthropicProvider
          .wire(MessagesApi.Anthropic, "k", p, asked)
          .map(_.body.obj.get("output_config"))
      val none = pinned("anthropic/claude-haiku-5-5")
      none.map(effortSent) ==> Some(Right(Some(ujson.Obj("effort" -> "medium"))))
      none.map(p =>
        effortSent(p.copy(assignment = p.assignment.copy(effort = Some(Effort.High))))
      ) ==> Some(Right(Some(ujson.Obj("effort" -> "high"))))
    }
  }
}
