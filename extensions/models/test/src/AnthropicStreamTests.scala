package grit.models

import grit.core.id.ToolCallId
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.model.{Assignment, CatalogJson, Ladder, ModelId, ModelRef, Upstream}
import grit.core.provider.{Delta, ModelRequest, ProviderError}

import utest.*

/** A streamed response folded back into the one a plain call returns. `anthropic-stream.sse`
  * is written by hand from the event shapes Anthropic documents ("Streaming messages"): a
  * thinking block, text, a redacted thinking block and a tool call, a ping between them, and
  * usage cumulative in `message_delta`.
  */
object AnthropicStreamTests extends TestSuite {

  private def resource(name: String): Vector[String] =
    scala.io.Source.fromInputStream(getClass.getResourceAsStream(name)).getLines().toVector

  /** The fold of `lines` read as a response, and the deltas it told, in order. */
  private def folded(lines: Seq[String]) = {
    val told = Vector.newBuilder[Delta]
    val body = AnthropicStream.fold(lines.iterator, d => told += d)
    (
      body.flatMap(
        AnthropicJson.response(_, AnthropicRates.pricing("claude-haiku-5-5"), Upstream.AnthropicApi)
      ),
      told.result()
    )
  }

  private def event(data: String): Vector[String] = Vector(s"data: $data", "")

  private val started: Vector[String] = event(
    """{"type":"message_start","message":{"model":"claude-haiku-5-5","content":[],"usage":{"input_tokens":5,"output_tokens":1}}}"""
  )

  val tests = Tests {
    test("a stream adds up to the response a plain call returns, telling each piece as it comes") {
      val (message, told) = folded(resource("/anthropic-stream.sse"))
      message ==> Right(
        Message.Assistant(
          Vector(
            AssistantBlock.Reasoning(
              "Read it first.",
              Some(
                ujson.Obj(
                  "type" -> "thinking",
                  "thinking" -> "Read it first.",
                  "signature" -> "EqQBsig"
                )
              )
            ),
            AssistantBlock.Text("Checking."),
            AssistantBlock.Reasoning(
              "",
              Some(ujson.Obj("type" -> "redacted_thinking", "data" -> "EmwKAhgB"))
            ),
            AssistantBlock.ToolCall(ToolCallId("toolu_1"), "read", ujson.Obj("path" -> "a"))
          ),
          StopReason.ToolUse,
          Usage(
            Tokens(10000),
            Tokens(1000),
            Tokens(6000),
            Some(BigDecimal("0.00101")),
            Tokens(2000)
          ),
          "claude-haiku-5-5",
          Some("api.anthropic.com")
        )
      )
      told ==> Vector(
        Delta.Reasoning("Read it "),
        Delta.Reasoning("first."),
        Delta.Text("Check"),
        Delta.Text("ing."),
        Delta.Calling("read")
      )
    }

    test("an overloaded or api error event may pass if sent again; any other is refused") {
      def failed(kind: String) = folded(
        started ++ event(s"""{"type":"error","error":{"type":"$kind","message":"stopped"}}""")
      )._1
      failed("overloaded_error") ==>
        Left(ProviderError.Unavailable("model error: stopped (overloaded_error)"))
      failed("api_error") ==> Left(ProviderError.Unavailable("model error: stopped (api_error)"))
      failed("invalid_request_error") ==>
        Left(ProviderError.Refused("model error: stopped (invalid_request_error)"))
    }

    test(
      "DeepSeek's stream, with pings and keep-alive comments, folds as Anthropic's; its error frame with no event type may pass if sent again, and one naming its type is classed by it"
    ) {
      // As DeepSeek's Anthropic API guide describes its stream (read 2026-11-30): `ping` events
      // and `:` comments between events, no `[DONE]`, and on a generation-start timeout an
      // unnamed `data:` frame holding only an `error`, after which the connection closes.
      val ping = Vector("event: ping", """data: {"type":"ping"}""", "", ": keep-alive", "")
      val text = event(
        """{"type":"content_block_start","index":0,"content_block":{"type":"text","text":"hi"}}"""
      ) ++ event("""{"type":"content_block_stop","index":0}""")
      val ended = event(
        """{"type":"message_delta","delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":2}}"""
      ) ++ ping ++ event("""{"type":"message_stop"}""")
      folded(started ++ ping ++ text ++ ended)._1.map(m => (m.blocks, m.stop)) ==> Right(
        (Vector(AssistantBlock.Text("hi")), StopReason.EndTurn)
      )
      folded(started ++ ping ++ event("""{"error":{"message":"generation timed out"}}"""))._1 ==>
        Left(ProviderError.Unavailable("model error: generation timed out"))
      folded(
        started ++ event("""{"error":{"type":"invalid_request_error","message":"bad"}}""")
      )._1 ==> Left(ProviderError.Refused("model error: bad (invalid_request_error)"))
    }

    test("unknown events are skipped; a stream cut short may pass if sent again") {
      val text = event(
        """{"type":"content_block_start","index":0,"content_block":{"type":"text","text":"hi"}}"""
      ) ++ event("""{"type":"content_block_stop","index":0}""")
      val ended = event(
        """{"type":"message_delta","delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":2}}"""
      ) ++
        event("""{"type":"message_stop"}""")
      folded(started ++ event("""{"type":"future_event","x":1}""") ++ text ++ ended)._1
        .map(m => (m.blocks, m.stop)) ==> Right(
        (Vector(AssistantBlock.Text("hi")), StopReason.EndTurn)
      )
      folded(started ++ text)._1 ==> Left(
        ProviderError.Unavailable("unreadable stream: the stream ended before message_stop")
      )
    }

    test(
      "a live stream folds to what the plain call of the same request read: input, stop, calls, signed thinking, and the last message_delta's output"
    ) {
      // Saved by AnthropicLiveProbe from Anthropic's API: one Claude Haiku 5.5 request, sent
      // streamed and plain. The two calls' text and ids differ; what is compared does not.
      val lines = resource("/anthropic-live-haiku.sse")
      val streamed = AnthropicStream
        .fold(lines.iterator, _ => ())
        .flatMap(
          AnthropicJson
            .response(_, AnthropicRates.pricing("claude-haiku-5-5"), Upstream.AnthropicApi)
        )
      val plain =
        AnthropicJson.response(
          ujson.read(resource("/anthropic-live-haiku.json").mkString("\n")),
          AnthropicRates.pricing("claude-haiku-5-5"),
          Upstream.AnthropicApi
        )
      // Anthropic's message_delta counts are cumulative: the last one's output is the stream's.
      val lastOutput = lines
        .filter(_.contains("\"message_delta\""))
        .lastOption
        .flatMap(l => ujson.read(l.drop(5).trim).obj.get("usage"))
        .flatMap(_.obj.get("output_tokens"))
        .map(_.num.toLong)
      // Each thinking block the recording opened, every one of which should fold signed.
      val thinking = lines.count(l =>
        l.contains("\"content_block_start\"") && l.contains(
          "\"content_block\":{\"type\":\"thinking\""
        )
      )
      def calls(m: Message.Assistant) = m.blocks.collect { case AssistantBlock.ToolCall(_, n, a) =>
        (n, a.objOpt.isDefined)
      }
      def signed(m: Message.Assistant) = m.blocks.collect {
        case AssistantBlock.Reasoning(_, replay) =>
          replay.flatMap(_.objOpt).flatMap(_.get("signature")).flatMap(_.strOpt).exists(_.nonEmpty)
      }
      streamed.map(s =>
        (s.usage.input, s.stop, Some(Tokens.value(s.usage.output)), calls(s), signed(s))
      ) ==> plain.map(p =>
        (
          p.usage.input,
          p.stop,
          lastOutput,
          calls(p),
          Vector.fill(thinking)(true)
        )
      )
      // The request offers one tool and asks for it to be called.
      plain.map(calls) ==> Right(Vector(("read_file", true)))
    }

    test(
      "a call its budget cut inside a list is kept as sent; the same call stopped to use its tools is closed and read"
    ) {
      def streamed(stop: String) = started ++
        event(
          """{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"t1","name":"edit","input":{}}}"""
        ) ++
        event(
          """{"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":"{\"edits\":[{\"old\":\"a\"}"}}"""
        ) ++
        event("""{"type":"content_block_stop","index":0}""") ++
        event(
          s"""{"type":"message_delta","delta":{"stop_reason":"$stop"},"usage":{"output_tokens":3}}"""
        ) ++ event("""{"type":"message_stop"}""")
      def arguments(stop: String) = folded(streamed(stop))._1.map(_.blocks.collect {
        case AssistantBlock.ToolCall(_, _, sent) => sent
      })
      (arguments("max_tokens"), arguments("tool_use")) ==> (
        Right(Vector(ujson.Str("""{"edits":[{"old":"a"}"""))),
        Right(Vector(ujson.Obj("edits" -> ujson.Arr(ujson.Obj("old" -> "a")))))
      )
    }

    test(
      "under the seed's pin for Claude Haiku 5.5 at Anthropic's API, a recorded reply's thinking and tool use read back priced, and go back on the next request signed, the call answered by its result, at grit's default effort"
    ) {
      val pin = (for {
        seed <- Seed.catalog
        id <- ModelId.of("anthropic/claude-haiku-5-5").toRight("no id")
      } yield seed
        .pinned(Ladder.one(Assignment(ModelRef(id, Some(Upstream.AnthropicApi)), 8192, None)))
        .first).fold(why => throw new java.lang.AssertionError(why), identity)
      // The turn's path: the stream folded, then read under the pin's pricing.
      val reply = AnthropicStream
        .fold(resource("/anthropic-live-haiku.sse").iterator, _ => ())
        .flatMap(AnthropicJson.response(_, pin.settings.pricing, Upstream.AnthropicApi))
        .fold(e => throw new java.lang.AssertionError(e.toString), identity)
      val (call, signature) = (
        reply.blocks.collectFirst { case AssistantBlock.ToolCall(id, _, _) => id },
        reply.blocks.collectFirst { case AssistantBlock.Reasoning(_, Some(r)) =>
          r.obj.get("signature").flatMap(_.strOpt)
        }.flatten
      )
      val next = ModelRequest(
        "s",
        Vector(
          Message.User("Read the file named for the sum of the first six primes."),
          reply,
          Message.ToolResult(call.getOrElse(ToolCallId("")), "found", isError = false)
        )
      )
      val body = AnthropicProvider
        .wire(MessagesApi.Anthropic, "k", pin, next)
        .map(_.body)
        .getOrElse(ujson.Null)
      def blocks(i: Int, kind: String) =
        body("messages").arr(i)("content").arr.toVector.filter(_("type").str == kind)
      (
        reply.usage.costUsd.isDefined,
        blocks(1, "thinking").map(_.obj.get("signature").flatMap(_.strOpt)),
        blocks(1, "tool_use").map(_("id").str),
        blocks(2, "tool_result").map(_("tool_use_id").str),
        body.obj.get("output_config")
      ) ==> (
        true,
        Vector(signature),
        call.map(ToolCallId.value).toVector,
        call.map(ToolCallId.value).toVector,
        Some(ujson.Obj("effort" -> CatalogJson.effort(AnthropicProvider.DefaultEffort)))
      )
      assert(signature.exists(_.nonEmpty), call.nonEmpty)
    }

    test(
      "under the seed's pin for DeepSeek flash at DeepSeek's API, a reply is priced at DeepSeek's peak rates, never below what any hour bills, and its thinking goes back"
    ) {
      val pin = (for {
        seed <- Seed.catalog
        id <- ModelId.of("deepseek/deepseek-flash").toRight("no id")
      } yield seed
        .pinned(Ladder.one(Assignment(ModelRef(id, Some(Upstream.DeepSeekApi)), 8192, None)))
        .first).fold(why => throw new java.lang.AssertionError(why), identity)
      // DeepSeek's usage: `input_tokens` leaves out cache hits, which `cache_read_input_tokens`
      // counts; it writes no cache. A million of each, at peak: $0.30 missed, $0.006 hit, $1.20
      // out.
      val lines = event(
        """{"type":"message_start","message":{"model":"deepseek-flash","content":[],"usage":{"input_tokens":1000000,"cache_read_input_tokens":1000000,"cache_creation_input_tokens":0,"output_tokens":1}}}"""
      ) ++ event(
        """{"type":"content_block_start","index":0,"content_block":{"type":"thinking","thinking":"sum","signature":"sig"}}"""
      ) ++ event("""{"type":"content_block_stop","index":0}""") ++ event(
        """{"type":"content_block_start","index":1,"content_block":{"type":"text","text":"done"}}"""
      ) ++ event("""{"type":"content_block_stop","index":1}""") ++ event(
        """{"type":"message_delta","delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":1000000}}"""
      ) ++ event("""{"type":"message_stop"}""")
      val reply = AnthropicStream
        .fold(lines.iterator, _ => ())
        .flatMap(AnthropicJson.response(_, pin.settings.pricing, Upstream.DeepSeekApi))
      val next =
        reply.map(r => ModelRequest("s", Vector(Message.User("add"), r, Message.User("go on"))))
      val sentBack = next
        .flatMap(AnthropicProvider.wire(MessagesApi.DeepSeek, "k", pin, _))
        .map(_.body("messages").arr(1)("content").arr.toVector.map(_("type").str))
      (reply.map(r => (r.usage.costUsd, r.upstream)), sentBack) ==> (
        Right((Some(BigDecimal("1.506")), Some("api.deepseek.com"))),
        Right(Vector("thinking", "text"))
      )
    }

    test("a refusal partway through is Refused naming its category") {
      val refused = event(
        """{"type":"message_delta","delta":{"stop_reason":"refusal","stop_details":{"type":"refusal","category":"bio"}},"usage":{"output_tokens":3}}"""
      ) ++ event("""{"type":"message_stop"}""")
      folded(started ++ refused)._1 ==>
        Left(ProviderError.Refused("the model declined to answer (category: bio)"))
    }
  }
}
