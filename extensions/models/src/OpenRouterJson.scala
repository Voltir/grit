package grit.models

import grit.core.id.ToolCallId
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.model.{Effort, ReasoningReplay, Upstream, WireQuirk}
import grit.core.provider.{CacheKey, ModelRequest, ProviderError, ToolSchema, ToolUse}

/** OpenRouter's chat-completions wire format (OpenAI's shape), both ways. Pure. Checked
  * against openrouter.ai/docs (API reference, reasoning tokens, errors) on 2026-09-23, and its
  * parameters reference (`tool_choice` accepts `"required"`) on 2026-10-08.
  */
object OpenRouterJson {

  /** The request body for `request` on `model`, served by `upstream` alone with no fallback,
    * or by whichever upstream OpenRouter picks when `None`. A request with
    * tools names them in `tools`, with `tool_choice` `auto` or `required` (OpenRouter's
    * tool-calling guide: every request of a tool exchange sends the tools again); one
    * without has neither key. Each tool is sent `strict` as its [[ToolSchema]] says. `effort`,
    * when set, asks the model to reason that hard; an assistant message's reasoning goes back
    * as `replay` says, when it is in OpenRouter's form (`reasoning_details`), and never
    * otherwise. `quirks` add what each [[WireQuirk]] says. A request's
    * [[ModelRequest.cacheKey]] is its `session_id`, which OpenRouter routes by, except under a
    * pinned upstream's provider order.
    *
    * For a model under [[MessagesApi.Anthropic]]'s prefix, every text that is not empty goes as
    * text parts, an empty system prompt is left out, and its breakpoints are those
    * [[CacheMarks.marked]] places. Any other model's body has none, and its texts are strings.
    */
  def request(
      model: String,
      maxTokens: Int,
      upstream: Option[Upstream],
      request: ModelRequest,
      effort: Option[Effort] = None,
      replay: ReasoningReplay = ReasoningReplay.Details,
      quirks: Set[WireQuirk] = Set.empty
  ): ujson.Value = {
    val cached = model.startsWith(MessagesApi.Anthropic.prefix)
    val tools = request.tools.map(tool)
    val messages =
      // Every assistant message is sent, its reasoning or not.
      request.messages
        .zip(replay.sends(request.messages, _ => true))
        .map((m, reasoned) =>
          message(m, reasoned, cached, quirks.contains(WireQuirk.EmptyReasoningContent))
        )
    val system =
      if (!cached) Some(ujson.Obj("role" -> "system", "content" -> request.system))
      else
        CacheMarks
          .marked(request.system, tools, messages.map(Some(_)), request.repeats)
          .map(block => ujson.Obj("role" -> "system", "content" -> ujson.Arr(block)))
    val body = ujson.Obj(
      "model" -> model,
      "max_tokens" -> maxTokens,
      "messages" -> ujson.Arr.from(system.toVector ++ messages)
    )
    request.cacheKey.foreach(k => body("session_id") = CacheKey.value(k))
    effort.foreach(e => body("reasoning") = ujson.Obj("effort" -> e.word))
    if (quirks.contains(WireQuirk.ClearThinking)) {
      body("thinking") = ujson.Obj(
        "type" -> "enabled",
        "clear_thinking" -> (replay == ReasoningReplay.Dropped)
      )
    }
    upstream.foreach { u =>
      body("provider") =
        ujson.Obj("order" -> ujson.Arr(Upstream.value(u)), "allow_fallbacks" -> false)
    }
    if (tools.nonEmpty) {
      body("tools") = ujson.Arr.from(tools)
      body("tool_choice") = request.use match {
        case ToolUse.Auto => ujson.Str("auto")
        case ToolUse.Required => ujson.Str("required")
      }
    }
    body
  }

  /** A tool; `strict` is sent only when set, so a provider that does not know it never sees it. */
  private def tool(t: ToolSchema): ujson.Obj = {
    val function = ujson.Obj(
      "name" -> t.name,
      "description" -> t.description,
      "parameters" -> t.parameters
    )
    if (t.strict) function("strict") = true
    ujson.Obj("type" -> "function", "function" -> function)
  }

  /** `m` on the wire, each text as text parts when `parts` and it is not empty (an empty part
    * is refused), as a string otherwise; an assistant's reasoning only when `reasoned`; an
    * empty `reasoning_content` on an assistant's calls sent with no details, when `emptied`.
    */
  private def message(
      m: Message,
      reasoned: Boolean,
      parts: Boolean,
      emptied: Boolean
  ): ujson.Obj = {
    def said(text: String): ujson.Value =
      if (parts && text.nonEmpty) ujson.Arr(ujson.Obj("type" -> "text", "text" -> text))
      else ujson.Str(text)
    m match {
      case Message.User(text) => ujson.Obj("role" -> "user", "content" -> said(text))
      case Message.ToolResult(callId, content, _) =>
        // The tool role has no error flag; an error is still a result the model reads.
        ujson.Obj(
          "role" -> "tool",
          "tool_call_id" -> ToolCallId.value(callId),
          "content" -> said(content)
        )
      case Message.Assistant(blocks, _, _, _, _) =>
        val text = AssistantBlock.text(blocks)
        val calls = blocks.collect { case AssistantBlock.ToolCall(id, name, arguments) =>
          ujson.Obj(
            "id" -> ToolCallId.value(id),
            "type" -> "function",
            "function" -> ujson.Obj("name" -> name, "arguments" -> ujson.write(arguments))
          )
        }
        // Sent back verbatim, as OpenRouter asks, so the model's reasoning carries across
        // the calls of one turn; or not at all, when the pair's replay does not send it. Only
        // OpenRouter's own form, an array: another provider's would be garbage here.
        val details =
          if (!reasoned) None
          else blocks.collectFirst { case AssistantBlock.Reasoning(_, Some(r: ujson.Arr)) => r }
        ujson.Obj.from(
          Vector[(String, ujson.Value)](
            "role" -> "assistant",
            "content" -> (if (text.isEmpty && calls.nonEmpty) ujson.Null else said(text))
          ) ++ Option.when(calls.nonEmpty)("tool_calls" -> ujson.Arr.from(calls)) ++
            details.map("reasoning_details" -> _) ++
            Option.when(emptied && calls.nonEmpty && details.isEmpty)(
              "reasoning_content" -> ujson.Str("")
            )
        )
    }
  }

  /** The assistant message in a 200 response, or why there is none: a top-level or a
    * choice's `error` (an upstream can refuse after the 200) is `model error: …`. Its
    * `upstream` is the response's `provider`, the name of the upstream that served it. Its
    * usage's thinking is `completion_tokens_details.reasoning_tokens`, not reported when that is
    * missing.
    */
  def response(body: ujson.Value): Either[ProviderError, Message.Assistant] =
    for {
      root <- body.objOpt.toRight(ProviderHttp.unreadable("not an object"))
      _ <- errorIn(root)
      choice <- root
        .get("choices")
        .flatMap(_.arrOpt)
        .flatMap(_.headOption)
        .flatMap(_.objOpt)
        .toRight(ProviderHttp.unreadable("no choices"))
      _ <- errorIn(choice)
      message <- choice
        .get("message")
        .flatMap(_.objOpt)
        .toRight(ProviderHttp.unreadable("no message"))
      stopped = stop(choice.get("finish_reason").flatMap(_.strOpt))
      blocks <- blockList(message, stopped)
    } yield Message.Assistant(
      blocks,
      stopped,
      usage(root.get("usage").flatMap(_.objOpt)),
      root.get("model").flatMap(_.strOpt).getOrElse("unknown"),
      root.get("provider").flatMap(_.strOpt)
    )

  /** [[ProviderHttp.httpError]], its detail `<message> (<error_type>)`. */
  def error(status: Int, body: String): ProviderError =
    ProviderHttp.httpError(status, body, kind)

  /** The model error `error`, an OpenRouter error object sent after the 200, as `model
    * error: …`: [[ProviderError.Unavailable]] when its `code` is a [[ProviderHttp.transient]]
    * status, [[ProviderError.Refused]] otherwise.
    */
  def modelError(error: collection.Map[String, ujson.Value]): ProviderError =
    ProviderHttp.modelError(
      error,
      kind,
      error
        .get("code")
        .flatMap(_.numOpt)
        .filter(_.isWhole)
        .exists(c => ProviderHttp.transient(c.toInt))
    )

  private def errorIn(at: collection.Map[String, ujson.Value]): Either[ProviderError, Unit] =
    at.get("error").flatMap(_.objOpt) match {
      case Some(error) => Left(modelError(error))
      case None => Right(())
    }

  private val kind: ProviderHttp.ErrorKind =
    _.get("metadata").flatMap(_.objOpt).flatMap(_.get("error_type")).flatMap(_.strOpt)

  private def blockList(
      message: collection.Map[String, ujson.Value],
      stopped: StopReason
  ): Either[ProviderError, Vector[AssistantBlock]] = {
    val reasoningText = message.get("reasoning").flatMap(_.strOpt).getOrElse("")
    val replay = message.get("reasoning_details").filter(_.arrOpt.exists(_.nonEmpty))
    val reasoning = Option.when(reasoningText.nonEmpty || replay.isDefined)(
      AssistantBlock.Reasoning(reasoningText, replay)
    )
    val text =
      message.get("content").flatMap(_.strOpt).filter(_.nonEmpty).map(AssistantBlock.Text(_))
    val calls =
      message.get("tool_calls").flatMap(_.arrOpt).getOrElse(Seq.empty).toVector.map { call =>
        for {
          c <- call.objOpt.toRight(ProviderHttp.unreadable("tool call is not an object"))
          id <- c
            .get("id")
            .flatMap(_.strOpt)
            .toRight(ProviderHttp.unreadable("tool call without an id"))
          f <- c
            .get("function")
            .flatMap(_.objOpt)
            .toRight(ProviderHttp.unreadable("tool call without a function"))
          name <- f
            .get("name")
            .flatMap(_.strOpt)
            .toRight(ProviderHttp.unreadable("tool call without a name"))
        } yield AssistantBlock.ToolCall(
          ToolCallId(id),
          name,
          ToolArguments.read(f.get("arguments"), stopped)
        )
      }
    calls
      .foldLeft[Either[ProviderError, Vector[AssistantBlock]]](Right(Vector.empty)) { (acc, c) =>
        acc.flatMap(done => c.map(done :+ _))
      }
      .map(toolCalls => reasoning.toVector ++ text.toVector ++ toolCalls)
  }

  private def stop(reason: Option[String]): StopReason = reason match {
    case Some("stop") => StopReason.EndTurn
    case Some("tool_calls") => StopReason.ToolUse
    case Some("length") => StopReason.MaxTokens
    case Some("content_filter") => StopReason.ContentFilter
    case Some(other) => StopReason.Other(other)
    case None => StopReason.Other("none")
  }

  private def usage(u: Option[collection.Map[String, ujson.Value]]): Usage = {
    import ProviderHttp.tokens
    val details = u.flatMap(_.get("prompt_tokens_details")).flatMap(_.objOpt)
    Usage(
      tokens(u.flatMap(_.get("prompt_tokens"))),
      tokens(u.flatMap(_.get("completion_tokens"))),
      tokens(details.flatMap(_.get("cached_tokens"))),
      // ujson reads numbers as doubles; a double's shortest form is the decimal the
      // provider wrote for any cost it reports (at most ~15 significant digits).
      u.flatMap(_.get("cost")).flatMap(_.numOpt).map(d => BigDecimal(d.toString)),
      tokens(details.flatMap(_.get("cache_write_tokens"))),
      u.flatMap(_.get("completion_tokens_details"))
        .flatMap(_.objOpt)
        .flatMap(_.get("reasoning_tokens"))
        .flatMap(_.numOpt)
        .map(n => Tokens(n.toLong))
    )
  }

}
