package grit.models

import grit.core.id.ToolCallId
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.model.{Effort, Pricing, ReasoningReplay, Upstream}
import grit.core.provider.{ModelRequest, ProviderError, ToolSchema, ToolUse}

/** Anthropic's Messages API wire format, both ways. Pure. Checked against platform.claude.com
  * ("Using the Messages API", "Prompt caching", "Streaming messages", the Messages API
  * reference) on 2026-10-29, at API version [[Version]].
  */
object AnthropicJson {

  /** The `anthropic-version` every request is sent under. */
  val Version = "2026-10-21"

  /** The `anthropic-beta` a request must be sent under when it asks [[request]]'s `dropBlock`. */
  val BindingBeta = "thinking-binding-controls-2026-08-01"

  /** Whether `model` (Anthropic's own id) is `alias` or a dated snapshot of it
    * (`claude-haiku-5-5-20261001` of `claude-haiku-5-5`).
    */
  def isOrSnapshotOf(model: String, alias: String): Boolean =
    model == alias || model.startsWith(alias + "-")

  /** The request body for `request` on `model` (Anthropic's own id), its thinking adaptive and
    * summarised and its effort `effort`. Each [[Message]] is one wire message, in
    * order: a user's empty text, and an assistant message left with nothing to send, are
    * left out, since the API refuses an empty block. A tool call's arguments go back as sent
    * when they are an object, else as `{}`. Thinking goes back verbatim in its place when
    * `replay` sends it ([[ReasoningReplay.sends]]) and it is in Anthropic's form, and never
    * otherwise. Tools are sent `strict` as each [[ToolSchema]] says, with `tool_choice` `auto`
    * for [[ToolUse.Auto]] and [[ToolUse.Required]] alike (Anthropic's current models refuse a
    * forced choice); a request without tools has neither key.
    *
    * Its cache breakpoints are those [[CacheMarks.marked]] places. `dropBlock` asks the API to drop a
    * thinking block an earlier edit to the request has invalidated, and every one after it,
    * rather than refuse the request; it needs [[BindingBeta]].
    */
  def request(
      model: String,
      maxTokens: Int,
      effort: Effort,
      replay: ReasoningReplay,
      dropBlock: Boolean,
      request: ModelRequest
  ): ujson.Value = {
    val thinking = ujson.Obj("type" -> "adaptive", "display" -> "summarized")
    if (dropBlock)
      thinking("block_binding") = ujson.Obj("prefix_mismatch_behavior" -> "drop_block")
    val body = ujson.Obj("model" -> model, "max_tokens" -> maxTokens, "thinking" -> thinking)
    body("output_config") = ujson.Obj("effort" -> effortWord(effort))
    val tools = request.tools.map(tool)
    if (tools.nonEmpty) {
      body("tools") = ujson.Arr.from(tools)
      body("tool_choice") = ujson.Obj("type" -> (request.use match {
        case ToolUse.Auto | ToolUse.Required => "auto"
      }))
    }
    // A reply left with nothing to send is left out, so it never holds the latest reasoning.
    val sends = replay.sends(request.messages, a => message(a, true).isDefined)
    val messages = request.messages.zip(sends).map(message)
    CacheMarks
      .marked(request.system, tools, messages, request.repeats)
      .foreach(block => body("system") = ujson.Arr(block))
    body("messages") = ujson.Arr.from(joined(messages.flatten))
    body
  }

  /** `messages` with each run of one role made one message, its blocks in order. Anthropic's docs
    * ask for alternating roles and combine consecutive ones; DeepSeek refuses a call's results
    * spread over several user messages ("Each `tool_use` block must have a corresponding
    * `tool_result` block in the next message"), so parallel calls' results, and a note after
    * them, are sent as the one user message after the calls.
    */
  private def joined(messages: Vector[ujson.Obj]): Vector[ujson.Obj] =
    messages.foldLeft(Vector.empty[ujson.Obj]) { (done, m) =>
      done.lastOption match {
        case Some(last) if last("role") == m("role") =>
          done.init :+ wire(
            last("role").str,
            (last("content").arr ++ m("content").arr).collect { case o: ujson.Obj =>
              o
            }.toSeq*
          )
        case _ => done :+ m
      }
    }

  /** What Anthropic's cache keys the last breakpoint of `body` (a [[request]]) on, as text:
    * each tool, each block of the system prompt, and each message's role and blocks through
    * the one that breakpoint marks, in that order, one to a line, each written as `body`
    * holds it but without `cache_control`. A later request can read what this one wrote to
    * the cache only when its own prefix begins with this one. Empty when `body` marks no
    * breakpoint.
    */
  def prefix(body: ujson.Value): String = {
    def items(key: String): Vector[ujson.Value] =
      body.obj.get(key).flatMap(_.arrOpt).fold(Vector.empty)(_.toVector)
    val pieces = items("tools") ++ items("system") ++ items("messages").flatMap { m =>
      ujson.Obj("role" -> m.obj.get("role").getOrElse(ujson.Null)) +:
        m.obj.get("content").flatMap(_.arrOpt).fold(Vector.empty)(_.toVector)
    }
    val marked = pieces.lastIndexWhere(_.objOpt.exists(_.contains("cache_control")))
    pieces
      .take(marked + 1)
      .map { piece =>
        // Copied key by key: a filtered ujson.Obj loses its key order.
        val unmarked = piece.objOpt.fold(piece) { o =>
          val copy = ujson.Obj()
          o.foreach { case (k, v) => if (k != "cache_control") copy(k) = v }
          copy
        }
        ujson.write(unmarked) + "\n"
      }
      .mkString
  }

  /** The assistant message in a 200 response, or why there is none: a `refusal` stop reason is
    * [[ProviderError.Refused]] naming its category. Its blocks keep the response's order, each
    * thinking block kept whole as its `replay`; `input` counts uncached, read and written
    * tokens; its cost is `pricing`'s, the pin's, and unknown under none; its upstream is
    * `served`.
    */
  def response(
      body: ujson.Value,
      pricing: Option[Pricing],
      served: Upstream
  ): Either[ProviderError, Message.Assistant] =
    for {
      root <- body.objOpt.toRight(ProviderHttp.unreadable("not an object"))
      _ <- refusal(root)
      content <- root
        .get("content")
        .flatMap(_.arrOpt)
        .toRight(ProviderHttp.unreadable("no content"))
      stopped = stop(root.get("stop_reason").flatMap(_.strOpt))
      blocks <- content.toVector
        .map(blockOf(_, stopped))
        .foldLeft[Either[ProviderError, Vector[AssistantBlock]]](Right(Vector.empty)) { (acc, b) =>
          acc.flatMap(done => b.map(done ++ _))
        }
    } yield {
      val model = root.get("model").flatMap(_.strOpt).getOrElse("unknown")
      val counted = usageOf(root.get("usage").flatMap(_.objOpt))
      Message.Assistant(
        blocks,
        stopped,
        Pricing.priced(counted, pricing),
        model,
        Some(Upstream.value(served))
      )
    }

  /** [[ProviderHttp.httpError]], its detail `<message> (<type>)`. */
  def error(status: Int, body: String): ProviderError =
    ProviderHttp.httpError(status, body, kind)

  /** An `error` event sent after the 200, as `model error: <message> (<type>)`:
    * [[ProviderError.Unavailable]] when its type is `overloaded_error` or `api_error`,
    * [[ProviderError.Refused]] for any other.
    */
  def modelError(error: collection.Map[String, ujson.Value]): ProviderError =
    ProviderHttp.modelError(
      error,
      kind,
      kind(error).exists(t => t == "overloaded_error" || t == "api_error")
    )

  /** An `error` sent after the 200 in a data frame with no event type, as DeepSeek sends one when
    * its generation does not start in time, closing the stream after it: [[modelError]]'s when
    * the error names its type, else [[ProviderError.Unavailable]], as a stream cut short is.
    */
  def unnamedError(error: collection.Map[String, ujson.Value]): ProviderError =
    if (kind(error).isDefined) modelError(error)
    else ProviderHttp.modelError(error, kind, transient = true)
  private def tool(t: ToolSchema): ujson.Obj = {
    val wire =
      ujson.Obj("name" -> t.name, "description" -> t.description, "input_schema" -> t.parameters)
    if (t.strict) wire("strict") = true
    wire
  }

  /** Anthropic's word for `e`: [[Effort.word]], but `low` for [[Effort.Minimal]], since it has
    * none below `low`.
    */
  def effortWord(e: Effort): String = e match {
    case Effort.Minimal => Effort.Low.word
    case other => other.word
  }

  /** `m` on the wire, an assistant's thinking only when `reasoned`. */
  private def message(m: Message, reasoned: Boolean): Option[ujson.Obj] = m match {
    case Message.User(text) =>
      Option.when(text.nonEmpty)(wire("user", ujson.Obj("type" -> "text", "text" -> text)))
    case Message.ToolResult(callId, content, isError) =>
      val result = ujson.Obj(
        "type" -> "tool_result",
        "tool_use_id" -> ToolCallId.value(callId),
        "content" -> content
      )
      if (isError) result("is_error") = true
      Some(wire("user", result))
    case Message.Assistant(blocks, _, _, _, _) =>
      val sent = blocks.flatMap {
        case AssistantBlock.Text(text) =>
          Option.when(text.nonEmpty)(ujson.Obj("type" -> "text", "text" -> text))
        case AssistantBlock.ToolCall(id, name, arguments) =>
          Some(
            ujson.Obj(
              "type" -> "tool_use",
              "id" -> ToolCallId.value(id),
              "name" -> name,
              "input" -> (arguments match {
                case o: ujson.Obj => o
                case _ => ujson.Obj()
              })
            )
          )
        case AssistantBlock.Reasoning(_, Some(r: ujson.Obj))
            if reasoned &&
              r.value.get("type").flatMap(_.strOpt).exists(CacheMarks.Thinking.contains) =>
          // A copy, so the breakpoint search can never mark the recorded block itself.
          Some(ujson.Obj.from(r.value))
        case AssistantBlock.Reasoning(_, _) => None
      }
      Option.when(sent.nonEmpty)(wire("assistant", sent*))
  }

  private def wire(role: String, content: ujson.Obj*): ujson.Obj =
    ujson.Obj("role" -> role, "content" -> ujson.Arr.from(content))

  private def refusal(root: collection.Map[String, ujson.Value]): Either[ProviderError, Unit] =
    root.get("stop_reason").flatMap(_.strOpt) match {
      case Some("refusal") =>
        // Branch on stop_reason alone: stop_details may be null even on a refusal.
        val category = root
          .get("stop_details")
          .flatMap(_.objOpt)
          .flatMap(_.get("category"))
          .flatMap(_.strOpt)
        Left(
          ProviderError.Refused(
            s"the model declined to answer (${category.fold("no category")(c => s"category: $c")})"
          )
        )
      case _ => Right(())
    }

  /** A content block as grit holds it: none for a block type grit does not know. */
  private def blockOf(
      block: ujson.Value,
      stopped: StopReason
  ): Either[ProviderError, Vector[AssistantBlock]] = {
    val b = block.objOpt.getOrElse(collection.mutable.LinkedHashMap.empty[String, ujson.Value])
    def str(key: String) = b.get(key).flatMap(_.strOpt)
    b.get("type").flatMap(_.strOpt) match {
      case Some("text") =>
        Right(str("text").filter(_.nonEmpty).map(AssistantBlock.Text(_)).toVector)
      case Some("thinking") =>
        Right(Vector(AssistantBlock.Reasoning(str("thinking").getOrElse(""), Some(block))))
      case Some("redacted_thinking") => Right(Vector(AssistantBlock.Reasoning("", Some(block))))
      case Some("tool_use") =>
        for {
          id <- str("id").toRight(ProviderHttp.unreadable("tool call without an id"))
          name <- str("name").toRight(ProviderHttp.unreadable("tool call without a name"))
        } yield Vector(
          AssistantBlock.ToolCall(ToolCallId(id), name, ToolArguments.read(b.get("input"), stopped))
        )
      case _ => Right(Vector.empty)
    }
  }

  private def stop(reason: Option[String]): StopReason = reason match {
    case Some("end_turn") => StopReason.EndTurn
    case Some("tool_use") => StopReason.ToolUse
    case Some("max_tokens") => StopReason.MaxTokens
    case Some(other) => StopReason.Other(other)
    case None => StopReason.Other("none")
  }

  /** The usage an Anthropic `usage` object `u` gives, unpriced: its `input_tokens`, which count
    * only what was neither read from nor written to the cache, added to the cache's reads and
    * writes ([[Usage.input]]); a field missing, or `u` missing, counts 0. Its thinking is
    * `output_tokens_details.thinking_tokens`, not reported when that is missing.
    */
  def usageOf(u: Option[collection.Map[String, ujson.Value]]): Usage = {
    def count(key: String): Tokens = ProviderHttp.tokens(u.flatMap(_.get(key)))
    val read = count("cache_read_input_tokens")
    val write = count("cache_creation_input_tokens")
    val thinking = u
      .flatMap(_.get("output_tokens_details"))
      .flatMap(_.objOpt)
      .flatMap(_.get("thinking_tokens"))
      .flatMap(_.numOpt)
      .map(n => Tokens(n.toLong))
    Usage(count("input_tokens") + read + write, count("output_tokens"), read, None, write, thinking)
  }

  private val kind: ProviderHttp.ErrorKind = _.get("type").flatMap(_.strOpt)

}
