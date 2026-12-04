package grit.eval.harness.sent

import grit.core.classify.{Ask, Classifier, ClassifierError, StateJson}
import grit.core.id.ToolCallId
import grit.core.message.{AssistantBlock, Message, Tokens}
import grit.core.provider.{ModelRequest, Provider, TokenEstimator}

/** Spike (result compaction, not for main): a recorded turn's tool results dumped as JSON for
  * an offline replay of compacting them before they enter the carried window, with the lines
  * later output points at ([[Referenced.pointedLines]]), each call's input and price, and, when
  * asked, Jev's judgement of each result's chunks and a flash model's extract.
  */
object Compaction {

  /** Lines `from` until `until` of a result, and the nearest line before them less indented
    * than their first, their enclosing line.
    */
  final case class Chunk(from: Int, until: Int, context: Option[String]) extends caps.Pure

  /** The fewest estimated tokens a result is dumped with. */
  val Floor: Tokens = Tokens(500)

  private val Numbered = "^\\s*\\d+\t".r

  private def bare(line: String): String = Numbered.replaceFirstIn(line, "")

  private def blank(line: String): Boolean = bare(line).trim.isEmpty

  private def indent(line: String): Int = bare(line).takeWhile(_.isWhitespace).length

  /** The chunk sizes dumped: about 10, 20 and 40 lines. */
  val Sizes: Vector[Int] = Vector(10, 20, 40)

  /** `lines` cut into chunks of about `size` lines: a chunk ends after a blank line once it
    * holds three quarters of `size`, and at one and a half `size` whatever follows. Every line
    * is in exactly one chunk.
    */
  def chunks(lines: Vector[String], size: Int): Vector[Chunk] = {
    val least = math.max(1, size * 3 / 4)
    val most = math.max(least, size * 3 / 2)
    val out = Vector.newBuilder[Chunk]
    var i = 0
    while (i < lines.size) {
      var j = i + 1
      while (j < lines.size && !(j - i >= most || (j - i >= least && blank(lines(j - 1))))) j += 1
      val first = lines.slice(i, j).find(!blank(_))
      val context = first.flatMap { f =>
        val at = indent(f)
        if (at == 0) None
        else lines.take(i).reverseIterator.find(l => !blank(l) && indent(l) < at)
      }
      out += Chunk(i, j, context)
      i = j
    }
    out.result()
  }

  private def said(a: Message.Assistant): String = a.blocks
    .collect {
      case AssistantBlock.Text(t) => t
      case AssistantBlock.Reasoning(t, _) => t
    }
    .mkString("\n")

  /** `sent` as the replay reads it: its calls (input, cache read, cost, estimate, the
    * messages its request held, its price per million written and read), its tool calls,
    * and each result of [[Floor]] or more with its lines, chunks, the call it answered,
    * what the coder said before it, and its lines pointed at.
    */
  def dump(sent: TurnSent, estimator: TokenEstimator, floor: Tokens = Floor): ujson.Obj = {
    val recorded = Stubbing.Recorded.of(sent)
    val calls = recorded.calls
    val last = calls.lastOption.map(_.request)
    val messages = last.fold(Vector.empty[Message])(_.messages)
    val pointed = last.fold(Map.empty[Int, Vector[(Int, Int)]])(r =>
      Referenced.pointedLines(r, recorded.answer)
    )
    val price = (s: Stubbing.Sent) =>
      recorded.pricing.fold(Stubbing.Price.AnthropicRatio)(p => Stubbing.Price.of(p.at(s.input)))
    val callsJson = calls.map { s =>
      val p = price(s)
      ujson.Obj(
        "input" -> Tokens.value(s.input).toDouble,
        "cacheRead" -> Tokens.value(s.cacheRead).toDouble,
        "cost" -> s.cost.fold[ujson.Value](ujson.Null)(c => c.toDouble),
        "estimate" -> Tokens.value(estimator.request(s.request)).toDouble,
        "messages" -> s.request.messages.size.toDouble,
        "write" -> p.write.toDouble,
        "read" -> p.read.toDouble
      )
    }
    val invocations = messages.zipWithIndex.flatMap {
      case (a: Message.Assistant, j) =>
        a.blocks.collect { case AssistantBlock.ToolCall(id, n, args) =>
          (j, id, n, args, said(a))
        }
      case _ => Vector.empty
    }
    val byId = invocations.map(c => c._2 -> c).toMap
    val results = messages.zipWithIndex.collect {
      case (r: Message.ToolResult, i)
          if Tokens.value(estimator.message(r)) >= Tokens.value(floor) =>
        val lines = r.content.linesIterator.toVector
        val call = byId.get(r.callId)
        ujson.Obj(
          "msg" -> i.toDouble,
          "call" -> ToolCallId.value(r.callId),
          "tool" -> call.fold("?")(_._3),
          "args" -> call.fold[ujson.Value](ujson.Null)(_._4),
          "said" -> call.fold("")(_._5),
          "readOnly" -> call.exists(c => recorded.readOnly.contains(c._3)),
          "error" -> r.isError,
          "estimate" -> Tokens.value(estimator.message(r)).toDouble,
          "lines" -> ujson.Arr.from(lines.map(ujson.Str(_))),
          "chunks" -> ujson.Obj.from(
            Sizes.map(size =>
              size.toString -> ujson.Arr.from(
                chunks(lines, size).map(c =>
                  ujson.Obj(
                    "from" -> c.from.toDouble,
                    "until" -> c.until.toDouble,
                    "context" -> c.context.fold[ujson.Value](ujson.Null)(ujson.Str(_))
                  )
                )
              )
            )
          ),
          "pointed" -> ujson.Arr.from(
            pointed.getOrElse(i, Vector.empty).map((k, j) => ujson.Arr(k.toDouble, j.toDouble))
          )
        )
    }
    ujson.Obj(
      "workflow" -> grit.core.id.WorkflowId.value(sent.workflow),
      "rates" -> TurnRates.described(TurnRates.of(sent)),
      "replyMsg" -> messages.size.toDouble,
      "own" -> recorded.own.toDouble,
      "calls" -> ujson.Arr.from(callsJson),
      "invocations" -> ujson.Arr.from(
        invocations.map((j, id, n, args, _) =>
          ujson
            .Obj("msg" -> j.toDouble, "call" -> ToolCallId.value(id), "tool" -> n, "args" -> args)
        )
      ),
      "results" -> ujson.Arr.from(results),
      "system" -> last.fold(0L)(r => Tokens.value(estimator.system(r.system))).toDouble,
      "tools" -> last.fold(0L)(r => Tokens.value(estimator.tools(r.tools))).toDouble,
      "fragments" -> ujson.Arr.from(
        sent.prompt.map(f =>
          ujson.Obj(
            "layer" -> f.layer.toString,
            "source" -> f.source,
            "tokens" -> Tokens.value(estimator.system(f.text)).toDouble,
            "head" -> f.text.linesIterator.find(_.trim.nonEmpty).getOrElse("").take(80)
          )
        )
      ),
      "msgs" -> ujson.Arr.from(messages.map {
        case m: Message.User =>
          ujson.Obj("role" -> "user", "tokens" -> Tokens.value(estimator.message(m)).toDouble)
        case a: Message.Assistant =>
          def chars(p: AssistantBlock => Boolean) =
            a.blocks.filter(p).map(_.toString.length).sum.toDouble
          ujson.Obj(
            "role" -> "assistant",
            "tokens" -> Tokens.value(estimator.message(a)).toDouble,
            "text" -> chars(_.isInstanceOf[AssistantBlock.Text]),
            "reasoning" -> chars(_.isInstanceOf[AssistantBlock.Reasoning]),
            "calls" -> chars(_.isInstanceOf[AssistantBlock.ToolCall])
          )
        case r: Message.ToolResult =>
          ujson.Obj(
            "role" -> "result",
            "call" -> ToolCallId.value(r.callId),
            "tokens" -> Tokens.value(estimator.message(r)).toDouble,
            "error" -> r.isError
          )
      })
    )
  }

  private given StateJson[ujson.Value] = StateJson.instance(v => v)

  /** The text a chunk is shown as: its enclosing line, then its lines. */
  private def shown(lines: Vector[String], c: ujson.Value): String = {
    val body = lines.slice(c("from").num.toInt, c("until").num.toInt).mkString("\n")
    c("context").strOpt.fold(body)(ctx => s"(inside: ${ctx.trim})\n$body")
  }

  /** Jev's probability for each chunk of `result` (a [[dump]] result) that it holds what the
    * call was made for, in one request; with the tokens it consumed and its milliseconds.
    */
  def judged(
      classifier: Classifier^,
      result: ujson.Value,
      size: Int
  ): Either[ClassifierError, ujson.Obj] = {
    val lines = result("lines").arr.map(_.str).toVector
    val chunks = result("chunks")(size.toString).arr.toVector
    val state = ujson.Obj(
      "call" -> s"${result("tool").str} ${ujson.write(result("args"))}",
      "intent" -> result("said").str.takeRight(1500),
      "chunks" -> ujson.Obj.from(
        chunks.zipWithIndex.map((c, n) => s"chunk ${n + 1}" -> ujson.Str(shown(lines, c)))
      )
    )
    val asks = chunks.indices
      .map(n =>
        Ask.yesNo[ujson.Value](
          s"The coder made the tool call in `call` for the reason in `intent`. Does `chunks`' " +
            s"\"chunk ${n + 1}\" hold lines the coder was looking for or will need to act on?",
          Some("it holds lines the call was made to find, or that the coder needs next"),
          Some("it holds nothing the call was made for")
        )
      )
      .toVector
    asks.headOption.toRight(ClassifierError.Unreadable("no chunks")).flatMap { first =>
      val started = System.nanoTime()
      classifier.ask(state, Ask.all(first, asks.drop(1))).map { a =>
        ujson.Obj(
          "probabilities" -> ujson.Arr.from(a.value.map(ujson.Num(_))),
          "input" -> Tokens.value(a.usage.input).toDouble,
          "ms" -> ((System.nanoTime() - started) / 1000000L).toDouble,
          "model" -> a.model
        )
      }
    }
  }

  /** A flash model's choice of the line ranges of `result` worth keeping verbatim, asked as
    * one request with no tools; its reply's text, cost and milliseconds.
    */
  def extracted(provider: Provider^, result: ujson.Value): Either[String, ujson.Obj] = {
    val lines = result("lines").arr.map(_.str).toVector
    val numbered = lines.zipWithIndex.map((l, k) => s"${k + 1}| $l").mkString("\n")
    val request = ModelRequest(
      system = "You trim a coding agent's tool results before they enter its context window. " +
        "Given the call, why the agent made it, and the result with each line numbered, reply " +
        "with only the line ranges worth keeping verbatim, as `a-b` pairs separated by commas " +
        "(e.g. `1-3, 40-62`): every line the agent was looking for or will need to edit, quote " +
        "or act on next, and the lines that locate them. Keep whole definitions the call asked " +
        "for. Nothing else in the reply.",
      messages = Vector(
        Message.User(
          s"<call>${result("tool").str} ${ujson.write(result("args"))}</call>\n" +
            s"<intent>${result("said").str.takeRight(1500)}</intent>\n<result>\n$numbered\n</result>"
        )
      )
    )
    val started = System.nanoTime()
    provider.complete(request).left.map(_.toString).map { a =>
      ujson.Obj(
        "reply" -> AssistantBlock.text(a.blocks),
        "input" -> Tokens.value(a.usage.input).toDouble,
        "output" -> Tokens.value(a.usage.output).toDouble,
        "cost" -> a.usage.costUsd.fold[ujson.Value](ujson.Null)(c => c.toDouble),
        "ms" -> ((System.nanoTime() - started) / 1000000L).toDouble,
        "model" -> a.model
      )
    }
  }
}
