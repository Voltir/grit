package grit.kit.run

import java.nio.charset.StandardCharsets
import java.time.{Duration, Instant}

import grit.core.id.{ConversationId, ToolCallId, TurnSeq}
import grit.core.message.{AssistantBlock, Message}
import grit.core.store.{Entry, Payload}
import grit.prose.words.Words
import grit.std.collect.Collect
import grit.turn.TurnCache

/** How a conversation's turns spent their rounds, for a person to read ([[Kit.runReport]]). */
object RunReport {

  /** A tool call as the model sent it: the tool's name and its arguments. */
  final case class Call(name: String, arguments: ujson.Value)

  /** One tool result: the tool whose call it answers, and its content's UTF-8 length in bytes. */
  final case class Result(tool: String, bytes: Int)

  /** One of a turn's rounds: its reply's tool calls, and when its model call started (`None`
    * when no start is recorded).
    */
  final case class Round(calls: Vector[Call], started: Option[Instant])

  /** One turn of the conversation, by its place in it, its rounds and its results. */
  final case class Turn(turnSeq: TurnSeq, rounds: Vector[Round], results: Vector[Result])

  object Turn {

    /** `turnSeq`'s rounds and results as its `entries` and `own` say: each [[grit.core.store.Payload.Exchange]]
      * in `entries`' order is a round, its calls the reply's, and `own` names the start of the
      * round it is keyed by (`None` when the step that asked that call recorded none). Each
      * [[grit.core.store.Payload.Result]] is a result of the tool whose call it answers; one no
      * round's call answers is left out.
      */
    def of(turnSeq: TurnSeq, entries: Vector[Entry], own: Vector[TurnCache.Own]): Turn = {
      val starts: Map[Int, Option[Instant]] = own.map(o => o.round -> o.started).toMap
      val payloads = entries.map(_.payload)
      val replies = payloads.collect { case Payload.Exchange(reply) => reply }
      val rounds = replies.zipWithIndex.map { (reply, index) =>
        Round(
          reply.blocks.collect { case AssistantBlock.ToolCall(_, name, arguments) =>
            Call(name, arguments)
          },
          starts.getOrElse(index, None)
        )
      }
      val names: Map[ToolCallId, String] = replies
        .flatMap(_.blocks.collect { case AssistantBlock.ToolCall(call, name, _) => call -> name })
        .toMap
      val results = payloads.collect {
        case Payload.Result(Message.ToolResult(call, content, _), _) =>
          names.get(call).map(name => Result(name, content.getBytes(StandardCharsets.UTF_8).length))
      }.flatten
      Turn(turnSeq, rounds, results)
    }
  }

  /** The report of `turns` of `conversation`, oldest first. Per turn: the rounds that called
    * tools; its tool calls, and how many of those rounds made more than one; per tool, its calls
    * and its results' UTF-8 bytes; each path `read` was asked for more than once, with its count;
    * the rounds before its first call of `edit` or `write`; and `run wait`, the time from the
    * start of each round that called `run` to the next round's model call, summed and printed as
    * a duration such as `1m 5s`, or `unknown` when a start is not recorded. A turn's last model
    * call, a plain reply, calls no tools and so records no round. Then the same over all turns.
    */
  def lines(conversation: ConversationId, turns: Vector[Turn]): Vector[String] = {
    val perTurn = turns.flatMap(turn =>
      head(s"turn ${TurnSeq.value(turn.turnSeq)}", Vector(turn)) +: facts(Vector(turn))
    )
    (s"conversation ${ConversationId.value(conversation)}" +: perTurn) ++
      (head("all turns", turns) +: facts(turns))
  }

  /** The tools, `read` paths, rounds before the first edit and `run` wait of `turns`, summed
    * over each of them as one, one line to a fact.
    */
  private def facts(turns: Vector[Turn]): Vector[String] = {
    val calls = turns.flatMap(_.rounds.flatMap(_.calls))
    val results = turns.flatMap(_.results)
    val tools = (calls.map(_.name) ++ results.map(_.tool)).distinct
    val toolLines = tools.map { tool =>
      val made = calls.count(_.name == tool)
      val bytes = results.filter(_.tool == tool).map(_.bytes).sum
      s"  tool $tool · ${Words.counted(made, "call")} · ${Words.counted(bytes, "byte")}"
    }
    val reads = calls.filter(_.name == "read").flatMap(path)
    val pathLines = Collect.counted(reads).collect {
      case (read, times) if times > 1 =>
        s"  read $read · ${Words.counted(times, "time")}"
    }
    val editLine =
      if (turns.forall(firstEdit(_).isEmpty)) Vector("  no edit or write")
      else Vector(s"  rounds before first edit: ${turns.flatMap(firstEdit).sum}")
    val waits = turns.map(waited)
    val waitLine =
      if (waits.contains(None)) "  run wait: unknown"
      else s"  run wait: ${CacheReport.duration(Duration.ofSeconds(waits.flatten.sum))}"
    toolLines ++ pathLines ++ editLine ++ Vector(waitLine)
  }

  /** What `label` names of `turns`: its rounds that called tools, its calls, and the rounds that
    * made more than one.
    */
  private def head(label: String, turns: Vector[Turn]): String = {
    val rounds = turns.flatMap(_.rounds)
    s"$label · ${Words.counted(rounds.size, "round")} with tool calls · " +
      s"${Words.counted(rounds.map(_.calls.size).sum, "call")} · " +
      s"${Words.counted(rounds.count(_.calls.size > 1), "round")} with more than one"
  }

  /** The index of `turn`'s first round that called `edit` or `write`; `None` when none did. */
  private def firstEdit(turn: Turn): Option[Int] =
    turn.rounds.zipWithIndex.collectFirst {
      case (round, index) if round.calls.exists(c => c.name == "edit" || c.name == "write") =>
        index
    }

  /** The `path` argument of `call`, when it sent one that reads as a string. */
  private def path(call: Call): Option[String] = call.arguments match {
    case sent: ujson.Obj => sent.value.collectFirst { case ("path", ujson.Str(path)) => path }
    case _ => None
  }

  /** What the rounds of `turn` that called `run` waited on the next model call, summed: `None`
    * when one of those starts was not recorded.
    */
  private def waited(turn: Turn): Option[Long] = {
    val pairs =
      turn.rounds.zip(turn.rounds.drop(1)).filter((from, _) => from.calls.exists(_.name == "run"))
    if (pairs.exists((from, to) => from.started.isEmpty || to.started.isEmpty)) None
    else
      Some(
        pairs
          .flatMap((from, to) =>
            for {
              began <- from.started
              next <- to.started
            } yield math.max(0L, Duration.between(began, next).getSeconds)
          )
          .sum
      )
  }
}
