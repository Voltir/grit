package grit.core.store

import grit.core.agenda.AgendaJson
import grit.core.host.Argv
import grit.core.id.{
  AgentType,
  ConversationId,
  DocumentVersionId,
  EntryId,
  EntrySeq,
  PeriodSeq,
  PieceId,
  Sha256,
  ToolCallId,
  TurnRef,
  TurnSeq
}
import grit.core.message.{AssistantBlock, Message, SpendCap, StopReason, Tokens, Usage}
import grit.core.model.CatalogJson
import grit.core.occasion.{OccasionBrief, OccasionKey}
import grit.core.period.{CloseReason, ClosingJson, Probability}
import grit.core.place.Place
import grit.std.either.Traversal.traverse

/** The stored JSON form of a [[Payload]]. Written by hand, not derived: it is
  * persisted data, so a rename in Scala must not change it, and reading it is
  * total. (upickle's derivation also cannot see through capture checking's
  * inferred-type annotations.)
  */
object PayloadJson {

  def write(p: Payload): ujson.Value = p match {
    case Payload.Message(m) => ujson.Obj("kind" -> "message", "message" -> message(m))
    case Payload.Heard(text) => ujson.Obj("kind" -> "heard", "text" -> text)
    case Payload.Posted(text) => ujson.Obj("kind" -> "posted", "text" -> text)
    case Payload.Continuation(task, turn, reason, checkout, waiter) =>
      val o =
        ujson.Obj("kind" -> "continuation", "task" -> TurnSeq.value(task).toDouble, "turn" -> turn)
      reason match {
        case WentOn.AtLimit => ()
        case WentOn.Unpushed => o("reason") = ujson.Obj("kind" -> "unpushed")
        case WentOn.Unopened => o("reason") = ujson.Obj("kind" -> "unopened")
        case f: WentOn.CheckFailed => o("reason") = writeCheckFailed(f)
        case f: WentOn.Findings =>
          o("reason") = ujson.Obj("kind" -> "findings", "text" -> f.text)
      }
      if (!checkout.isEmpty) o("checkout") = writeCheckout(checkout)
      waiter.foreach(w => o("waiter") = writeTurnRef(w))
      o
    case Payload.Occasion(brief, about, key) =>
      ujson.Obj(
        "kind" -> "occasion",
        "brief" -> OccasionBrief.value(brief),
        "about" -> ujson.Num(DocumentVersionId.value(about).toDouble),
        "key" -> OccasionKey.value(key)
      )
    case Payload.Spawn(agent, brief, spendCap, check) =>
      val o = ujson.Obj(
        "kind" -> "spawn",
        "agent" -> AgentType.value(agent),
        "brief" -> brief,
        "spendCap" -> spendCap.usd.bigDecimal.toPlainString
      )
      check.foreach(c => o("check") = writeArgv(c))
      o
    case Payload.Summary(text) => ujson.Obj("kind" -> "summary", "text" -> text)
    case Payload.Query(text) => ujson.Obj("kind" -> "query", "text" -> text)
    case Payload.Window(entries, recalled, nearby, documents, pieces, carry, brief, digest, task) =>
      val o = ujson.Obj(
        "kind" -> "window",
        "entries" -> writeSeqs(entries),
        "recalled" -> ujson.Arr.from(recalled.map(t => ujson.Num(TurnSeq.value(t).toDouble)))
      )
      // Each written only when there are any.
      if (nearby.nonEmpty) o("nearby") = ujson.Arr.from(nearby.map(writeNearby))
      if (documents.nonEmpty) o("documents") = writeVersions(documents)
      if (pieces.nonEmpty)
        o("pieces") = ujson.Arr.from(pieces.map { (p, more) =>
          ujson.Obj(
            "id" -> ujson.Num(PieceId.value(p).toDouble),
            "more" -> ujson.Num(more.toDouble)
          )
        })
      carry.foreach { c =>
        val kept = ujson.Obj()
        c.after.foreach(a => kept("after") = EntryId.value(a))
        kept("cost") = ujson.Num(Tokens.value(c.cost).toDouble)
        c.dated.foreach(d => kept("dated") = d)
        c.tag.foreach(t => kept("tag") = t)
        o("carry") = kept
      }
      brief.foreach(b => o("brief") = ujson.Num(DocumentVersionId.value(b).toDouble))
      digest.foreach(d => o("digest") = d)
      task.foreach(t => o("task") = ujson.Num(EntrySeq.value(t).toDouble))
      o
    // "topic" is the agenda's kind from before its rename.
    case Payload.Agenda(events) =>
      ujson.Obj("kind" -> "topic", "events" -> ujson.Arr.from(events.map(AgendaJson.write)))
    case Payload.Exchange(reply) => ujson.Obj("kind" -> "exchange", "message" -> message(reply))
    case Payload.Prefix(messages, digest, pair) =>
      val o = ujson.Obj("kind" -> "prefix", "messages" -> messages, "digest" -> digest.hex)
      // Absent for a prefix kept before pairs were, as it was then.
      pair.foreach(p => o("pair") = CatalogJson.writeRef(p))
      o
    case Payload.Draft(reply) => ujson.Obj("kind" -> "draft", "message" -> message(reply))
    case Payload.Result(result, shown) =>
      ujson.Obj("kind" -> "exchange", "message" -> message(result), "shown" -> shown)
    case Payload.Attempt(call) => ujson.Obj("kind" -> "attempt", "call" -> ToolCallId.value(call))
    case Payload.Declined(call, reason) =>
      ujson.Obj("kind" -> "declined", "call" -> ToolCallId.value(call), "reason" -> reason)
    case Payload.Ask(call, shown, until) =>
      val o = ujson.Obj("kind" -> "ask", "call" -> ToolCallId.value(call), "shown" -> shown)
      until.foreach(u => o("until") = u.toString)
      o
    case Payload.Closed(period, reason, closing) =>
      val o = ujson.Obj(
        "kind" -> "closed",
        "period" -> PeriodSeq.value(period).toDouble,
        "reason" -> reasonName(reason)
      )
      reasonConfidence(reason).foreach(c => o("confidence") = c)
      o("closing") = ClosingJson.write(closing)
      o
  }

  /** The stored name of a [[CloseReason]]: the same in a closing entry, a period's row and a
    * close's journal.
    */
  def reasonName(reason: CloseReason): String = reason match {
    case CloseReason.Resolved(_) => "resolved"
    case CloseReason.Lapsed => "lapsed"
    case CloseReason.Unearned => "unearned"
    case CloseReason.Ran => "ran"
    case CloseReason.Rolled => "rolled"
  }

  /** A resolved reason's confidence, stored beside its name; `None` for any other. */
  def reasonConfidence(reason: CloseReason): Option[Double] = reason match {
    case CloseReason.Resolved(c) => Some(Probability.value(c))
    case CloseReason.Lapsed | CloseReason.Unearned | CloseReason.Ran | CloseReason.Rolled => None
  }

  /** The [[CloseReason]] stored as `name` with `confidence`, or why it is none: an unknown
    * name, a resolved one without a confidence in [0, 1], or a lapsed, unearned, ran or rolled
    * one with a confidence.
    */
  def readReason(name: String, confidence: Option[Double]): Either[String, CloseReason] =
    (name, confidence) match {
      case ("resolved", Some(c)) =>
        Probability
          .of(c)
          .map(CloseReason.Resolved(_))
          .toRight(s"confidence $c is not a probability")
      case ("resolved", None) => Left("a resolved close has no confidence")
      case ("lapsed", None) => Right(CloseReason.Lapsed)
      case ("lapsed", Some(_)) => Left("a lapsed close has a confidence")
      case ("unearned", None) => Right(CloseReason.Unearned)
      case ("unearned", Some(_)) => Left("an unearned close has a confidence")
      case ("ran", None) => Right(CloseReason.Ran)
      case ("ran", Some(_)) => Left("a ran close has a confidence")
      case ("rolled", None) => Right(CloseReason.Rolled)
      case ("rolled", Some(_)) => Left("a rolled close has a confidence")
      case (other, _) => Left(s"unknown close reason: $other")
    }

  /** The payload `v` encodes, or why it encodes none. An [[Payload.Exchange]] and a
    * [[Payload.Result]] share the kind `exchange`, told apart by their message's role, so
    * rows written before they were two cases read as before. A result kept before calls
    * were shown has no `shown`, and reads with its call's id in its place.
    */
  def read(v: ujson.Value): Either[String, Payload] =
    for {
      o <- obj(v)
      kind <- str(o, "kind")
      p <- kind match {
        case "message" => field(o, "message").flatMap(readMessage).map(Payload.Message(_))
        case "heard" => str(o, "text").map(Payload.Heard(_))
        case "posted" => str(o, "text").map(Payload.Posted(_))
        case "continuation" =>
          for {
            task <- long(o, "task")
            turn <- long(o, "turn").filterOrElse(_ >= 2, "a continuation's turn is 2 or more")
            reason <- o.value.get("reason").fold(Right(WentOn.AtLimit))(readWentOn)
            checkout <- o.value.get("checkout").fold(Right(CheckoutState.Unread))(readCheckout)
            waiter <- o.value.get("waiter").fold(Right(None))(readTurnRef(_).map(Some(_)))
          } yield Payload.Continuation(TurnSeq(task), turn.toInt, reason, checkout, waiter)
        case "occasion" =>
          for {
            brief <- str(o, "brief").flatMap(OccasionBrief.read)
            about <- long(o, "about").flatMap(
              DocumentVersionId.of(_).toRight("a document version is a whole number from 1")
            )
            key <- str(o, "key").flatMap(k => OccasionKey.of(k).toRight(s"no occasion's key is $k"))
          } yield Payload.Occasion(brief, about, key)
        case "spawn" =>
          for {
            agent <- str(o, "agent").flatMap(AgentType.of)
            brief <- str(o, "brief")
            usd <- str(o, "spendCap").flatMap(c =>
              scala.util.Try(BigDecimal(c)).toOption.toRight(s"a spend cap is a number: $c")
            )
            spendCap <- SpendCap.of(usd)
            check <- o.value.get("check").fold(Right(None))(readArgv(_).map(Some(_)))
          } yield Payload.Spawn(agent, brief, spendCap, check)
        case "summary" => str(o, "text").map(Payload.Summary(_))
        case "query" => str(o, "text").map(Payload.Query(_))
        case "window" =>
          for {
            entries <- field(o, "entries").flatMap(readSeqs)
            recalled <- arr(o, "recalled").flatMap(traverse(_) {
              case ujson.Num(n) if n.isWhole && n >= 0 => Right(TurnSeq(n.toLong))
              case _ => Left("a recalled turn is not a non-negative whole number")
            })
            nearby <-
              if (o.value.contains("nearby")) arr(o, "nearby").flatMap(traverse(_)(readNearby))
              else Right(Vector.empty)
            documents <- o.value.get("documents").fold(Right(Vector.empty))(readVersions)
            pieces <- o.value.get("pieces").fold(Right(Vector.empty))(readPieces)
            carry <- o.value.get("carry").fold(Right(None))(readCarry(_).map(Some(_)))
            brief <- o.value.get("brief").fold(Right(Vector.empty))(v => readVersions(ujson.Arr(v)))
            digest <-
              if (o.value.contains("digest")) str(o, "digest").map(Some(_)) else Right(None)
            task <- o.value.get("task").fold(Right(None))(seq(_).map(Some(_)))
          } yield Payload.Window(
            entries,
            recalled,
            nearby,
            documents,
            pieces,
            carry,
            brief.headOption,
            digest,
            task
          )
        case "prefix" =>
          for {
            messages <- long(o, "messages")
            digest <- str(o, "digest").flatMap(d => Sha256.read(d).toRight(s"$d is not a digest"))
            pair <- o.value
              .get("pair")
              .fold(Right(None))(CatalogJson.readRef(_, "pair").map(Some(_)))
          } yield Payload.Prefix(messages.toInt, digest, pair)
        case "topic" =>
          arr(o, "events").flatMap(traverse(_)(AgendaJson.read)).map(Payload.Agenda(_))
        case "exchange" =>
          field(o, "message").flatMap(readMessage).flatMap {
            case reply: Message.Assistant => Right(Payload.Exchange(reply))
            case result: Message.ToolResult =>
              o.value.get("shown") match {
                case None => Right(Payload.Result(result, ToolCallId.value(result.callId)))
                case Some(ujson.Str(shown)) => Right(Payload.Result(result, shown))
                case Some(_) => Left("shown is not a string")
              }
            case Message.User(_) => Left("an exchange holds no user message")
          }
        case "draft" =>
          field(o, "message").flatMap(readMessage).flatMap {
            case reply: Message.Assistant => Right(Payload.Draft(reply))
            case _ => Left("a draft holds an assistant's message")
          }
        case "attempt" => str(o, "call").map(c => Payload.Attempt(ToolCallId(c)))
        case "declined" =>
          for {
            call <- str(o, "call")
            reason <- str(o, "reason")
          } yield Payload.Declined(ToolCallId(call), reason)
        case "ask" =>
          for {
            call <- str(o, "call")
            shown <- str(o, "shown")
            until <-
              if (o.value.contains("until")) str(o, "until").flatMap(instant).map(Some(_))
              else Right(None)
          } yield Payload.Ask(ToolCallId(call), shown, until)
        case "closed" =>
          for {
            n <- long(o, "period")
            period <- PeriodSeq.of(n).toRight(s"period $n is below the first")
            name <- str(o, "reason")
            confidence <- o.value.get("confidence") match {
              case None => Right(None)
              case Some(ujson.Num(c)) => Right(Some(c))
              case Some(_) => Left("confidence is not a number")
            }
            reason <- readReason(name, confidence)
            closing <- field(o, "closing").flatMap(ClosingJson.read)
          } yield Payload.Closed(period, reason, closing)
        case other => Left(s"unknown payload kind: $other")
      }
    } yield p

  /** `m` as an entry stores it, every block and its replay included. */
  def writeMessage(m: Message): ujson.Value = message(m)

  private def message(m: Message): ujson.Value = m match {
    case Message.User(text) => ujson.Obj("role" -> "user", "text" -> text)
    case Message.Assistant(blocks, stop, usage, model, upstream) =>
      val base = ujson.Obj(
        "role" -> "assistant",
        "blocks" -> ujson.Arr.from(blocks.map(block)),
        "usage" -> writeUsage(usage),
        "model" -> model
      )
      upstream.foreach(u => base("upstream") = u)
      stop match {
        case StopReason.EndTurn => base("stop") = "end_turn"
        case StopReason.ToolUse => base("stop") = "tool_use"
        case StopReason.MaxTokens => base("stop") = "max_tokens"
        case StopReason.ContentFilter => base("stop") = "content_filter"
        case StopReason.Other(raw) => base("stop") = "other"; base("stopRaw") = raw
      }
      base
    case Message.ToolResult(callId, content, isError) =>
      ujson.Obj(
        "role" -> "tool_result",
        "callId" -> ToolCallId.value(callId),
        "content" -> content,
        "isError" -> isError
      )
  }

  private def block(b: AssistantBlock): ujson.Value = b match {
    case AssistantBlock.Text(text) => ujson.Obj("type" -> "text", "text" -> text)
    case AssistantBlock.Reasoning(text, replay) =>
      val o = ujson.Obj("type" -> "reasoning", "text" -> text)
      replay.foreach(r => o("replay") = r)
      o
    case AssistantBlock.ToolCall(id, name, arguments) =>
      ujson.Obj(
        "type" -> "tool_call",
        "id" -> ToolCallId.value(id),
        "name" -> name,
        "arguments" -> arguments
      )
  }

  /** A [[Usage]] in the stored form; the cost is a string so the provider's decimal
    * survives exactly. Cache reads are stored as `cachedInput`, and cache writes only when
    * there are some, and thinking only when reported, so a usage stored before either was kept
    * re-encodes as it was.
    */
  def writeUsage(u: Usage): ujson.Value = {
    val o = ujson.Obj(
      "input" -> Tokens.value(u.input).toDouble,
      "output" -> Tokens.value(u.output).toDouble,
      "cachedInput" -> Tokens.value(u.cacheRead).toDouble
    )
    if (Tokens.value(u.cacheWrite) != 0) o("cacheWrite") = Tokens.value(u.cacheWrite).toDouble
    u.costUsd.foreach(c => o("costUsd") = c.toString)
    u.thinking.foreach(t => o("thinking") = Tokens.value(t).toDouble)
    o
  }

  private def readMessage(v: ujson.Value): Either[String, Message] =
    for {
      o <- obj(v)
      role <- str(o, "role")
      m <- role match {
        case "user" => str(o, "text").map(Message.User(_))
        case "assistant" =>
          for {
            blocks <- arr(o, "blocks").flatMap(traverse(_)(readBlock))
            stop <- readStop(o)
            usage <- field(o, "usage").flatMap(readUsage)
            model <- str(o, "model")
            upstream <- o.value.get("upstream") match {
              case None => Right(None)
              case Some(u) => u.strOpt.map(Some(_)).toRight("upstream is not text")
            }
          } yield Message.Assistant(blocks, stop, usage, model, upstream)
        case "tool_result" =>
          for {
            callId <- str(o, "callId")
            content <- str(o, "content")
            isError <- bool(o, "isError")
          } yield Message.ToolResult(ToolCallId(callId), content, isError)
        case other => Left(s"unknown message role: $other")
      }
    } yield m

  private def readBlock(v: ujson.Value): Either[String, AssistantBlock] =
    for {
      o <- obj(v)
      tpe <- str(o, "type")
      b <- tpe match {
        case "text" => str(o, "text").map(AssistantBlock.Text(_))
        case "reasoning" =>
          str(o, "text").map(AssistantBlock.Reasoning(_, o.value.get("replay")))
        case "tool_call" =>
          for {
            id <- str(o, "id")
            name <- str(o, "name")
            arguments <- field(o, "arguments")
          } yield AssistantBlock.ToolCall(ToolCallId(id), name, arguments)
        case other => Left(s"unknown block type: $other")
      }
    } yield b

  private def readStop(o: ujson.Obj): Either[String, StopReason] =
    str(o, "stop").flatMap {
      case "end_turn" => Right(StopReason.EndTurn)
      case "tool_use" => Right(StopReason.ToolUse)
      case "max_tokens" => Right(StopReason.MaxTokens)
      case "content_filter" => Right(StopReason.ContentFilter)
      case "other" => str(o, "stopRaw").map(StopReason.Other(_))
      case other => Left(s"unknown stop reason: $other")
    }

  /** The [[Usage]] `v` encodes in [[writeUsage]]'s form, or why it encodes none; no cache
    * writes when it names none, and its thinking not reported when it names none.
    */
  def readUsage(v: ujson.Value): Either[String, Usage] =
    for {
      o <- obj(v)
      input <- long(o, "input")
      output <- long(o, "output")
      cached <- long(o, "cachedInput")
      written <- if (o.value.contains("cacheWrite")) long(o, "cacheWrite") else Right(0L)
      cost <- o.value.get("costUsd") match {
        case None => Right(None)
        case Some(ujson.Str(s)) =>
          scala.util.Try(BigDecimal(s)).toOption.map(Some(_)).toRight(s"bad costUsd: $s")
        case Some(_) => Left("costUsd is not a string")
      }
      thinking <-
        if (o.value.contains("thinking")) long(o, "thinking").map(t => Some(Tokens(t)))
        else Right(None)
    } yield Usage(Tokens(input), Tokens(output), Tokens(cached), cost, Tokens(written), thinking)

  /** A nearby section's stored form: its conversation, its place as written, and an open
    * one's `entries`, a strand's `entries` marked `"strand": true`, an asked one's `entries`
    * marked `"asked": true`, or a closed one's `closing`; each entry as its seq.
    */
  def writeNearby(n: Nearby): ujson.Value =
    n match {
      case Nearby.Open(c, place, entries) =>
        ujson.Obj(
          "conversation" -> ConversationId.value(c),
          "place" -> place.written,
          "entries" -> writeSeqs(entries)
        )
      case Nearby.Closed(c, place, closing) =>
        ujson.Obj(
          "conversation" -> ConversationId.value(c),
          "place" -> place.written,
          "closing" -> ujson.Num(EntrySeq.value(closing).toDouble)
        )
      case Nearby.Along(c, place, entries) =>
        ujson.Obj(
          "conversation" -> ConversationId.value(c),
          "place" -> place.written,
          "entries" -> writeSeqs(entries),
          "strand" -> true
        )
      case Nearby.Asked(c, place, entries) =>
        ujson.Obj(
          "conversation" -> ConversationId.value(c),
          "place" -> place.written,
          "entries" -> writeSeqs(entries),
          "asked" -> true
        )
    }

  /** The nearby section `v` stores ([[writeNearby]]'s form), or why none. */
  def readNearby(v: ujson.Value): Either[String, Nearby] =
    for {
      o <- obj(v)
      c <- str(o, "conversation")
      written <- str(o, "place")
      place <- Place.read(written)
      section <-
        if (o.value.contains("closing"))
          field(o, "closing").flatMap(seq).map(k => Nearby.Closed(ConversationId(c), place, k))
        else
          field(o, "entries")
            .flatMap(readSeqs)
            .map(ids =>
              // An open section has no mark.
              if (o.value.get("strand").contains(ujson.True))
                Nearby.Along(ConversationId(c), place, ids)
              else if (o.value.get("asked").contains(ujson.True))
                Nearby.Asked(ConversationId(c), place, ids)
              else Nearby.Open(ConversationId(c), place, ids)
            )
    } yield section

  /** Entry seqs' stored form: an array of numbers, in the order given. */
  def writeSeqs(entries: Vector[EntrySeq]): ujson.Value =
    ujson.Arr.from(entries.map(e => ujson.Num(EntrySeq.value(e).toDouble)))

  /** The entry seqs `v` stores ([[writeSeqs]]' form), or why none. */
  def readSeqs(v: ujson.Value): Either[String, Vector[EntrySeq]] =
    v match {
      case ujson.Arr(items) => traverse(items.toVector)(seq)
      case _ => Left("entry seqs are not an array")
    }

  /** Document versions' stored form: an array of numbers, in the order given. */
  def writeVersions(versions: Vector[DocumentVersionId]): ujson.Value =
    ujson.Arr.from(versions.map(v => ujson.Num(DocumentVersionId.value(v).toDouble)))

  /** The document versions `v` stores ([[writeVersions]]' form), or why none. */
  def readVersions(v: ujson.Value): Either[String, Vector[DocumentVersionId]] =
    v match {
      case ujson.Arr(items) =>
        traverse(items.toVector) {
          case ujson.Num(n) if n.isWhole =>
            DocumentVersionId.of(n.toLong).toRight("a document version is a whole number from 1")
          case _ => Left("a document version is a whole number from 1")
        }
      case _ => Left("document versions are not an array")
    }

  /** The pieces `v` stores, each by id with its count of further matches, or why none. */
  private def readPieces(v: ujson.Value): Either[String, Vector[(PieceId, Int)]] =
    v match {
      case ujson.Arr(items) =>
        traverse(items.toVector) {
          case o: ujson.Obj =>
            for {
              id <- o.value.get("id") match {
                case Some(ujson.Num(n)) if n.isWhole =>
                  PieceId.of(n.toLong).toRight("a piece's id is a whole number from 1")
                case _ => Left("a piece's id is a whole number from 1")
              }
              more <- o.value.get("more") match {
                case Some(ujson.Num(n)) if n.isWhole && n >= 0 => Right(n.toInt)
                case _ => Left("a piece's more is a whole number from 0")
              }
            } yield (id, more)
          case _ => Left("a piece is not an object")
        }
      case _ => Left("pieces are not an array")
    }

  private def seq(v: ujson.Value): Either[String, EntrySeq] = v match {
    case ujson.Num(n) if n.isWhole && n >= 0 => Right(EntrySeq(n.toLong))
    case _ => Left("an entry seq is not a non-negative whole number")
  }

  /** A window record's [[Payload.Carry]]: `after`, `dated` and `tag` only when there are any. */
  /** A continuation's reason; a row written with none is [[WentOn.AtLimit]]. */
  private def readWentOn(v: ujson.Value): Either[String, WentOn] =
    for {
      o <- obj(v)
      kind <- str(o, "kind")
      reason <- kind match {
        case "check-failed" => readCheckFailed(v)
        case "unpushed" => Right(WentOn.Unpushed)
        case "unopened" => Right(WentOn.Unopened)
        case "findings" => str(o, "text").flatMap(WentOn.Findings.of)
        case other => Left(s"unknown continuation reason: $other")
      }
    } yield reason

  /** A failed check as a continuation's reason stores it: its exit only when it has one. */
  def writeCheckFailed(f: WentOn.CheckFailed): ujson.Obj = {
    val r = ujson.Obj("kind" -> "check-failed", "command" -> f.command.text)
    f.exit.foreach(e => r("exit") = e)
    r("tail") = f.tail
    r
  }

  /** [[writeCheckFailed]]'s form read back, or why it is none. */
  def readCheckFailed(v: ujson.Value): Either[String, WentOn.CheckFailed] =
    for {
      o <- obj(v)
      command <- str(o, "command").flatMap(WentOn.Command.of)
      exit <- o.value.get("exit") match {
        case None => Right(None)
        case Some(ujson.Num(n)) if n.isWhole && n.isValidInt => Right(Some(n.toInt))
        case Some(_) => Left("exit is not a whole number")
      }
      tail <- str(o, "tail")
      failed <- WentOn.CheckFailed.read(command, exit, tail)
    } yield failed

  /** A diff as a continuation's checkout stores it. */
  def writeDiff(d: CheckoutState.Diff): ujson.Obj =
    ujson.Obj(
      "base" -> d.base,
      "stat" -> d.stat,
      "untracked" -> ujson.Arr.from(d.untracked.map(ujson.Str(_))),
      "more" -> d.more
    )

  /** [[writeDiff]]'s form read back, each piece cut to its bound again, or why it is none. */
  def readDiff(v: ujson.Value): Either[String, CheckoutState.Diff] =
    for {
      d <- obj(v)
      base <- str(d, "base")
      stat <- str(d, "stat")
      untracked <- arr(d, "untracked").flatMap(traverse(_) {
        case ujson.Str(s) => Right(s)
        case _ => Left("an untracked file is not a string")
      })
      more <- long(d, "more")
    } yield CheckoutState.Diff.of(base, stat, untracked, more.toInt)

  /** A command as its words, its program first. */
  def writeArgv(a: Argv): ujson.Arr = ujson.Arr.from((a.program :: a.args).map(ujson.Str(_)))

  /** [[writeArgv]]'s form read back, or why it is none: not words, or no command
    * ([[Argv.of]]).
    */
  def readArgv(v: ujson.Value): Either[String, Argv] =
    v match {
      case ujson.Arr(items) =>
        traverse(items.toVector) {
          case ujson.Str(s) => Right(s)
          case _ => Left("a command's word is not a string")
        }.flatMap {
          case program +: args => Argv.of(program, args*)
          case _ => Left("a command has no words")
        }
      case _ => Left("a command is not an array of words")
    }

  /** `{"passed":true}`, `{"failed":f}` ([[writeCheckFailed]]) or `{"unrun":why}`. */
  def writeAcceptance(a: Acceptance): ujson.Obj = a match {
    case Acceptance.Passed => ujson.Obj("passed" -> true)
    case Acceptance.Failed(f) => ujson.Obj("failed" -> writeCheckFailed(f))
    case Acceptance.Unrun(why) => ujson.Obj("unrun" -> why)
  }

  /** [[writeAcceptance]]'s form read back, or why it is none. */
  def readAcceptance(v: ujson.Value): Either[String, Acceptance] =
    obj(v).flatMap { o =>
      o.value.get("failed") match {
        case Some(f) => readCheckFailed(f).map(Acceptance.Failed(_))
        case None if o.value.contains("unrun") => str(o, "unrun").map(Acceptance.Unrun(_))
        case None => bool(o, "passed").map(_ => Acceptance.Passed)
      }
    }

  /** A turn as its conversation's id and its sequence, `{"conversation":…,"turn":…}`. */
  private def writeTurnRef(turn: TurnRef): ujson.Obj =
    ujson.Obj(
      "conversation" -> ConversationId.value(turn.conversationId),
      "turn" -> TurnSeq.value(turn.turnSeq).toDouble
    )

  /** [[writeTurnRef]]'s form read back, or why it names no turn: no conversation's id, or no
    * sequence.
    */
  private def readTurnRef(v: ujson.Value): Either[String, TurnRef] =
    for {
      o <- obj(v)
      conversation <- str(o, "conversation")
        .filterOrElse(_.nonEmpty, "a turn names no conversation")
      turn <- long(o, "turn")
    } yield TurnRef(ConversationId(conversation), TurnSeq(turn))

  /** What a continuation read of its checkout: each piece only when read, a failed command's
    * exit only when it has one.
    */
  private def writeCheckout(checkout: CheckoutState): ujson.Obj = {
    val o = ujson.Obj()
    checkout.diff.foreach(d => o("diff") = writeDiff(d))
    checkout.failed.foreach { f =>
      val r = ujson.Obj("command" -> f.command)
      f.exit.foreach(e => r("exit") = e)
      r("lines") = f.lines
      o("failed") = r
    }
    o
  }

  /** What a continuation read of its checkout, each piece cut to its bound again; a row written
    * with none read nothing.
    */
  private def readCheckout(v: ujson.Value): Either[String, CheckoutState] =
    for {
      o <- obj(v)
      diff <- o.value.get("diff").fold(Right(None))(readDiff(_).map(Some(_)))
      failed <- o.value.get("failed").fold(Right(None)) { f =>
        for {
          f <- obj(f)
          command <- str(f, "command")
          exit <- f.value.get("exit") match {
            case None => Right(None)
            case Some(ujson.Num(n)) if n.isWhole && n.isValidInt => Right(Some(n.toInt))
            case Some(_) => Left("exit is not a whole number")
          }
          lines <- str(f, "lines")
        } yield Some(CheckoutState.Failed.of(command, exit, lines))
      }
    } yield CheckoutState(diff, failed)

  private def readCarry(v: ujson.Value): Either[String, Payload.Carry] = {
    def text(o: ujson.Obj, key: String): Either[String, Option[String]] =
      if (o.value.contains(key)) str(o, key).map(Some(_)) else Right(None)
    for {
      o <- obj(v)
      after <- text(o, "after")
      cost <- long(o, "cost")
      dated <- text(o, "dated")
      tag <- text(o, "tag")
    } yield Payload.Carry(after.map(EntryId(_)), Tokens(cost), dated, tag)
  }

  private def obj(v: ujson.Value): Either[String, ujson.Obj] = v match {
    case o: ujson.Obj => Right(o)
    case _ => Left("expected an object")
  }

  private def field(o: ujson.Obj, key: String): Either[String, ujson.Value] =
    o.value.get(key).toRight(s"missing field: $key")

  private def str(o: ujson.Obj, key: String): Either[String, String] =
    field(o, key).flatMap {
      case ujson.Str(s) => Right(s)
      case _ => Left(s"$key is not a string")
    }

  private def instant(text: String): Either[String, java.time.Instant] =
    scala.util
      .Try(java.time.Instant.parse(text))
      .toOption
      .toRight(s"$text is not an instant")

  private def bool(o: ujson.Obj, key: String): Either[String, Boolean] =
    field(o, key).flatMap {
      case ujson.Bool(b) => Right(b)
      case _ => Left(s"$key is not a boolean")
    }

  private def long(o: ujson.Obj, key: String): Either[String, Long] =
    field(o, key).flatMap {
      case ujson.Num(n) if n.isWhole && n >= 0 => Right(n.toLong)
      case _ => Left(s"$key is not a non-negative whole number")
    }

  private def arr(o: ujson.Obj, key: String): Either[String, Vector[ujson.Value]] =
    field(o, key).flatMap {
      case ujson.Arr(items) => Right(items.toVector)
      case _ => Left(s"$key is not an array")
    }

}
