package grit.turn

import scala.concurrent.duration.DurationInt

import grit.assembly.estimate.CharEstimate
import grit.core.agenda.{Agenda, Placement}
import grit.core.approval.Approval
import grit.core.context.Shown
import grit.core.durable.InMemoryDurable
import grit.core.id.{EntryId, TestCallSlots, ToolCallId, TurnRef}
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.provider.{ModelRequest, ProviderError, ToolUse}
import grit.core.store.{Entry, InMemoryEntryStore, InMemoryUsageLedger, Payload, Speakers}
import grit.core.tool.{Args, Believed, Field, Gate, Hosted, Outcome, ToolName, ToolSpec, Toolbox}
import grit.dbos.sql.TestTx
import grit.models.StubProvider

import utest.*
import TurnFixtures.Scripted

/** The tool loop inside the durable turn ([[TurnLoop]]), over core's in-memory
  * durability and store: which steps it records, what each model call is shown, what the
  * store keeps, and what a crash in a tool's step runs again.
  */
object TurnLoopTurnTests extends TestSuite {
  import TurnFixtures.*

  private val usage = Usage(Tokens(10), Tokens(2), Tokens.Zero, Some(BigDecimal("0.001")))

  private def calling(text: String, calls: (String, String, String)*): Message.Assistant =
    Message.Assistant(
      Vector(AssistantBlock.Text(text)).filter(_ => text.nonEmpty) ++ calls.map((id, name, p) =>
        AssistantBlock.ToolCall(ToolCallId(id), name, ujson.Obj("path" -> p))
      ),
      if (calls.isEmpty) StopReason.EndTurn else StopReason.ToolUse,
      usage,
      "m"
    )

  private val files = Map("a.txt" -> "alpha", "b.txt" -> "beta", "c.txt" -> "gamma")

  /** `said` answered in one turn with the loop offered `peek` and `poke` over `ws`,
    * `provider` answering, entries kept in `entries` (`store` behind it).
    */
  private def looped(
      durable: InMemoryDurable,
      store: InMemoryEntryStore,
      entries: grit.core.store.EntryStore,
      turn: TurnRef,
      provider: grit.core.provider.Provider^,
      ws: Files^,
      ledger: InMemoryUsageLedger = new InMemoryUsageLedger,
      summarizer: grit.core.provider.Provider^ = new StubProvider(),
      calls: Int = 5
  ): String = {
    val _ = store
    durable.run(turn.workflowId)(
      tooledBody(entries, provider, ledger, summarizer, NoClassifier, ws, tools(ws), calls)
    )
  }

  private def own(entries: InMemoryEntryStore, turn: TurnRef): Vector[Entry] =
    entries
      .list(conversation)(using grit.dbos.sql.TestTx.fake)
      .getOrElse(Vector.empty)
      .filter(_.turnSeq == turn.turnSeq)

  private def exchange(entries: InMemoryEntryStore, turn: TurnRef): Vector[Message] =
    own(entries, turn).map(_.payload).collect {
      case Payload.Exchange(reply) => reply: Message
      case Payload.Result(result, _) => result: Message
    }

  /** The turn's kept calls and results, as the model is shown them. */
  private def shownExchange(entries: InMemoryEntryStore, turn: TurnRef): Vector[Message] =
    Shown.turn(
      own(entries, turn).filter(_.payload match {
        case Payload.Exchange(_) | Payload.Result(_, _) => true
        case _ => false
      }),
      Speakers.none
    )

  /** Three rounds: `peek` a, then `peek` b and c, then the answer. */
  private def threeRounds: Scripted = new Scripted((_, n) =>
    Right(n match {
      case 0 => calling("looking", ("t1", "peek", "a.txt"))
      case 1 => calling("", ("t2", "peek", "b.txt"), ("t3", "peek", "c.txt"))
      case _ => calling("alpha, beta and gamma")
    })
  )

  /** A turn briefed for one task, of up to 12 calls cut to 5 at a 2,500 limit, its input
    * growing 600 a round: rounds 0 to 2 call peek, and round 3, its last call with tools,
    * replies `last`; each request's tools by name, and what the turn returned.
    */
  private def cutWith(
      entries: InMemoryEntryStore,
      last: Message.Assistant
  ): (Vector[Vector[String]], String) = {
    val (requests, said) = cutTurn(
      entries,
      grit.core.recipe.TurnRecipe.Tasked,
      n => if (n < 3) calling(s"r$n", (s"t$n", "peek", "a.txt")) else last
    )
    (requests.map(_.tools.map(_.name)), said)
  }

  /** A turn under `recipe`, of up to 12 calls cut to 5 at a 2,500 limit, its input growing 600
    * a round, call `n` replied `reply(n)`: each request, and what the turn returned.
    */
  private def cutTurn(
      entries: InMemoryEntryStore,
      recipe: grit.core.recipe.TurnRecipe,
      reply: Int -> Message.Assistant
  ): (Vector[ModelRequest], String) = {
    val ws = new Files(files)
    val provider = new Scripted((_, n) =>
      Right(reply(n).copy(usage = Usage(Tokens(1000L + 600L * n), Tokens(2), Tokens.Zero, None)))
    )
    val turn = say(entries, "move them")
    val said = new InMemoryDurable().run(turn.workflowId)(
      tooledBody(
        entries,
        provider,
        new InMemoryUsageLedger,
        new StubProvider(),
        NoClassifier,
        ws,
        tools(ws),
        12,
        limit = Some(Tokens(2500)),
        recipe = recipe
      )
    )
    (provider.requests, said)
  }

  /** A turn under `recipe` of at most `calls` calls that no limit cuts, kept in `entries`, call
    * `n` replied `reply(n)`: each request, and what the turn returned.
    */
  private def ranOut(
      recipe: grit.core.recipe.TurnRecipe,
      calls: Int,
      reply: Int -> Message.Assistant,
      entries: InMemoryEntryStore = new InMemoryEntryStore
  ): (Vector[ModelRequest], String) = {
    val ws = new Files(files)
    val provider = new Scripted((_, n) => Right(reply(n)))
    val turn = say(entries, "move them")
    val said = new InMemoryDurable().run(turn.workflowId)(
      tooledBody(
        entries,
        provider,
        new InMemoryUsageLedger,
        new StubProvider(),
        NoClassifier,
        ws,
        tools(ws),
        calls,
        recipe = recipe
      )
    )
    (provider.requests, said)
  }

  /** What `request` answered the call `id` with, when that was a refusal: its outcome, the
    * fence the result is shown in looked past.
    */
  private def refusedWith(request: ModelRequest, id: String): Option[Outcome] =
    request.messages.collectFirst {
      case Message.ToolResult(c, content, true) if c == ToolCallId(id) =>
        Vector(TurnLoop.EndingRefused, TurnLoop.LastRefused, TurnLoop.CutOff).find {
          case Outcome.Failed(why) => content.contains(why)
          case _ => false
        }
    }.flatten

  /** The text of `request`'s last message when it is a user's (a note, the asker's message);
    * `None` for a tool result.
    */
  private def lastSaid(request: ModelRequest): Option[String] =
    request.messages.lastOption.collect { case Message.User(text) => text }

  /** A reply calling task_status alone, declaring `state` with `handoff`. */
  private def declaring(state: String, handoff: String): Message.Assistant =
    Message.Assistant(
      Vector(
        AssistantBlock.ToolCall(
          ToolCallId("status"),
          "task_status",
          ujson.Obj("state" -> state, "handoff" -> handoff)
        )
      ),
      StopReason.ToolUse,
      usage,
      "m"
    )

  /** A turn briefed for one task, of up to 12 calls, whose every reply calls peek until it is
    * told its turn is ending, its request's input 1,000 then 20,000 more each round, drawn under
    * a `window` limit and pinned from `catalog`: whether each request was told it is the last
    * with tools and the last, and what the turn returned.
    */
  private def limited(
      window: Tokens = grit.assembly.linear.LinearAssembler.DefaultBudget,
      catalog: grit.core.model.Catalog = TurnFixtures.TestCatalog
  ): (Vector[(Boolean, Boolean)], String) = {
    val entries = new InMemoryEntryStore
    val ws = new Files(files)
    val provider = new Scripted((r, n) =>
      Right(
        (if (told(r, TurnLoop.Ending)) TurnFixtures.said(s"r$n")
         else calling(s"r$n", (s"t$n", "peek", "a.txt")))
          .copy(usage = Usage(Tokens(1000L + 20_000L * n), Tokens(2), Tokens.Zero, None))
      )
    )
    val turn = say(entries, "read them")
    val said = new InMemoryDurable().run(turn.workflowId)(
      tooledBody(
        entries,
        provider,
        new InMemoryUsageLedger,
        new StubProvider(),
        NoClassifier,
        ws,
        tools(ws),
        12,
        catalog = catalog,
        window = window,
        recipe = grit.core.recipe.TurnRecipe.Tasked
      )
    )
    (
      provider.requests.map(r => (told(r, TurnLoop.LimitTools), told(r, TurnLoop.Ending))),
      said
    )
  }

  /** Whether `r` tells the model `note`, as a user message or ending a tool result. */
  private def told(r: ModelRequest, note: String): Boolean = r.messages.exists {
    case Message.User(t) => t == note
    case Message.ToolResult(_, t, _) => t.endsWith(note)
    case _ => false
  }

  val tests = Tests {
    test("three rounds: each call and each tool its own step, the exchange kept in order") {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val ledger = new InMemoryUsageLedger
      val summarizer = new RecordingProvider
      val ws = new Files(files)
      val provider = threeRounds
      val turn = say(entries, "read them")
      looped(durable, entries, entries, turn, provider, ws, ledger, summarizer) ==>
        "replied: reply:c1:0; summarised: summary:c1:0"
      durable.recordedSteps(turn.workflowId).dropWhile(_ != "ask:0") ==> Vector(
        "ask:0",
        "ask:0:record",
        "call:0:0",
        "gate:1",
        "ask:1",
        "ask:1:record",
        "call:1:0",
        "call:1:1",
        "gate:2",
        "ask:2",
        "append",
        "summarise",
        "append-summary"
      )
      ws.reads ==> 3
      val kept = exchange(entries, turn)
      kept ==> Vector(
        calling("looking", ("t1", "peek", "a.txt")),
        Message.ToolResult(ToolCallId("t1"), "alpha", isError = false),
        calling("", ("t2", "peek", "b.txt"), ("t3", "peek", "c.txt")),
        Message.ToolResult(ToolCallId("t2"), "beta", isError = false),
        Message.ToolResult(ToolCallId("t3"), "gamma", isError = false)
      )
      // Each call is shown its window, then the turn's own messages so far.
      val shown = shownExchange(entries, turn)
      shown.lift(1) ==> Some(
        Message.ToolResult(
          ToolCallId("t1"),
          "<tool_output source=\"peek a.txt\">\nalpha\n</tool_output>",
          isError = false
        )
      )
      provider.requests.map(_.messages) ==> Vector(
        Vector(dated, Message.User("read them")),
        Vector(dated, Message.User("read them")) ++ shown.take(2),
        Vector(dated, Message.User("read them")) ++ shown
      )
      provider.requests.map(r => (r.tools.map(_.name), r.use)) ==>
        Vector.fill(3)((Vector("topic", "peek", "poke"), ToolUse.Auto))
      // The answer is the reply entry; no window or later turn sees the exchange.
      texts(entries).filter(_.startsWith("assistant:")) ==> Vector(
        "assistant: alpha, beta and gamma"
      )
      own(entries, turn).map(_.id).filter(EntryId.value(_).startsWith("result:")) ==>
        Vector("result:c1:0:0:0", "result:c1:0:1:0", "result:c1:0:1:1").map(EntryId(_))
      // Each call billed once, beside the estimate of exactly what it was sent.
      ledger.rows.map(r => EntryId.value(r._1)) ==>
        Vector("call:c1:0:0", "call:c1:0:1", "reply:c1:0", "summary:c1:0")
      ledger.rows.take(3).map(_._5) ==> provider.requests.map(CharEstimate.request)
      // The summary is written knowing what was read.
      val summarised = summarizer.requests.flatMap(_.messages).collect { case Message.User(t) => t }
      assert(
        summarised.exists(t =>
          t.contains("[called peek (t1)") && t.contains(
            "Tool result (t1):\n<tool_output source=\"peek a.txt\">\nalpha"
          )
        )
      )
      // A later turn's window holds the reply, not the exchange, nor the line dating it.
      val next = new RecordingProvider
      runTurn(new InMemoryDurable, entries, next, say(entries, "and?"))
      next.requests.headOption.map(_.messages) ==> Some(
        Vector(
          Message.User("read them"),
          calling("alpha, beta and gamma"),
          dated,
          Message.User("and?")
        )
      )
    }

    test("a tool made with calling is told the tool:n:j call it runs, free or approved") {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val path = Args.of((path = Field.text("A path."))).map(_.path)
      def where(name: ToolName, gate: Gate[String]) =
        new Hosted(ToolSpec(name, "Says which call it is.", path), gate, p => p, Believed.Default)
          .calling((_, at) => Outcome.Done(at.key))
      val toolbox = Toolbox
        .of[caps.CapSet^{ws}](
          peek(ws),
          where(ToolName("where"), Gate.Free),
          where(ToolName("where_asking"), Gate.Ask(p => p))
        )
        .fold(d => throw new java.lang.AssertionError(d), identity)
      val provider = new Scripted((_, n) =>
        Right(n match {
          case 0 => calling("", ("t1", "peek", "a.txt"), ("t2", "where", "x"))
          case 1 => calling("", ("t3", "where_asking", "y"))
          case _ => calling("told")
        })
      )
      val turn = say(entries, "where are you")
      val durable = new InMemoryDurable
      def run(through: grit.core.store.EntryStore): String =
        durable.run(turn.workflowId)(
          tooledBody(
            through,
            provider,
            new InMemoryUsageLedger,
            new StubProvider(),
            NoClassifier,
            ws,
            toolbox,
            5
          )
        )
      assertThrows[InMemoryDurable.Crash](run(crashingAtAsk(entries)))
      durable.send(
        turn.workflowId,
        Approval.topic(ToolCallId("t3")),
        Approval.encode(Approval.Approved)
      )
      run(entries) ==> "replied: reply:c1:0; summarised: summary:c1:0"
      exchange(entries, turn).collect { case r: Message.ToolResult => r } ==> Vector(
        Message.ToolResult(ToolCallId("t1"), "alpha", isError = false),
        Message.ToolResult(ToolCallId("t2"), "tool:c1:0:0:1", isError = false),
        Message.ToolResult(ToolCallId("t3"), "tool:c1:0:1:0", isError = false)
      )
    }

    test("a tool turn's rounds are built and recorded without listing the conversation") {
      val store = new InMemoryEntryStore
      val entries = new UnlistedWhileAnswering(store)
      val provider = threeRounds
      val turn = say(store, "read them")
      looped(new InMemoryDurable, store, entries, turn, provider, new Files(files)) ==>
        "replied: reply:c1:0; summarised: summary:c1:0"
      entries.windows ==> 1
      val kept = shownExchange(store, turn)
      provider.requests.map(_.messages) ==> Vector(
        Vector(dated, Message.User("read them")),
        Vector(dated, Message.User("read them")) ++ kept.take(2),
        Vector(dated, Message.User("read them")) ++ kept
      )
    }

    test("the turn replayed calls nothing and runs nothing") {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val ws = new Files(files)
      val turn = say(entries, "read them")
      looped(durable, entries, entries, turn, threeRounds, ws)
      val again = new RecordingProvider
      val history = durable.history(turn.workflowId)
      new InMemoryDurable()
        .replay(turn.workflowId, history)(
          tooledBody(
            new InMemoryEntryStore,
            again,
            new InMemoryUsageLedger,
            new StubProvider(),
            NoClassifier,
            ws,
            tools(ws),
            5
          )
        )
        .isRight ==> true
      (again.requests.size, ws.reads) ==> (0, 3)
    }

    test("a crash between a free tool's run and its result runs it again, keeping one result") {
      val store = new InMemoryEntryStore
      val entries = new CrashOnInsert(store, e => EntryId.value(e.id).startsWith("result:"))
      val durable = new InMemoryDurable
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) calling("", ("t1", "peek", "a.txt")) else calling("alpha"))
      )
      val turn = say(store, "read a")
      assertThrows[InMemoryDurable.Crash](looped(durable, store, entries, turn, provider, ws))
      durable.recordedSteps(turn.workflowId).lastOption ==> Some("ask:0:record")
      ws.reads ==> 1
      looped(durable, store, entries, turn, provider, ws) ==>
        "replied: reply:c1:0; summarised: summary:c1:0"
      ws.reads ==> 2
      exchange(store, turn).count(_.isInstanceOf[Message.ToolResult]) ==> 1
      provider.requests.size ==> 2
    }

    test("a call whose tools changed between runs fails the turn in its own step, unrun") {
      val store = new InMemoryEntryStore
      val entries = new CrashOnInsert(store, e => EntryId.value(e.id).startsWith("result:"))
      val durable = new InMemoryDurable
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) calling("", ("t1", "peek", "a.txt")) else calling("alpha"))
      )
      val turn = say(store, "read a")
      assertThrows[InMemoryDurable.Crash](looped(durable, store, entries, turn, provider, ws))
      val before = durable.recordedSteps(turn.workflowId)
      val rerun = durable.run(turn.workflowId)(
        tooledBody(
          store,
          provider,
          new InMemoryUsageLedger,
          new StubProvider(),
          NoClassifier,
          ws,
          peekAsking(ws),
          5
        )
      )
      (rerun, durable.recordedSteps(turn.workflowId).drop(before.size).take(1)) ==> (
        "failed: tools-changed: the call at round 0, index 0, binds otherwise than its round " +
          "recorded: its tools changed between runs",
        Vector("call:0:0")
      )
      ws.reads ==> 1
    }

    test("a gated call nobody answers in time is denied, and not run") {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) calling("", ("t1", "poke", "a.txt")) else calling("could not"))
      )
      val turn = say(entries, "poke a")
      val durable = new InMemoryDurable
      looped(durable, entries, entries, turn, provider, ws)
      ws.reads ==> 0
      exchange(entries, turn).collect { case r: Message.ToolResult => r } ==> Vector(
        Outcome.Unanswered.result(ToolCallId("t1"))
      )
      durable.recordedSteps(turn.workflowId).filter(_.contains(":0:0")) ==>
        Vector("call:0:0:approve", "call:0:0")
    }

    test("a gated call is asked about, and runs once approved") {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) calling("", ("t1", "poke", "a.txt")) else calling("poked"))
      )
      val turn = say(entries, "poke a")
      val durable = new InMemoryDurable
      val atAsk = crashingAtAsk(entries)
      assertThrows[InMemoryDurable.Crash](looped(durable, entries, atAsk, turn, provider, ws))
      durable.send(
        turn.workflowId,
        Approval.topic(ToolCallId("t1")),
        Approval.encode(Approval.Approved)
      )
      looped(durable, entries, entries, turn, provider, ws) ==>
        "replied: reply:c1:0; summarised: summary:c1:0"
      ws.reads ==> 1
      val slot = TurnTools.Slot(TestCallSlots.at(turn))
      entries.get(slot.askId)(using TestTx.fake).toOption.flatten.map(_.payload).collect {
        case Payload.Ask(call, shown, until) => (call, shown, until.nonEmpty)
      } ==> Some((ToolCallId("t1"), "poke a.txt", true))
      durable.recordedSteps(turn.workflowId).dropWhile(_ != "ask:0:record").take(5) ==>
        Vector("ask:0:record", "call:0:0:approve", "DBOS.recv", "DBOS.sleep", "call:0:0")
      // A watcher is shown the answer's arrival as the wait for it.
      Turn.Step.named(durable.recordedSteps(turn.workflowId)).filter(_.contains(":0:0")) ==>
        Vector("call:0:0:approve", "call:0:0:wait", "call:0:0")
    }

    test("a gated call waits its tool's within, and its ask is dated until then") {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) calling("", ("t1", "poke", "a.txt")) else calling("poked"))
      )
      val turn = say(entries, "poke a")
      val durable = new InMemoryDurable
      val box = Toolbox
        .of[caps.CapSet^{ws}](peek(ws), poke(ws, 10.minutes))
        .fold(d => throw new java.lang.AssertionError(d), identity)
      val atAsk = crashingAtAsk(entries)
      assertThrows[InMemoryDurable.Crash](
        durable.run(turn.workflowId)(
          tooledBody(
            atAsk,
            provider,
            new InMemoryUsageLedger,
            new StubProvider(),
            NoClassifier,
            ws,
            box,
            5
          )
        )
      )
      durable.send(
        turn.workflowId,
        Approval.topic(ToolCallId("t1")),
        Approval.encode(Approval.Approved)
      )
      val before = java.time.Instant.now()
      durable.run(turn.workflowId)(
        tooledBody(
          entries,
          provider,
          new InMemoryUsageLedger,
          new StubProvider(),
          NoClassifier,
          ws,
          box,
          5
        )
      ) ==> "replied: reply:c1:0; summarised: summary:c1:0"
      val after = java.time.Instant.now()
      val slot = TurnTools.Slot(TestCallSlots.at(turn))
      val until = entries
        .get(slot.askId)(using TestTx.fake)
        .toOption
        .flatten
        .map(_.payload)
        .collect { case Payload.Ask(_, _, until) =>
          until
        }
        .flatten
      val ten = java.time.Duration.ofMinutes(10)
      (
        until.exists(u => !u.isBefore(before.plus(ten)) && !u.isAfter(after.plus(ten))),
        durable.history(turn.workflowId).collect {
          case InMemoryDurable.Step("DBOS.sleep", InMemoryDurable.Outcome.Output(ms)) => ms
        }
      ) ==> (true, Vector("600000"))
    }

    test(
      "a gated call declined is denied, and the model reads the person's reason as their own message"
    ) {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) calling("", ("t1", "poke", "a.txt")) else calling("understood"))
      )
      val turn = say(entries, "poke a")
      val durable = new InMemoryDurable
      val no = Approval.Declined(Some("not that file"))
      val atAsk = crashingAtAsk(entries)
      assertThrows[InMemoryDurable.Crash](looped(durable, entries, atAsk, turn, provider, ws))
      durable.send(turn.workflowId, Approval.topic(ToolCallId("t1")), Approval.encode(no))
      looped(durable, entries, entries, turn, provider, ws)
      ws.reads ==> 0
      val denied: Message.ToolResult = Message.ToolResult(
        ToolCallId("t1"),
        "Declined: the person you are answering declined this call; it did not run.",
        isError = true
      )
      exchange(entries, turn).collect { case r: Message.ToolResult => r } ==> Vector(denied)
      provider.requests.lastOption.map(_.messages.takeRight(2)) ==> Some(
        Vector(
          denied.copy(content =
            s"<tool_output source=\"poke a.txt\">\n${denied.content}\n</tool_output>"
          ),
          Message.User(
            "The person you are answering declined the call poke a.txt, and wrote:\nnot that file"
          )
        )
      )
    }

    test("an unknown tool and unreadable arguments are results the model reads") {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(n match {
          case 0 =>
            calling("", ("t1", "grep", "x")).copy(blocks =
              Vector(
                AssistantBlock.ToolCall(ToolCallId("t1"), "grep", ujson.Obj()),
                AssistantBlock.ToolCall(ToolCallId("t2"), "peek", ujson.Obj("file" -> "a"))
              )
            )
          case _ => calling("sorry")
        })
      )
      val turn = say(entries, "go")
      looped(new InMemoryDurable, entries, entries, turn, provider, ws)
      exchange(entries, turn).collect { case r: Message.ToolResult => (r.content, r.isError) } ==>
        Vector(
          ("There is no tool named `grep`; the tools are `topic`, `peek`, `poke`.", true),
          (
            "The call to `peek` was not run: There is no argument `file`; the arguments there " +
              "are `path`. You sent: {\"file\":\"a\"}",
            true
          )
        )
    }

    test("a reply cut off at max tokens has its calls answered, not run") {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(
          if (n == 0) calling("", ("t1", "peek", "a.txt")).copy(stop = StopReason.MaxTokens)
          else calling("shorter")
        )
      )
      val turn = say(entries, "go")
      looped(new InMemoryDurable, entries, entries, turn, provider, ws)
      ws.reads ==> 0
      exchange(entries, turn).collect { case r: Message.ToolResult => r } ==>
        Vector(TurnLoop.CutOff.result(ToolCallId("t1")))
    }

    test("the budget's last call is told it is the last, and nothing keeps the note") {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) calling("more", ("t", "peek", "a.txt")) else TurnFixtures.said("more"))
      )
      val turn = say(entries, "go")
      val ledger = new InMemoryUsageLedger
      looped(new InMemoryDurable, entries, entries, turn, provider, ws, ledger, calls = 2)
      // Only the last call is told it is the last, after all it is sent; nothing keeps it.
      provider.requests.map(_.messages.lastOption) ==> Vector(
        Some(Message.User("go")),
        Some(Message.User(TurnLoop.LastCall))
      )
      provider.requests.lastOption.map(_.messages.dropRight(1)) ==>
        provider.requests.headOption.map(_.messages ++ shownExchange(entries, turn))
      assert(!texts(entries).exists(_.contains(TurnLoop.LastCall)))
      // Each call billed beside the estimate of what it was sent, the note included.
      ledger.rows.take(2).map(_._5) ==> provider.requests.map(CharEstimate.request)
      texts(entries).filter(_.startsWith("assistant:")) ==> Vector("assistant: more")
    }

    test(
      "a turn whose input met its limit is told on its next call that it is the last with tools, and ends in text on the one after"
    ) {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val ws = new Files(files)
      // Every reply calls peek until told the turn is ending; its request's input grows 600 a
      // round, so round 2's 2,200 plus 600 meets a 2,500 limit: round 3 is told it is the last
      // with tools, round 4 that it is the last, of a budget of 12.
      val provider = new Scripted((r, n) =>
        Right(
          (if (told(r, TurnLoop.Ending)) TurnFixtures.said(s"r$n")
           else calling(s"r$n", (s"t$n", "peek", "a.txt")))
            .copy(usage = Usage(Tokens(1000L + 600L * n), Tokens(2), Tokens.Zero, None))
        )
      )
      val turn = say(entries, "read them")
      durable.run(turn.workflowId)(
        tooledBody(
          entries,
          provider,
          new InMemoryUsageLedger,
          new StubProvider(),
          NoClassifier,
          ws,
          tools(ws),
          12,
          limit = Some(Tokens(2500)),
          recipe = grit.core.recipe.TurnRecipe.Tasked
        )
      ) ==> "replied: reply:c1:0; summarised: summary:c1:0; ended at its limit"
      // Its last call asks for task_status; the scripted reply answers in text and never calls
      // it, so the turn ended at its limit.
      provider.requests.map(r => (told(r, TurnLoop.LimitTools), told(r, TurnLoop.Ending))) ==>
        Vector((false, false), (false, false), (false, false), (true, false), (true, true))
    }

    test(
      "a turn whose pin has no known context and whose input meets its assembler's limit, less a clipped result's room, is told on its next call that it is the last with tools, and ends in text on the one after"
    ) {
      // Each round's input grows 20,000: reply 1's 21,000 plus that growth meets a 30,000
      // window's limit plus the prefix, less one clipped result (about 23,000 tokens).
      val (requests, said) = limited(window = Tokens(30_000))
      (said, grit.core.inbox.Progress.Done(None, said).ending) ==> (
        "replied: reply:c1:0; summarised: summary:c1:0; ended at its limit",
        grit.core.inbox.TurnEnding.AtLimit
      )
      requests ==> Vector((false, false), (false, false), (true, false), (true, true))
    }

    test(
      "the turn after one that ended at its limit, rooted on grit's continuation note, draws a boundary of the task and the last reply, no tool results, and ends with the note"
    ) {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      def run(turn: TurnRef, provider: grit.core.provider.Provider^) =
        new InMemoryDurable().run(turn.workflowId)(
          tooledBody(
            entries,
            provider,
            new InMemoryUsageLedger,
            new StubProvider(),
            NoClassifier,
            ws,
            tools(ws),
            12,
            window = Tokens(30_000)
          )
        )
      val first = new Scripted((_, n) =>
        Right(
          calling(s"r$n", (s"t$n", "peek", "a.txt"))
            .copy(usage = Usage(Tokens(1000L + 20_000L * n), Tokens(2), Tokens.Zero, None))
        )
      )
      run(say(entries, "read them"), first)
      val second = new Scripted((_, _) => Right(said("done")))
      run(continuing(entries, grit.core.id.TurnSeq.First, 2), second)
      val sent = second.requests.headOption.map(_.messages).getOrElse(Vector.empty)
      // The first turn made five calls, r0 to r4, so r4 is its last reply.
      (
        first.requests.size,
        sent.headOption,
        sent.exists(_.isInstanceOf[Message.ToolResult]),
        sent.collect { case a: Message.Assistant => a.blocks },
        sent.lastOption.exists {
          case Message.User(t) =>
            t.endsWith(
              Shown.continuation(
                grit.core.store.WentOn.AtLimit,
                grit.core.store.CheckoutState.Unread
              )
            )
          case _ => false
        }
      ) ==> (
        5,
        Some(Message.User("read them")),
        false,
        Vector(Vector(AssistantBlock.Text("r4"))),
        true
      )
    }

    test(
      "the turn after one at its limit with its checkout read is sent, last, the note naming the diff and failed command, then each fenced"
    ) {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      def run(turn: TurnRef, provider: grit.core.provider.Provider^) =
        new InMemoryDurable().run(turn.workflowId)(
          tooledBody(
            entries,
            provider,
            new InMemoryUsageLedger,
            new StubProvider(),
            NoClassifier,
            ws,
            tools(ws),
            12
          )
        )
      run(say(entries, "fix it"), new Scripted((_, _) => Right(said("halfway"))))
      val read = grit.core.store.CheckoutState(
        Some(grit.core.store.CheckoutState.Diff.of("origin/main", " a.txt | 1 +", Vector.empty)),
        Some(grit.core.store.CheckoutState.Failed.of("make", Some(2), "   3\t[error] a.txt: bad"))
      )
      val second = new Scripted((_, _) => Right(said("done")))
      run(
        continuing(entries, grit.core.id.TurnSeq.First, 2, grit.core.store.WentOn.AtLimit, read),
        second
      )
      second.requests.headOption.flatMap(_.messages.lastOption).collect { case Message.User(t) =>
        t.substring(t.indexOf("\n\nAfter this note") max 0)
      } ==> Some(
        "\n\nAfter this note, grit shows how your branch differs from origin/main, committed or " +
          "not, as read after your last turn, and the lines that look like failures in the last " +
          "command you ran that failed. Start from them rather than running commands to find this " +
          "out again.\n</grit_note>\n\n" +
          "<tool_output source=\"git diff --stat $(git merge-base origin/main HEAD)\">\n" +
          " a.txt | 1 +\n</tool_output>\n\n" +
          "<tool_output source=\"make\">\nExit code 2. Its lines that look like failures, each " +
          "after its line number in its output:\n   3\t[error] a.txt: bad\n</tool_output>"
      )
    }

    test(
      "a continuation's boundary shows its task first, once, though its tail no longer holds the task's turn"
    ) {
      // Turn 1 carries turn 0's window; turn 2's carried window, with replies of about 18,200
      // and 12,700 tokens, passes the 30,000-token limit, so its boundary draws within 15,000:
      // turn 1 alone, turn 0's long reply dropped.
      val long = "x" * 40_000
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      def run(turn: TurnRef, reply: String) = {
        val provider = new Scripted((_, _) => Right(said(reply)))
        new InMemoryDurable().run(turn.workflowId)(
          tooledBody(
            entries,
            provider,
            new InMemoryUsageLedger,
            new StubProvider(),
            NoClassifier,
            ws,
            tools(ws),
            12,
            window = Tokens(30_000)
          )
        )
        provider.requests.headOption.map(_.messages).getOrElse(Vector.empty)
      }
      def shape(sent: Vector[Message]) = (
        sent.headOption,
        sent.count(_ == Message.User("the task")),
        sent.exists {
          case a: Message.Assistant => a.blocks == Vector(AssistantBlock.Text(long))
          case _ => false
        }
      )
      run(say(entries, "the task"), long)
      run(continuing(entries, grit.core.id.TurnSeq.First, 2), "y" * 28_000)
      shape(run(continuing(entries, grit.core.id.TurnSeq.First, 3), "three")) ==>
        (Some(Message.User("the task")), 1, false)
    }
    // A short task's turns, each first request as its provider was sent it: turn 1 could carry
    // turn 0's window, and turn 2 turn 1's, had the turns not gone on with a task.
    def task(reasons: grit.core.store.WentOn*): Vector[Vector[Message]] = {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      def run(turn: TurnRef, reply: String): Vector[Message] = {
        val provider = new Scripted((_, _) => Right(said(reply)))
        new InMemoryDurable().run(turn.workflowId)(
          tooledBody(
            entries,
            provider,
            new InMemoryUsageLedger,
            new StubProvider(),
            NoClassifier,
            ws,
            tools(ws),
            12
          )
        )
        provider.requests.headOption.map(_.messages).getOrElse(Vector.empty)
      }
      val first: Vector[Message] = run(say(entries, "the task"), "reply 0")
      val rest: Vector[Vector[Message]] =
        reasons.toVector.zipWithIndex.map((r: grit.core.store.WentOn, i: Int) =>
          run(continuing(entries, grit.core.id.TurnSeq.First, i + 2, r), s"reply ${i + 1}")
        )
      first +: rest
    }
    def replies(sent: Vector[Message]): Vector[Vector[AssistantBlock]] =
      sent.collect { case a: Message.Assistant => a.blocks }
    test(
      "a continuation's boundary shows the task, a gap line, then the newest turn's reply without its note, no earlier reply, and its own note last"
    ) {
      val atLimit = grit.core.store.WentOn.AtLimit
      val sent = task(atLimit, atLimit).lastOption.getOrElse(Vector.empty)
      // The fourth message is the turn's time line, whose wording TurnShown's tests pin.
      (
        sent.take(3),
        sent.lift(3).collect { case Message.User(t) =>
          t.startsWith("The message you are answering was said Thu 1970-01-01 00:00 UTC")
        },
        sent.drop(4)
      ) ==> (
        Vector(Message.User("the task"), Shown.Gap, said("reply 1")),
        Some(true),
        Vector(
          Message.User(
            Shown.continuation(grit.core.store.WentOn.AtLimit, grit.core.store.CheckoutState.Unread)
          )
        )
      )
    }
    test(
      "after a failed check, the next turn shows the task, the answer the check failed and the check's output, and no earlier reply or note"
    ) {
      def failing(output: String) = grit.core.store.WentOn.Command
        .of("./check")
        .map(grit.core.store.WentOn.failed(_, Some(1), output))
        .getOrElse(sys.error("a command"))
      val (earlier, failed) = (failing("2 tests failed"), failing("1 test failed"))
      val sent = task(earlier, failed).lastOption.getOrElse(Vector.empty)
      def shows(note: String) = sent.exists {
        case Message.User(text) => text.contains(note)
        case _ => false
      }
      (
        sent.take(2),
        replies(sent),
        shows(Shown.continuation(failed, grit.core.store.CheckoutState.Unread)),
        shows(Shown.continuation(earlier, grit.core.store.CheckoutState.Unread))
      ) ==> (
        Vector(Message.User("the task"), Shown.Gap),
        Vector(Vector(AssistantBlock.Text("reply 1"))),
        true,
        false
      )
    }

    test(
      "a cut turn declaring done on its last call with tools is done, not at its limit, its handoff the answer; task_status offered on every call"
    ) {
      val entries = new InMemoryEntryStore
      val (offered, said) = cutWith(entries, declaring("done", "All four moved, tests pass."))
      (
        said,
        grit.core.inbox.Progress.Done(None, said).ending,
        texts(entries).filter(_.startsWith("assistant:")),
        offered.map(_.contains("task_status"))
      ) ==> (
        "replied: reply:c1:0; summarised: summary:c1:0",
        grit.core.inbox.TurnEnding.Answered,
        Vector("assistant: All four moved, tests pass."),
        Vector(true, true, true, true)
      )
    }

    test(
      "a cut turn declaring more is at its limit, and the next turn's boundary shows its handoff as its reply, with no task_status call"
    ) {
      val entries = new InMemoryEntryStore
      val handoff = "Moved two of four; next: c.txt and d.txt."
      val (_, said) = cutWith(entries, declaring("more", handoff))
      val next = new Scripted((_, _) => Right(TurnFixtures.said("done")))
      val ws = new Files(files)
      new InMemoryDurable().run(
        continuing(entries, grit.core.id.TurnSeq.First, 2).workflowId
      )(
        tooledBody(
          entries,
          next,
          new InMemoryUsageLedger,
          new StubProvider(),
          NoClassifier,
          ws,
          tools(ws),
          12
        )
      )
      val shown = next.requests.headOption.fold(Vector.empty[Vector[AssistantBlock]])(
        _.messages.collect { case a: Message.Assistant => a.blocks }
      )
      (grit.core.inbox.Progress.Done(None, said).ending, shown) ==> (
        grit.core.inbox.TurnEnding.AtLimit,
        Vector(Vector(AssistantBlock.Text(handoff)))
      )
    }

    test(
      "every request of a cut turn briefed for one task carries the same system prompt, tools and tool use, and starts with the one before it and its reply"
    ) {
      val entries = new InMemoryEntryStore
      val (requests, said) = cutTurn(
        entries,
        grit.core.recipe.TurnRecipe.Tasked,
        n => if (n < 4) calling(s"r$n", (s"t$n", "peek", "a.txt")) else TurnFixtures.said("r4")
      )
      (
        said,
        requests.map(_.system).distinct.size,
        requests.map(_.tools.map(_.name)).distinct,
        requests.map(_.use).distinct,
        grows(requests),
        requests.map(lastSaid)
      ) ==> (
        "replied: reply:c1:0; summarised: summary:c1:0; ended at its limit",
        1,
        Vector(Vector("topic", "peek", "poke", "task_status")),
        Vector(ToolUse.Auto),
        Vector.fill(4)(true),
        Vector(Some("move them"), None, None, Some(TurnLoop.LimitTools), Some(TurnLoop.Ending))
      )
    }

    test("an uncut turn's every request, its last included, carries the same tools and tool use") {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n < 2) calling(s"r$n", (s"t$n", "peek", "a.txt")) else TurnFixtures.said("r2"))
      )
      val turn = say(entries, "go")
      looped(new InMemoryDurable, entries, entries, turn, provider, ws, calls = 3)
      (
        provider.requests.map(_.tools.map(_.name)).distinct,
        provider.requests.map(_.use).distinct,
        grows(provider.requests),
        provider.requests.map(lastSaid)
      ) ==> (
        Vector(Vector("topic", "peek", "poke")),
        Vector(ToolUse.Auto),
        Vector(true, true),
        Vector(Some("go"), Some(TurnLoop.LastTools), Some(TurnLoop.LastCall))
      )
    }

    test(
      "a turn briefed for one task whose calls run out is told it is ending, and declaring more ends it at its limit, its handoff the answer"
    ) {
      val handoff = "Moved three; d.txt is left."
      val entries = new InMemoryEntryStore
      val (requests, said) = ranOut(
        grit.core.recipe.TurnRecipe.Tasked,
        5,
        n => if (n < 3) calling(s"r$n", (s"t$n", "peek", "a.txt")) else declaring("more", handoff),
        entries
      )
      (
        requests.map(r => (told(r, TurnLoop.LimitTools), told(r, TurnLoop.Ending))),
        grit.core.inbox.Progress.Done(None, said).ending,
        texts(entries).filter(_.startsWith("assistant:")).lastOption
      ) ==> (
        Vector((false, false), (false, false), (false, false), (true, false)),
        grit.core.inbox.TurnEnding.AtLimit,
        Some(s"assistant: $handoff")
      )
    }

    test(
      "a conversing turn is at its limit only when it ends on its last call: one answering on its last call with tools, or on a two-call budget's first, answered"
    ) {
      def ending(calls: Int, answersAt: Int): grit.core.inbox.TurnEnding =
        grit.core.inbox.Progress
          .Done(
            None,
            ranOut(
              grit.core.recipe.TurnRecipe.Shipped,
              calls,
              n =>
                if (n < answersAt) calling(s"r$n", (s"t$n", "peek", "a.txt"))
                else TurnFixtures.said(s"r$n")
            )._2
          )
          .ending
      (ending(5, 3), ending(5, 4), ending(2, 0)) ==> (
        grit.core.inbox.TurnEnding.Answered,
        grit.core.inbox.TurnEnding.AtLimit,
        grit.core.inbox.TurnEnding.Answered
      )
    }

    test(
      "a conversing turn its limit cut never offers task_status, and is told its last call with tools and its last as an uncut one is"
    ) {
      val entries = new InMemoryEntryStore
      val (requests, _) = cutTurn(
        entries,
        grit.core.recipe.TurnRecipe.Shipped,
        n => if (n < 4) calling(s"r$n", (s"t$n", "peek", "a.txt")) else TurnFixtures.said("r4")
      )
      (
        requests.map(_.tools.map(_.name)).distinct,
        requests.map(lastSaid).drop(3)
      ) ==> (
        Vector(Vector("topic", "peek", "poke")),
        Vector(Some(TurnLoop.LastTools), Some(TurnLoop.LastCall))
      )
    }

    test(
      "a cut turn's ending reply calling another tool is refused, and the ending asked again, which task_status ends"
    ) {
      val entries = new InMemoryEntryStore
      val (requests, said) = cutTurn(
        entries,
        grit.core.recipe.TurnRecipe.Tasked,
        n =>
          if (n < 5) calling(s"r$n", (s"t$n", "peek", "a.txt"))
          else declaring("done", "All four moved.")
      )
      (
        said,
        texts(entries).filter(_.startsWith("assistant:")).lastOption,
        requests.size,
        requests.map(_.tools.map(_.name)).distinct,
        grows(requests),
        requests.lastOption.flatMap(refusedWith(_, "t4"))
      ) ==> (
        "replied: reply:c1:0; summarised: summary:c1:0",
        Some("assistant: All four moved."),
        6,
        Vector(Vector("topic", "peek", "poke", "task_status")),
        Vector.fill(5)(true),
        Some(TurnLoop.EndingRefused)
      )
    }

    test(
      "a turn no limit cut whose last reply calls a tool is refused once, and the call after it answers in text, at its limit"
    ) {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n < 3) calling(s"r$n", (s"t$n", "peek", "a.txt")) else TurnFixtures.said("r3"))
      )
      val turn = say(entries, "go")
      val said = looped(new InMemoryDurable, entries, entries, turn, provider, ws, calls = 3)
      (
        said,
        texts(entries).filter(_.startsWith("assistant:")).lastOption,
        provider.requests.size,
        grows(provider.requests),
        provider.requests.lastOption.flatMap(refusedWith(_, "t2"))
      ) ==> (
        "replied: reply:c1:0; summarised: summary:c1:0; ended at its limit",
        Some("assistant: r3"),
        4,
        Vector(true, true, true),
        Some(TurnLoop.LastRefused)
      )
    }

    test(
      "a reply to the last call's retry that calls a tool and says nothing ends the turn silent"
    ) {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) => Right(calling("", (s"t$n", "peek", "a.txt"))))
      val turn = say(entries, "go")
      val said = looped(new InMemoryDurable, entries, entries, turn, provider, ws, calls = 2)
      (said, provider.requests.size) ==> (
        "failed: model: the reply to ask:2 said nothing and called no tool",
        3
      )
    }

    test(
      "task_status declaring more before a turn briefed for one task is ending is refused as early, and the turn goes on"
    ) {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) declaring("more", "Half moved.") else TurnFixtures.said("moved"))
      )
      val turn = say(entries, "move them")
      val said = new InMemoryDurable().run(turn.workflowId)(
        tooledBody(
          entries,
          provider,
          new InMemoryUsageLedger,
          new StubProvider(),
          NoClassifier,
          ws,
          tools(ws),
          5,
          recipe = grit.core.recipe.TurnRecipe.Tasked
        )
      )
      // The refusal is fenced as any result is; its words are the early refusal's.
      val refused = provider.requests.lift(1).flatMap(_.messages.lastOption).collect {
        case Message.ToolResult(id, content, isError) =>
          (id, content.contains(TaskStatus.Early), isError)
      }
      (said, refused) ==> (
        "replied: reply:c1:0; summarised: summary:c1:0",
        Some((ToolCallId("status"), true, true))
      )
    }

    test(
      "task_status alone declaring done before a turn briefed for one task is ending ends the turn, its handoff the reply"
    ) {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) declaring("done", "All moved.") else TurnFixtures.said("moved"))
      )
      val turn = say(entries, "move them")
      new InMemoryDurable().run(turn.workflowId)(
        tooledBody(
          entries,
          provider,
          new InMemoryUsageLedger,
          new StubProvider(),
          NoClassifier,
          ws,
          tools(ws),
          5,
          recipe = grit.core.recipe.TurnRecipe.Tasked
        )
      )
      val replies = entries.everything.collect {
        case Entry(_, _, _, _, _, Payload.Message(m: Message.Assistant), _, _) =>
          AssistantBlock.text(m.blocks)
      }
      (provider.requests.size, replies) ==> (1, Vector("All moved."))
    }

    test("a pin's context length, not a smaller window, bounds a turn's input") {
      // 100,000 tokens less the pin's 4,096 out and a clipped result leaves about 73,000: met at
      // reply 3 (61,000 plus a round's 20,000), where a 30,000 window's limit is met at reply 1.
      val ref = TurnFixtures.TestCatalog.policy.turn.first.assignment.ref
      val wide = TurnFixtures.TestCatalog.overlaid(
        Vector(
          grit.core.model.Profile(
            ref,
            contextLength = grit.core.model.Known.Of(
              Tokens(100_000),
              grit.core.model.Source.Declared("test", java.time.LocalDate.of(2026, 11, 10))
            )
          )
        )
      )
      limited(window = Tokens(30_000), catalog = wide)._1 ==> Vector(
        (false, false),
        (false, false),
        (false, false),
        (false, false),
        (true, false),
        (true, true)
      )
    }

    test(
      "a pin's context length bounds a turn's input, less its output budget and a clipped result's room, however wide its window"
    ) {
      // 50,000 tokens less the pin's 4,096 out and a clipped result leaves about 23,000: met at
      // reply 1, as a 30,000 window's limit is above. The deployed 100,000 window alone is not.
      val ref = TurnFixtures.TestCatalog.policy.turn.first.assignment.ref
      val capped = TurnFixtures.TestCatalog.overlaid(
        Vector(
          grit.core.model.Profile(
            ref,
            contextLength = grit.core.model.Known.Of(
              Tokens(50_000),
              grit.core.model.Source.Declared("test", java.time.LocalDate.of(2026, 11, 5))
            )
          )
        )
      )
      (limited(catalog = capped)._1, limited()._1.take(3)) ==> (
        Vector((false, false), (false, false), (true, false), (true, true)),
        Vector((false, false), (false, false), (false, false))
      )
    }

    test(
      "a pin's density costs the clipped result's room its turn's input limit keeps"
    ) {
      // 65,000 tokens less 4,096 out leaves 60,904. A clipped result is 23,277 tokens at 2.2
      // characters a token, which reply 1's reach of 41,000 meets; 16,628 at 3.08, which only
      // reply 2's of 61,000 does.
      val ref = TurnFixtures.TestCatalog.policy.turn.first.assignment.ref
      val on = java.time.LocalDate.of(2026, 11, 26)
      val dense = grit.core.model.Density.of(3.08)
      val profile = (density: grit.core.model.Known[grit.core.model.Density]) =>
        TurnFixtures.TestCatalog.overlaid(
          Vector(
            grit.core.model.Profile(
              ref,
              contextLength = grit.core.model.Known
                .Of(Tokens(65_000), grit.core.model.Source.Declared("test", on)),
              density = density
            )
          )
        )
      val measured = dense.map(d =>
        profile(grit.core.model.Known.Of(d, grit.core.model.Source.Measured("ledger", on, 1, 1)))
      )
      (
        measured.map(c => limited(catalog = c)._1),
        limited(catalog = profile(grit.core.model.Known.Unmeasured))._1
      ) ==> (
        Right(Vector((false, false), (false, false), (false, false), (true, false), (true, true))),
        Vector((false, false), (false, false), (true, false), (true, true))
      )
    }

    test("a pin's density costs every call's estimate in the ledger") {
      val ref = TurnFixtures.TestCatalog.policy.turn.first.assignment.ref
      val on = java.time.LocalDate.of(2026, 11, 26)
      val dense = grit.core.model.Density.of(3.08)
      val measured = dense.map(d =>
        TurnFixtures.TestCatalog.overlaid(
          Vector(
            grit.core.model.Profile(
              ref,
              density =
                grit.core.model.Known.Of(d, grit.core.model.Source.Measured("ledger", on, 1, 1))
            )
          )
        )
      )
      val ledger = new InMemoryUsageLedger
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = threeRounds
      val turn = say(entries, "read them")
      measured.map(c =>
        new InMemoryDurable().run(turn.workflowId)(
          tooledBody(
            entries,
            provider,
            ledger,
            new StubProvider(),
            NoClassifier,
            ws,
            tools(ws),
            5,
            catalog = c
          )
        )
      ) ==> Right("replied: reply:c1:0; summarised: summary:c1:0")
      ledger.rows.take(3).map(_._5) ==>
        dense.toOption.toVector.flatMap(d =>
          provider.requests.map(CharEstimate.withDensity(d).request)
        )
    }

    test("a failed call after a tool round ends the turn with no reply") {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val provider = new Scripted((_, n) =>
        if (n == 0) Right(calling("", ("t1", "peek", "a.txt")))
        else Left(ProviderError.Unavailable("HTTP 529"))
      )
      val turn = say(entries, "go")
      looped(
        new InMemoryDurable,
        entries,
        entries,
        turn,
        provider,
        ws
      ) ==> "failed: model: HTTP 529 (after 3 tries)"
      texts(entries).filter(_.startsWith("assistant:")) ==> Vector.empty
    }

    test(
      "a reply whose thinking used its whole output budget ends the turn with no reply, saying so in plain words, and nothing asks again"
    ) {
      val entries = new InMemoryEntryStore
      val thought: Message.Assistant = Message.Assistant(
        Vector(AssistantBlock.Reasoning("weighing it", None)),
        StopReason.MaxTokens,
        Usage(Tokens(10), Tokens(4096), Tokens.Zero, None),
        "m"
      )
      val provider = new Scripted((_, _) => Right(thought))
      val turn = say(entries, "go")
      looped(new InMemoryDurable, entries, entries, turn, provider, new Files(files)) ==>
        "failed: out-of-output: the model used its whole output budget thinking and gave no reply (4096 output tokens)"
      (provider.requests.size, texts(entries).filter(_.startsWith("assistant:"))) ==> (
        1,
        Vector.empty
      )
    }

    test(
      "a turn whose reply used its whole output budget thinking reads back as ended by it, and a silent one by nothing recorded"
    ) {
      def endedBy(stop: StopReason): Either[String, Option[TurnRecord.EndedBy]] = {
        val entries = new InMemoryEntryStore
        val durable = new InMemoryDurable
        val reply: Message.Assistant = Message.Assistant(
          Vector(AssistantBlock.Reasoning("weighing it", None)),
          stop,
          Usage(Tokens(10), Tokens(4096), Tokens.Zero, None),
          "m"
        )
        val turn = say(entries, "go")
        val _ = looped(
          durable,
          entries,
          entries,
          turn,
          new Scripted((_, _) => Right(reply)),
          new Files(files)
        )
        TurnRecord.endedBy(
          durable
            .history(turn.workflowId)
            .map(s =>
              grit.core.durable.StepRecord(
                s.name,
                s.outcome match {
                  case InMemoryDurable.Outcome.Output(value) => Some(value)
                  case InMemoryDurable.Outcome.Threw(_) | InMemoryDurable.Outcome.Marker => None
                },
                None
              )
            )
        )
      }
      (endedBy(StopReason.MaxTokens), endedBy(StopReason.EndTurn)) ==> (
        Right(Some(TurnRecord.EndedBy.OutOfOutput)),
        Right(None)
      )
    }

    test(
      "unsure of the item: topic offered first, asked for on every call at the same message, its verdict recorded"
    ) {
      val entries = new InMemoryEntryStore
      val classifier = new CountingClassifier
      Vector("hello", "knots? ~0.1").foreach { text =>
        runTurn(
          new InMemoryDurable,
          entries,
          new RecordingProvider,
          say(entries, text),
          classifier = classifier
        )
      }
      val ws = new Files(files)
      val provider = new Scripted((r, n) =>
        if (n == 0)
          Right(
            calling("", ("t1", "peek", "a.txt")).copy(blocks =
              Vector(
                AssistantBlock.ToolCall(ToolCallId("v"), "topic", ujson.Obj("about" -> "current")),
                AssistantBlock.ToolCall(ToolCallId("t1"), "peek", ujson.Obj("path" -> "a.txt"))
              )
            )
          )
        else new StubProvider().complete(r)
      )
      val turn = say(entries, "hm ~0.5")
      val durable = new InMemoryDurable
      durable.run(turn.workflowId)(
        tooledBody(
          entries,
          provider,
          new InMemoryUsageLedger,
          new StubProvider(),
          classifier,
          ws,
          tools(ws),
          5
        )
      )
      provider.requests.map(_.tools.map(_.name)) ==>
        Vector.fill(2)(Vector("topic", "peek", "poke"))
      def lastUser(r: ModelRequest): String =
        r.messages.collect { case Message.User(t) => t }.lastOption.getOrElse("")
      val tagged = provider.requests.map(lastUser)
      assert(
        tagged.headOption.exists(
          _.startsWith("hm ~0.5\n\n<grit_note>\nThe topic may have changed.")
        )
      )
      tagged.drop(1) ==> tagged.take(1)
      exchange(entries, turn).collect { case r: Message.ToolResult => r.content } ==>
        Vector(TurnVerdict.Noted, "alpha")
      durable.recordedSteps(turn.workflowId).dropWhile(_ != "ask:1") ==>
        Vector("ask:1", "record-verdict", "append", "summarise", "append-summary")
      agenda(entries).placements.getOrElse(turn.turnSeq, Vector.empty).map(_.by).lastOption ==>
        Some(Placement.Asked(Agenda.Verdict.Current, None))
    }

    test("unsure of the item, and topic called only in a later round: that is on the record") {
      val entries = new InMemoryEntryStore
      val classifier = new CountingClassifier
      Vector("hello", "knots? ~0.1").foreach { text =>
        runTurn(
          new InMemoryDurable,
          entries,
          new RecordingProvider,
          say(entries, text),
          classifier = classifier
        )
      }
      val ws = new Files(files)
      val provider = new Scripted((r, n) =>
        if (n == 0) Right(calling("", ("t1", "peek", "a.txt")))
        else if (n == 1)
          Right(
            calling("", ("t2", "peek", "a.txt")).copy(blocks =
              Vector(
                AssistantBlock.ToolCall(ToolCallId("v"), "topic", ujson.Obj("about" -> "new"))
              )
            )
          )
        else new StubProvider().complete(r)
      )
      val turn = say(entries, "hm ~0.5")
      new InMemoryDurable().run(turn.workflowId)(
        tooledBody(
          entries,
          provider,
          new InMemoryUsageLedger,
          new StubProvider(),
          classifier,
          ws,
          tools(ws),
          5
        )
      )
      agenda(entries).placements.getOrElse(turn.turnSeq, Vector.empty).map(_.by).lastOption ==>
        Some(
          Placement.Asked(
            Agenda.Verdict.Unreadable("answered without calling topic"),
            Some(
              "no topic call in the first reply; topic called only in a later round (1); not read"
            )
          )
        )
    }
  }
}
