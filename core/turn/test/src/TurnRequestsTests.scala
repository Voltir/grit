package grit.turn

import java.time.LocalDate

import grit.core.approval.Approval
import grit.core.document.InMemoryDocuments
import grit.core.durable.{InMemoryDurable, StepRecord}
import grit.core.files.InMemoryPieces
import grit.core.id.{ConversationId, EntryId, EntrySeq, ToolCallId, TurnRef, WorkflowId}
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.model.{
  AfterToolResult,
  Catalog,
  Known,
  Profile,
  Source,
  StrictSchemas,
  ToolGuidance
}
import grit.core.provider.ModelRequest
import grit.core.speech.Speaking
import grit.core.store.{
  Entry,
  EntryStore,
  InMemoryEntryStore,
  InMemoryModelProfileStore,
  InMemoryPrincipals,
  InMemoryUsageLedger,
  ModelProfileStore,
  Payload,
  StoreError,
  Tx
}
import grit.core.triage.InMemoryTriageStore
import grit.dbos.sql.TestTx

import utest.*

/** A turn's model requests rebuilt after the fact from what it recorded
  * ([[TurnRecord.requests]]), against what its provider was sent: a turn run over core's
  * in-memory durability and stores, then read back from its steps.
  */
object TurnRequestsTests extends TestSuite {
  import TurnFixtures.*

  private given Tx = TestTx.fake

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

  private val files = Map("a.txt" -> "alpha", "b.txt" -> "beta")

  /** `id`'s steps as a reader of DBOS sees them: a marker or a throw records no output. */
  private def steps(durable: InMemoryDurable, id: WorkflowId): Vector[StepRecord] =
    durable
      .history(id)
      .map(s =>
        StepRecord(
          s.name,
          s.outcome match {
            case InMemoryDurable.Outcome.Output(value) => Some(value)
            case InMemoryDurable.Outcome.Threw(_) | InMemoryDurable.Outcome.Marker => None
          },
          None
        )
      )

  /** The fixture turn's stores as a reader sees them, its entries `entries`, its documents
    * `documents`.
    */
  private def reads(
      entries: EntryStore,
      profiles: ModelProfileStore = profilesKept(),
      documents: InMemoryDocuments = new InMemoryDocuments
  ): TurnRecord.Reads =
    TurnRecord.Reads(
      hosting().conversations,
      entries,
      new InMemoryPrincipals,
      documents,
      new InMemoryPieces,
      Prompts,
      ToolSets,
      profiles
    )

  /** `turn`, answered by `provider` with `peek` and `poke` offered, in at most `calls` calls,
    * its requests' input bounded by `limit` when given, its message's placement asked of `classifier`,
    * its models `catalog`'s, its summary asked of `summarizer`; its steps.
    */
  private def answered(
      entries: InMemoryEntryStore,
      turn: TurnRef,
      provider: grit.core.provider.Provider^,
      calls: Int = 5,
      classifier: grit.core.classify.Classifier^ = NoClassifier,
      limit: Option[Tokens] = None,
      summarizer: grit.core.provider.Provider^ = new grit.models.StubProvider(),
      catalog: Catalog = TestCatalog,
      recipe: grit.core.recipe.TurnRecipe = grit.core.recipe.TurnRecipe.Shipped
  ): Vector[StepRecord] = {
    val durable = new InMemoryDurable
    val ws = new Files(files)
    durable.run(turn.workflowId)(
      tooledBody(
        entries,
        provider,
        new InMemoryUsageLedger,
        summarizer,
        classifier,
        ws,
        tools(ws),
        calls,
        limit = limit,
        catalog = catalog,
        recipe = recipe
      )
    )
    steps(durable, turn.workflowId)
  }

  /** A turn said "go", its models `catalog`'s, answered by `provider` with `peek` and `poke`
    * in at most two calls: the turn, its entries, the profiles it was pinned in, its steps.
    */
  private def pinnedRun(
      provider: grit.core.provider.Provider^,
      catalog: Catalog
  ): (TurnRef, InMemoryEntryStore, InMemoryModelProfileStore, Vector[StepRecord]) = {
    val entries = new InMemoryEntryStore
    val profiles = new InMemoryModelProfileStore
    val ws = new Files(files)
    val durable = new InMemoryDurable
    val turn = say(entries, "go")
    durable.run(turn.workflowId)(
      modelsBody(
        entries,
        new TurnModelsTests.Switching(provider, Right(catalog)),
        profiles,
        ws,
        tools(ws),
        calls = 2
      )
    )
    (turn, entries, profiles, steps(durable, turn.workflowId))
  }

  /** Each request rebuilt, the answer's as its round was noted. */
  private def sent(calls: TurnRecord.Calls): Vector[ModelRequest] =
    calls.looped.map(_.request) ++ calls.answered.map(_.on).toVector

  /** An entry store that no longer holds the entries at `gone`. */
  private final class Purged(underlying: EntryStore, gone: Set[EntrySeq]) extends EntryStore {
    def insert(entry: Entry)(using Tx^): Either[StoreError, Unit] = underlying.insert(entry)
    def get(id: EntryId)(using Tx^): Either[StoreError, Option[Entry]] =
      underlying.get(id).map(_.filterNot(e => gone.contains(e.seq)))
    def list(c: ConversationId)(using Tx^): Either[StoreError, Vector[Entry]] =
      underlying.list(c).map(_.filterNot(e => gone.contains(e.seq)))
    def at(c: ConversationId, seqs: Vector[EntrySeq])(using
        Tx^
    ): Either[StoreError, Vector[Entry]] =
      underlying.at(c, seqs).map(_.filterNot(e => gone.contains(e.seq)))
    def ofTurn(turn: TurnRef)(using Tx^): Either[StoreError, Vector[Entry]] =
      underlying.ofTurn(turn).map(_.filterNot(e => gone.contains(e.seq)))
    def lockNext(c: ConversationId)(using Tx^): Either[StoreError, EntryStore.Next] =
      underlying.lockNext(c)
  }

  val tests = Tests {
    test(
      "the requests rebuilt from a turn's record are those its provider was sent, call by call"
    ) {
      val entries = new InMemoryEntryStore
      val provider = new Scripted((_, n) =>
        Right(n match {
          case 0 => calling("looking", ("t1", "peek", "a.txt"))
          case 1 => calling("", ("t2", "peek", "b.txt"))
          case _ => calling("alpha and beta")
        })
      )
      val turn = say(entries, "read them")
      val recorded = answered(entries, turn, provider)
      val calls = TurnRecord.requests(turn, recorded, reads(entries))
      calls.map(c =>
        (c.looped.map(l => (l.round, l.reply)), c.answered.map(a => (a.round, a.reply)))
      ) ==>
        Right(
          (
            Vector((0, EntryId("call:c1:0:0")), (1, EntryId("call:c1:0:1"))),
            Some((2, turn.replyId))
          )
        )
      calls.map(sent(_)) ==> Right(provider.requests)
      calls.map(_.schemas) ==> Right(TurnRecord.Schemas.Sent)
    }

    test(
      "a carried turn's requests are rebuilt as sent, the turn it carries shown as that turn sent it"
    ) {
      val entries = new InMemoryEntryStore
      val first = new Scripted((_, n) =>
        Right(n match {
          case 0 => calling("looking", ("t1", "peek", "a.txt"))
          case _ => calling("alpha")
        })
      )
      answered(entries, say(entries, "read it"), first)
      val second = new Scripted((_, _) => Right(calling("and beta")))
      val turn = say(entries, "and b?")
      val recorded = answered(entries, turn, second)
      // The second request carries the first turn: its exchange, its result and its answer.
      second.requests.headOption.map(_.messages.size) ==> Some(7)
      TurnRecord.requests(turn, recorded, reads(entries)).map(sent(_)) ==>
        Right(second.requests)
    }
    test(
      "a turn's requests rebuilt under another window show it in place of the one the turn kept"
    ) {
      val entries = new InMemoryEntryStore
      val first = new Scripted((_, n) =>
        Right(n match {
          case 0 => calling("looking", ("t1", "peek", "a.txt"))
          case _ => calling("alpha")
        })
      )
      answered(entries, say(entries, "read it"), first)
      val second = new Scripted((_, _) => Right(calling("and beta")))
      val turn = say(entries, "and b?")
      val recorded = answered(entries, turn, second)
      val kept = entries.get(Turn.windowId(turn)).toOption.flatten.map(_.payload).collect {
        case w: Payload.Window => w
      }
      // The same turn drawn afresh with nothing before it: no carried first turn, so its own
      // messages follow a gap line.
      val alone = kept.map(w => w.copy(entries = Vector.empty, carry = None))
      val sentFirst = second.requests.headOption.map(_.messages).getOrElse(Vector.empty)
      alone.map(w =>
        TurnRecord.redrawn(turn, recorded, reads(entries), w).map(sent(_).map(_.messages))
      ) ==> Some(Right(Vector(grit.core.context.Shown.Gap +: sentFirst.drop(5))))
    }

    test(
      "a gated turn's requests are rebuilt as sent: its tools, and each round's note in its place"
    ) {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val provider = gatedScript
      val turn = say(entries, "read and post")
      val ws = new Files(files)
      durable.run(turn.workflowId)(
        tooledBody(
          entries,
          provider,
          new InMemoryUsageLedger,
          new grit.models.StubProvider(),
          NoClassifier,
          ws,
          gatedTools(ws),
          5
        )
      )
      val calls = TurnRecord.requests(turn, steps(durable, turn.workflowId), reads(entries))
      calls.map(sent(_).map(r => (r.system, r.tools.map(_.name)))) ==>
        Right(provider.requests.map(r => (r.system, r.tools.map(_.name))))
      calls.map(sent(_)) ==> Right(provider.requests)
    }

    test("a turn's hidden items are rebuilt as sent: stubs in their places until read") {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val provider = hidingScript
      val turn = say(entries, "read and post")
      val ws = new Files(files)
      durable.run(turn.workflowId)(
        tooledBody(
          entries,
          provider,
          new InMemoryUsageLedger,
          new grit.models.StubProvider(),
          NoClassifier,
          ws,
          gatedTools(ws),
          5
        )
      )
      val calls = TurnRecord.requests(turn, steps(durable, turn.workflowId), reads(entries))
      calls.map(sent(_)) ==> Right(provider.requests)
    }

    test(
      "a turn's budget's last call is rebuilt as sent, told it is the last, as its answer however its limits are read"
    ) {
      val entries = new InMemoryEntryStore
      val provider = new Scripted((_, n) =>
        Right(if (n == 0) calling("more", ("t", "peek", "a.txt")) else calling("done"))
      )
      val turn = say(entries, "go")
      val recorded = answered(entries, turn, provider, calls = 2)
      val calls = TurnRecord.requests(turn, recorded, reads(entries))
      calls.map(sent(_)) ==> Right(provider.requests)
      calls.map(_.answered.map(a => (a.last == a.on, a.on.messages.lastOption))) ==>
        Right(Some((true, Some(Message.User(TurnLoop.LastCall)))))
    }

    test(
      "a turn's summary is rebuilt as it was sent: on the turn's prefix under its own model, its answer forced or not, and alone under another"
    ) {
      Vector(SharedCatalog -> 2, SharedCatalog -> 5, TestCatalog -> 5).map { (catalog, calls) =>
        val entries = new InMemoryEntryStore
        val provider = new Scripted((_, n) =>
          Right(if (n == 0) calling("more", ("t", "peek", "a.txt")) else calling("done"))
        )
        val summarizer = new RecordingProvider
        val turn = say(entries, "go")
        val recorded =
          answered(entries, turn, provider, calls, summarizer = summarizer, catalog = catalog)
        val summary = summarizer.requests.headOption
        (
          TurnRecord.requests(turn, recorded, reads(entries)).map(_.summary) == Right(summary),
          summary.map(_.system == TurnSummary.AgendaSystem)
        )
      } ==> Vector((true, Some(false)), (true, Some(false)), (true, Some(true)))
    }

    test(
      "a turn briefed for one task that met its input limit is rebuilt with task_status on every call and its ending's notes in place"
    ) {
      val entries = new InMemoryEntryStore
      val provider = new Scripted((_, n) =>
        Right(
          (if (n < 4) calling("more", ("t", "peek", "a.txt")) else calling("done"))
            .copy(usage = Usage(Tokens(1000L + 600L * n), Tokens(2), Tokens.Zero, None))
        )
      )
      val turn = say(entries, "go")
      val recorded = answered(
        entries,
        turn,
        provider,
        calls = 12,
        limit = Some(Tokens(2500)),
        recipe = grit.core.recipe.TurnRecipe.Tasked
      )
      // The setting: five calls, the fourth told it was the last with tools and the fifth that
      // it was the last; task_status offered on every one.
      provider.requests.map(r =>
        (
          r.messages.contains(Message.User(TurnLoop.LimitTools)),
          r.messages.lastOption.contains(Message.User(TurnLoop.Ending)),
          r.tools.exists(_.name == "task_status")
        )
      ) ==> Vector(
        (false, false, true),
        (false, false, true),
        (false, false, true),
        (true, false, true),
        (true, true, true)
      )
      TurnRecord.requests(turn, recorded, reads(entries)).map(sent(_)) ==>
        Right(provider.requests)
    }

    test(
      "a turn briefed for one task is told once, from the call after its 40th in a row that only reads, that it has read enough, and is rebuilt so"
    ) {
      val entries = new InMemoryEntryStore
      val provider = new Scripted((_, n) =>
        Right(if (n < 45) calling("more", (s"t$n", "peek", "a.txt")) else calling("done"))
      )
      val turn = say(entries, "go")
      val recorded = answered(
        entries,
        turn,
        provider,
        calls = 60,
        recipe = grit.core.recipe.TurnRecipe.Tasked
      )
      val note = TurnLoop.ReadEnough(TurnLoop.ReadAfter)
      def told(r: ModelRequest): Int = r.messages.count {
        case Message.User(t) => t == note
        case Message.ToolResult(_, t, _) => t.endsWith(note)
        case _ => false
      }
      provider.requests.map(told) ==> Vector.fill(40)(0) ++ Vector.fill(6)(1)
      TurnRecord.requests(turn, recorded, reads(entries)).map(sent(_)) ==>
        Right(provider.requests)
    }

    test("a turn asked about its item is rebuilt with every call tagged and topic offered") {
      val entries = new InMemoryEntryStore
      val classifier = new CountingClassifier
      Vector("hello", "knots? ~0.1").foreach(text =>
        runTurn(
          new InMemoryDurable,
          entries,
          new RecordingProvider,
          say(entries, text),
          classifier = classifier
        )
      )
      val provider = new Scripted((r, n) =>
        if (n == 0)
          Right(
            calling("").copy(
              blocks = Vector(
                AssistantBlock.ToolCall(ToolCallId("v"), "topic", ujson.Obj("about" -> "current")),
                AssistantBlock.ToolCall(ToolCallId("t1"), "peek", ujson.Obj("path" -> "a.txt"))
              ),
              stop = StopReason.ToolUse
            )
          )
        else new grit.models.StubProvider().complete(r)
      )
      val turn = say(entries, "hm ~0.5")
      val recorded = answered(entries, turn, provider, classifier = classifier)
      // The setting: every call was tagged and offered topic.
      provider.requests.headOption.map(_.tools.map(_.name)) ==> Some(
        Vector("topic", "peek", "poke")
      )
      val calls = TurnRecord.requests(turn, recorded, reads(entries))
      calls.map(sent(_)) ==> Right(provider.requests)
    }

    test("a turn its classifier was sure of is rebuilt with topic offered and no tag") {
      val entries = new InMemoryEntryStore
      val classifier = new CountingClassifier
      Vector("hello", "knots? ~0.1").foreach(text =>
        runTurn(
          new InMemoryDurable,
          entries,
          new RecordingProvider,
          say(entries, text),
          classifier = classifier
        )
      )
      val provider = new RecordingProvider
      val turn = say(entries, "more ~0.9")
      val recorded = answered(entries, turn, provider, classifier = classifier)
      provider.requests.headOption.map(r => (r.tools.map(_.name), r.messages.lastOption)) ==>
        Some((Vector("topic", "peek", "poke"), Some(Message.User("more ~0.9"))))
      TurnRecord.requests(turn, recorded, reads(entries)).map(sent(_)) ==>
        Right(provider.requests)
    }

    test(
      "an asked turn's topic call naming an earlier topic reads and rebuilds as it did when earlier was an enum"
    ) {
      // A history recorded under the enum schema replays only because `topic`'s field names
      // and `about`'s values are unchanged: its recorded arguments read as they did.
      val entries = new InMemoryEntryStore
      val classifier = new CountingClassifier
      Vector("hello", "knots? ~0.1").foreach(text =>
        runTurn(
          new InMemoryDurable,
          entries,
          new RecordingProvider,
          say(entries, text),
          classifier = classifier
        )
      )
      val provider = new Scripted((r, n) =>
        if (n == 0)
          Right(
            calling("").copy(
              blocks = Vector(
                AssistantBlock.ToolCall(
                  ToolCallId("v"),
                  "topic",
                  ujson.Obj("about" -> "earlier", "earlier" -> "new topic (2)")
                )
              ),
              stop = StopReason.ToolUse
            )
          )
        else new grit.models.StubProvider().complete(r)
      )
      val turn = say(entries, "back ~0.5")
      val recorded = answered(entries, turn, provider, classifier = classifier)
      (
        agenda(entries).placed(turn.turnSeq),
        TurnRecord.requests(turn, recorded, reads(entries)).map(sent(_))
      ) ==> (
        Some(
          grit.core.agenda.Agenda.ItemId
            .openedBy(TurnRef(ConversationId("c1"), grit.core.id.TurnSeq(0)))
        ),
        Right(provider.requests)
      )
    }

    test("a heard turn's answer is its draft, rebuilt as its provider was sent it") {
      val w = speechWorld()
      val provider = new Scripted((_, _) => Right(said("It moved to Thursday.")))
      val durable = new InMemoryDurable
      durable.run(w.turn.workflowId)(
        turnBodyWith(
          w.entries,
          provider,
          new Before(w.entries),
          w.ledger,
          speech = TurnSpeech(Speaking.Within(speechLimits), w.store, w.deliveries),
          weighing = TurnWeighing(
            new InMemoryTriageStore(w.entries, NoPeriods),
            new Weighs(Left(grit.core.triage.Weighing.Unweighed.Unavailable))
          )
        )
      )
      val calls = TurnRecord.requests(w.turn, steps(durable, w.turn.workflowId), reads(w.entries))
      calls.map(_.answered.map(a => (a.reply, a.on))) ==>
        Right(Some((w.turn.draftId, provider.requests.head)))
    }

    test("a turn whose window names an entry since deleted is refused, naming its seq") {
      val w = speechWorld()
      val durable = new InMemoryDurable
      durable.run(w.turn.workflowId)(
        turnBodyWith(
          w.entries,
          new Scripted((_, _) => Right(said("It moved to Thursday."))),
          new Before(w.entries),
          w.ledger,
          speech = TurnSpeech(Speaking.Within(speechLimits), w.store, w.deliveries)
        )
      )
      val purged = new Purged(w.entries, Set(EntrySeq(0)))
      TurnRecord.requests(w.turn, steps(durable, w.turn.workflowId), reads(purged)) ==>
        Left("window names unknown entries at seqs: 0")
    }

    test(
      "a finished occasion's turn whose document is gone since is rebuilt with grit's note that it is no longer kept in its place"
    ) {
      val w = occasionWorld()
      val durable = new InMemoryDurable
      val provider = new RecordingProvider
      durable.run(w.turn.workflowId)(
        turnBodyWith(
          w.speech.entries,
          provider,
          new Before(w.speech.entries),
          w.speech.ledger,
          new Judge(Some((0.9, 0.9))),
          TurnSpeech(
            Speaking.Within(
              speechLimits.copy(occasions =
                Some(grit.core.speech.Occasions(grit.core.speech.Occasions.Suggested))
              )
            ),
            w.speech.store,
            w.speech.deliveries
          ),
          documents = w.documents
        )
      )
      w.speech.entries.list(w.turn.conversationId).toOption.toVector.flatten.collect {
        case Entry(_, _, _, _, _, Payload.Occasion(_, about, _), _, _) =>
          w.documents.forget(about)(using TestTx.fake)
      }
      val sent = provider.requests.headOption.map(_.messages)
      TurnRecord
        .requests(
          w.turn,
          steps(durable, w.turn.workflowId),
          reads(w.speech.entries, documents = w.documents)
        )
        .map(c => this.sent(c).headOption.map(_.messages)) ==>
        Right(
          sent.map(
            _.init :+ Message.User(
              "<grit_note>\nThe document this post is about is no longer kept, so it cannot be " +
                "shown. Write it from the occasion alone, or reply with exactly: pass\n</grit_note>"
            )
          )
        )
    }

    test("a turn whose call failed is rebuilt up to it, its calls before it as sent") {
      val entries = new InMemoryEntryStore
      val provider = new Scripted((_, n) =>
        if (n == 0) Right(calling("more", ("t", "peek", "a.txt")))
        else Left(grit.core.provider.ProviderError.Unavailable("HTTP 400"))
      )
      val turn = say(entries, "go")
      val recorded = answered(entries, turn, provider)
      TurnRecord
        .requests(turn, recorded, reads(entries))
        .map(c => (sent(c), c.answered, c.summary)) ==>
        Right((provider.requests.take(1), None, None))
    }

    test(
      "a turn guided in its system prompt and told in its last result is rebuilt as sent, its last call's refused reply and the call made again included"
    ) {
      val nick = Source.Declared("nick", LocalDate.of(2026, 9, 25))
      val pair = Profile(
        TestCatalog.policy.turn.first.assignment.ref,
        afterResult = Known.Of(AfterToolResult.InLastResult, nick),
        guidance = Known.Of(ToolGuidance.SystemLines, nick)
      )
      val provider = new Scripted((_, n) =>
        Right(if (n < 2) calling("more", (s"t$n", "peek", "a.txt")) else calling("done"))
      )
      val (turn, entries, profiles, recorded) =
        pinnedRun(provider, TestCatalog.overlaid(Vector(pair)))
      val calls = TurnRecord.requests(turn, recorded, reads(entries, profiles))
      // These models send the summary to the same provider: its fourth request.
      calls.map(sent(_)) ==> Right(provider.requests.take(3))
    }

    test(
      "a rebuilt turn names each message its window showed before its own, as sent: a carried declined call's reason told in its result"
    ) {
      val entries = new InMemoryEntryStore
      val ws = new Files(files)
      val first = new Scripted((_, n) =>
        Right(if (n == 0) calling("", ("t1", "poke", "a.txt")) else calling("alpha"))
      )
      val one = say(entries, "poke a")
      val durable = new InMemoryDurable
      val ledger = new InMemoryUsageLedger
      val stub = new grit.models.StubProvider()
      val atAsk = crashingAtAsk(entries)
      assertThrows[InMemoryDurable.Crash](
        durable.run(one.workflowId)(
          tooledBody(
            atAsk,
            first,
            ledger,
            stub,
            NoClassifier,
            ws,
            tools(ws),
            5,
            catalog = ToldCatalog
          )
        )
      )
      durable.send(
        one.workflowId,
        Approval.topic(ToolCallId("t1")),
        Approval.encode(Approval.Declined(Some("not that file")))
      )
      val _ = durable.run(one.workflowId)(
        tooledBody(
          entries,
          first,
          ledger,
          stub,
          NoClassifier,
          ws,
          tools(ws),
          5,
          catalog = ToldCatalog
        )
      )
      val second = new Scripted((_, _) => Right(calling("and beta")))
      val turn = say(entries, "and b?")
      val recorded = answered(entries, turn, second, catalog = ToldCatalog)
      val calls = TurnRecord.requests(turn, recorded, reads(entries))
      // The carried turn: its dated line, its message, its call, its result with the person's
      // reason told in it (a message fewer than its entries), and its answer.
      calls.map(_.window) ==> Right(Vector.fill(5)(TurnRecord.WindowMessage.Recalled))
      calls.map(sent(_)) ==> Right(second.requests)
      second.requests.map(_.messages.lift(5).collect { case Message.User(t) => t.take(29) }) ==>
        Vector(Some("The message you are answering"))
    }

    test("a turn under a pair that enforces strict schemas says its schemas are recorded") {
      val pair = Profile(
        TestCatalog.policy.turn.first.assignment.ref,
        strict = Known.Of(
          StrictSchemas.Enforced,
          Source.Declared("nick", LocalDate.of(2026, 9, 25))
        )
      )
      val provider = new Scripted((_, _) => Right(calling("done")))
      val (turn, entries, profiles, recorded) =
        pinnedRun(provider, TestCatalog.overlaid(Vector(pair)))
      TurnRecord.requests(turn, recorded, reads(entries, profiles)).map(_.schemas) ==>
        Right(TurnRecord.Schemas.Recorded)
    }
  }
}
