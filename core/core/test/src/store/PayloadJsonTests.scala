package grit.core.store

import grit.core.agenda.{Agenda, Placement, Weights}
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
import grit.core.occasion.{OccasionKey, TestOccasions}
import grit.core.period.{CloseReason, Closing, Probability, TestClosings}
import grit.core.place.Place

import utest.*

object PayloadJsonTests extends TestSuite {

  private val assistant: Message.Assistant = Message.Assistant(
    Vector(
      AssistantBlock.Reasoning("thinking", Some(ujson.Arr(ujson.Obj("type" -> "reasoning.text")))),
      AssistantBlock.Reasoning("", None),
      AssistantBlock.Text("hi"),
      AssistantBlock.ToolCall(ToolCallId("c1"), "grep", ujson.Obj("q" -> "x"))
    ),
    StopReason.Other("weird"),
    Usage(Tokens(10), Tokens(5), Tokens(2), Some(BigDecimal("0.000123"))),
    "openai/gpt-5-mini"
  )

  private val closing: Closing = TestClosings.prose("Small talk.", Some("none"))

  private val samples: Seq[Message] = Seq(
    Message.User("hello"),
    assistant,
    assistant
      .copy(stop = StopReason.EndTurn, usage = Usage(Tokens(1), Tokens(1), Tokens.Zero, None)),
    Message.ToolResult(ToolCallId("c1"), "no matches", isError = true),
    assistant.copy(upstream = Some("Fireworks"))
  )

  private val occasion: Payload = Payload.Occasion(
    TestOccasions.Brief,
    DocumentVersionId.of(7).getOrElse(throw new java.lang.AssertionError("7")),
    OccasionKey.of("ahead:standup:2026-11-19").getOrElse(throw new java.lang.AssertionError("key"))
  )

  // These pin the stored form: every entry row is written in it, so a change
  // that would make existing rows unreadable fails here first.
  val tests = Tests {
    test("user message") {
      PayloadJson.write(Payload.Message(Message.User("hello"))).render() ==>
        """{"kind":"message","message":{"role":"user","text":"hello"}}"""
    }

    test("assistant message") {
      PayloadJson.write(Payload.Message(assistant)).render() ==>
        """{"kind":"message","message":{"role":"assistant","blocks":[""" +
        """{"type":"reasoning","text":"thinking","replay":[{"type":"reasoning.text"}]},""" +
        """{"type":"reasoning","text":""},{"type":"text","text":"hi"},""" +
        """{"type":"tool_call","id":"c1","name":"grep","arguments":{"q":"x"}}],""" +
        """"usage":{"input":10,"output":5,"cachedInput":2,"costUsd":"0.000123"},""" +
        """"model":"openai/gpt-5-mini","stop":"other","stopRaw":"weird"}}"""
    }

    test("assistant message with the upstream that served it") {
      PayloadJson.write(Payload.Message(assistant.copy(upstream = Some("Fireworks")))).render() ==>
        """{"kind":"message","message":{"role":"assistant","blocks":[""" +
        """{"type":"reasoning","text":"thinking","replay":[{"type":"reasoning.text"}]},""" +
        """{"type":"reasoning","text":""},{"type":"text","text":"hi"},""" +
        """{"type":"tool_call","id":"c1","name":"grep","arguments":{"q":"x"}}],""" +
        """"usage":{"input":10,"output":5,"cachedInput":2,"costUsd":"0.000123"},""" +
        """"model":"openai/gpt-5-mini","upstream":"Fireworks","stop":"other","stopRaw":"weird"}}"""
    }

    test(
      "an assistant's cache writes are written only when there are some, and read as none when absent"
    ) {
      // Rows and step outputs written before cache writes were kept must read back, and
      // re-encode byte for byte: the key is absent at 0, and cache reads keep their old key.
      val wrote = assistant.copy(usage = assistant.usage.copy(cacheWrite = Tokens(7)))
      val written = PayloadJson.write(Payload.Message(wrote)).render()
      assert(
        written.contains(""""usage":{"input":10,"output":5,"cachedInput":2,"cacheWrite":7,""")
      )
      PayloadJson.read(ujson.read(written)) ==> Right(Payload.Message(wrote))
      PayloadJson.read(PayloadJson.write(Payload.Message(assistant))) ==>
        Right(Payload.Message(assistant))
    }

    test(
      "an assistant's thinking is written only when reported, and read as not reported when absent"
    ) {
      // As cache writes: what was written before thinking was kept reads back and re-encodes
      // byte for byte.
      val thought = assistant.copy(usage = assistant.usage.copy(thinking = Some(Tokens(4))))
      val written = PayloadJson.write(Payload.Message(thought)).render()
      assert(written.contains(""""thinking":4"""))
      PayloadJson.read(ujson.read(written)) ==> Right(Payload.Message(thought))
      PayloadJson.write(Payload.Message(assistant)).render().contains("\"thinking\":") ==> false
    }

    test("tool result") {
      PayloadJson.write(Payload.Message(samples(3))).render() ==>
        """{"kind":"message","message":{"role":"tool_result","callId":"c1",""" +
        """"content":"no matches","isError":true}}"""
    }

    test("heard message") {
      val heard = Payload.Heard("standup moves to 10:00")
      val stored = """{"kind":"heard","text":"standup moves to 10:00"}"""
      PayloadJson.write(heard).render() ==> stored
      PayloadJson.read(ujson.read(stored)) ==> Right(heard)
    }

    test("a post a conversation begins with is stored under its own kind") {
      val posted = Payload.Posted("The engine's open issues.")
      val stored = """{"kind":"posted","text":"The engine's open issues."}"""
      PayloadJson.write(posted).render() ==> stored
      PayloadJson.read(ujson.read(stored)) ==> Right(posted)
    }

    test("a continuation at its limit is stored with no reason, as rows were before reasons") {
      val note = Payload.Continuation(TurnSeq(7), 2, WentOn.AtLimit, CheckoutState.Unread)
      val stored = """{"kind":"continuation","task":7,"turn":2}"""
      PayloadJson.write(note).render() ==> stored
      PayloadJson.read(ujson.read(stored)) ==> Right(note)
    }

    test(
      "a continuation keeps what was read of its checkout, its diff and its failed command, each piece only when read; a row without them reads as nothing read"
    ) {
      val diff = CheckoutState.Diff.of("origin/main", " a.scala | 2 +-", Vector("b.txt"), 3)
      val failed = CheckoutState.Failed.of("make test", Some(2), "4\t[error] boom")
      val both =
        Payload.Continuation(TurnSeq(7), 2, WentOn.AtLimit, CheckoutState(Some(diff), Some(failed)))
      val killed = Payload.Continuation(
        TurnSeq(7),
        2,
        WentOn.Unpushed,
        CheckoutState(None, Some(CheckoutState.Failed.of("make test", None, "x")))
      )
      val stored = """{"kind":"continuation","task":7,"turn":2,"checkout":{"diff":""" +
        """{"base":"origin/main","stat":" a.scala | 2 +-","untracked":["b.txt"],"more":3},""" +
        """"failed":{"command":"make test","exit":2,"lines":"4\t[error] boom"}}}"""
      val old = """{"kind":"continuation","task":7,"turn":2,"reason":{"kind":"unpushed"}}"""
      (
        PayloadJson.write(both).render(),
        PayloadJson.read(ujson.read(stored)),
        PayloadJson.read(PayloadJson.write(killed)),
        PayloadJson.read(ujson.read(old))
      ) ==> (
        stored,
        Right(both),
        Right(killed),
        Right(Payload.Continuation(TurnSeq(7), 2, WentOn.Unpushed, CheckoutState.Unread))
      )
    }

    test(
      "a continuation after a branch not offered is stored as unpushed or unopened, and read back"
    ) {
      val unpushed = Payload.Continuation(TurnSeq(7), 2, WentOn.Unpushed, CheckoutState.Unread)
      val unopened = Payload.Continuation(TurnSeq(7), 3, WentOn.Unopened, CheckoutState.Unread)
      val stored = Vector(
        """{"kind":"continuation","task":7,"turn":2,"reason":{"kind":"unpushed"}}""",
        """{"kind":"continuation","task":7,"turn":3,"reason":{"kind":"unopened"}}"""
      )
      (
        Vector(unpushed, unopened).map(PayloadJson.write(_).render()),
        stored.map(s => PayloadJson.read(ujson.read(s)))
      ) ==> (stored, Vector(Right(unpushed), Right(unopened)))
    }

    test("a continuation for findings round-trips") {
      val findings = WentOn.Findings.of("fix the doc").fold(e => sys.error(e), identity)
      val note = Payload.Continuation(TurnSeq(7), 2, findings, CheckoutState.Unread)
      val stored = """{"kind":"continuation","task":7,"turn":2,""" +
        """"reason":{"kind":"findings","text":"fix the doc"}}"""
      (PayloadJson.write(note).render(), PayloadJson.read(ujson.read(stored))) ==>
        (stored, Right(note))
    }

    test("a continuation's waiter round-trips, and one without a waiter writes as before") {
      val findings = WentOn.Findings.of("fix the doc").fold(e => sys.error(e), identity)
      val waiter = TurnRef(ConversationId("0190a000-0000-7000-8000-000000000001"), TurnSeq(3))
      val waiting =
        Payload.Continuation(TurnSeq(7), 2, findings, CheckoutState.Unread, Some(waiter))
      val stored = """{"kind":"continuation","task":7,"turn":2,""" +
        """"reason":{"kind":"findings","text":"fix the doc"},""" +
        """"waiter":{"conversation":"0190a000-0000-7000-8000-000000000001","turn":3}}"""
      val plain = Payload.Continuation(TurnSeq(7), 2, findings, CheckoutState.Unread)
      (
        PayloadJson.write(waiting).render(),
        PayloadJson.read(ujson.read(stored)),
        PayloadJson.write(plain).render(),
        PayloadJson.read(PayloadJson.write(plain))
      ) ==> (
        stored,
        Right(waiting),
        """{"kind":"continuation","task":7,"turn":2,"reason":{"kind":"findings","text":"fix the doc"}}""",
        Right(plain)
      )
    }

    test("a stored continuation whose waiter names no turn is refused") {
      Vector(
        """"waiter":3""",
        """"waiter":{"turn":3}""",
        """"waiter":{"conversation":"0190a000-0000-7000-8000-000000000001"}""",
        """"waiter":{"conversation":"","turn":3}""",
        """"waiter":{"conversation":"c","turn":"3"}""",
        """"waiter":{"conversation":"c","turn":-1}"""
      ).map(w => PayloadJson.read(ujson.read(s"""{"kind":"continuation","task":7,"turn":2,$w}""")))
        .map(_.isLeft) ==> Vector.fill(6)(true)
    }

    test("a stored findings reason with a blank text is refused") {
      val stored = """{"kind":"continuation","task":1,"turn":2,""" +
        """"reason":{"kind":"findings","text":"  "}}"""
      PayloadJson.read(ujson.read(stored)) ==> Left("the findings are empty")
    }

    test("an occasion is stored by its brief, its document's version and its key, and read back") {
      val note = occasion
      val stored =
        """{"kind":"occasion","brief":"Say what the room planned, from the document.","about":7,"key":"ahead:standup:2026-11-19"}"""
      (
        PayloadJson.write(note).render(),
        PayloadJson.read(ujson.read(stored)),
        PayloadJson
          .read(ujson.read(stored.replace("Say what the room planned, from the document.", " ")))
          .isLeft
      ) ==> (stored, Right(note), true)
    }

    test(
      "a spawned child's root is stored by its type, its brief and its spend cap, and read back; a cap not above zero is refused"
    ) {
      val note = Payload.Spawn(
        AgentType.of("coder").fold(e => sys.error(e), identity),
        "Fix the typo in README.md.",
        SpendCap.of(BigDecimal("0.075")).fold(e => sys.error(e), identity)
      )
      val stored =
        """{"kind":"spawn","agent":"coder","brief":"Fix the typo in README.md.","spendCap":"0.075"}"""
      (
        PayloadJson.write(note).render(),
        PayloadJson.read(ujson.read(stored)),
        PayloadJson.read(ujson.read(stored.replace("0.075", "0")))
      ) ==> (
        stored,
        Right(note),
        Left("a spend cap is a number of dollars above zero, not 0")
      )
    }

    test(
      "a run's acceptance check is stored as its words and read back; a note stored without one reads as having none"
    ) {
      val check = Argv.of("./mill", "grit.core.test", "--quiet").fold(e => sys.error(e), identity)
      val note = Payload.Spawn(
        AgentType.of("coder").fold(e => sys.error(e), identity),
        "Fix the typo in README.md.",
        SpendCap.of(BigDecimal("0.075")).fold(e => sys.error(e), identity),
        Some(check)
      )
      val stored =
        """{"kind":"spawn","agent":"coder","brief":"Fix the typo in README.md.","spendCap":"0.075","check":["./mill","grit.core.test","--quiet"]}"""
      val older = """{"kind":"spawn","agent":"coder","brief":"Fix it.","spendCap":"0.075"}"""
      (
        PayloadJson.write(note).render(),
        PayloadJson.read(ujson.read(stored)),
        PayloadJson.read(ujson.read(older)).map {
          case p: Payload.Spawn => p.check; case _ => None
        },
        PayloadJson.read(
          ujson.read(stored.replace("""["./mill","grit.core.test","--quiet"]""", "[]"))
        )
      ) ==> (stored, Right(note), Right(None), Left("a command has no words"))
    }

    test("an occasion says nothing and counts nothing spoken") {
      (occasion.said, occasion.spoken) ==> (None, 0L)
    }

    test("a continuation after a failed check keeps its command, exit code and output") {
      val command = TestWentOn.command("make test")
      val failed = Payload.Continuation(
        TurnSeq(7),
        3,
        WentOn.failed(command, Some(2), "1 failed"),
        CheckoutState.Unread
      )
      val stopped = Payload.Continuation(
        TurnSeq(7),
        3,
        WentOn.failed(command, None, "slow"),
        CheckoutState.Unread
      )
      val stored = """{"kind":"continuation","task":7,"turn":3,"reason":""" +
        """{"kind":"check-failed","command":"make test","exit":2,"tail":"1 failed"}}"""
      (
        PayloadJson.write(failed).render(),
        PayloadJson.read(ujson.read(stored)),
        PayloadJson.read(PayloadJson.write(stopped))
      ) ==> (stored, Right(failed), Right(stopped))
    }

    test("a continuation's reason is refused when unknown, or its output over its bound") {
      def reason(r: String) =
        ujson.read(s"""{"kind":"continuation","task":7,"turn":3,"reason":$r}""")
      val long = "x\n" * (WentOn.TailLines + 1)
      (
        PayloadJson.read(reason("""{"kind":"bored"}""")).isLeft,
        PayloadJson
          .read(
            reason(ujson.Obj("kind" -> "check-failed", "command" -> "t", "tail" -> long).render())
          )
          .isLeft,
        PayloadJson
          .read(
            reason(ujson.Obj("kind" -> "check-failed", "command" -> "", "tail" -> "x").render())
          )
          .isLeft
      ) ==> (true, true, true)
    }

    test("draft: an assistant's message under its own kind, and nothing else read as one") {
      val reply: Message.Assistant = Message.Assistant(
        Vector(AssistantBlock.Text("the freeze moved to Thursday")),
        StopReason.EndTurn,
        Usage(Tokens(3), Tokens(2), Tokens.Zero, None),
        "m"
      )
      val stored =
        """{"kind":"draft","message":{"role":"assistant","blocks":[""" +
          """{"type":"text","text":"the freeze moved to Thursday"}],""" +
          """"usage":{"input":3,"output":2,"cachedInput":0},"model":"m","stop":"end_turn"}}"""
      PayloadJson.write(Payload.Draft(reply)).render() ==> stored
      PayloadJson.read(ujson.read(stored)) ==> Right(Payload.Draft(reply))
      PayloadJson.read(
        ujson.read("""{"kind":"draft","message":{"role":"user","text":"hi"}}""")
      ) ==> Left("a draft holds an assistant's message")
    }

    test("summary") {
      PayloadJson.write(Payload.Summary("Asked X; decided Y.")).render() ==>
        """{"kind":"summary","text":"Asked X; decided Y."}"""
    }

    test("query") {
      PayloadJson.write(Payload.Query("postgres sqlite decision")).render() ==>
        """{"kind":"query","text":"postgres sqlite decision"}"""
    }

    test("window") {
      // Stored data: a window without sections or documents is written byte for byte as it
      // was before either existed, and every window written then reads back.
      val written = """{"kind":"window","entries":[0,1],"recalled":[3]}"""
      val window =
        Payload.Window(Vector(EntrySeq(0), EntrySeq(1)), Vector(TurnSeq(3)), carry = None)
      PayloadJson.write(window).render() ==> written
      PayloadJson.read(ujson.read(written)) ==> Right(window)
    }

    test("a window with nearby sections keeps them under their place, as written") {
      // Stored data: a window without sections keeps the form above, byte for byte.
      val api = Place.read("fs:/home/nick/api").fold(e => sys.error(e), identity)
      val window = Payload.Window(
        Vector(EntrySeq(0)),
        Vector.empty,
        Vector(Nearby.Open(ConversationId("c9"), api, Vector(EntrySeq(5), EntrySeq(6)))),
        carry = None
      )
      PayloadJson.write(window).render() ==>
        """{"kind":"window","entries":[0],"recalled":[],""" +
        """"nearby":[{"conversation":"c9","place":"fs:/home/nick/api","entries":[5,6]}]}"""
      PayloadJson.read(ujson.read(PayloadJson.write(window).render())) ==> Right(window)
    }

    test("a window's documents are stored by version after its sections, and read back") {
      val api = Place.read("fs:/home/nick/api").fold(e => sys.error(e), identity)
      val versions = Vector(7L, 3L).flatMap(DocumentVersionId.of)
      val window = Payload.Window(
        Vector(EntrySeq(0)),
        Vector.empty,
        Vector(Nearby.Open(ConversationId("c9"), api, Vector(EntrySeq(5)))),
        versions,
        carry = None
      )
      PayloadJson.write(window).render() ==>
        """{"kind":"window","entries":[0],"recalled":[],""" +
        """"nearby":[{"conversation":"c9","place":"fs:/home/nick/api","entries":[5]}],""" +
        """"documents":[7,3]}"""
      PayloadJson.read(ujson.read(PayloadJson.write(window).render())) ==> Right(window)
      val bare =
        Payload.Window(Vector(EntrySeq(0)), Vector.empty, Vector.empty, versions, carry = None)
      PayloadJson.write(bare).render() ==>
        """{"kind":"window","entries":[0],"recalled":[],"documents":[7,3]}"""
      PayloadJson
        .read(ujson.read("""{"kind":"window","entries":[0],"recalled":[],"documents":[0]}"""))
        .isLeft ==> true
    }

    test(
      "a window record keeps how it is carried, the record it follows, its cost and its turn's lines, and one kept without reads as never carried"
    ) {
      // Pins the stored form: a later turn reads these bytes back to show this one again.
      val carry = Payload.Carry(Some(EntryId("window:w1")), Tokens(42), Some("said"), Some("tag"))
      val appended = Payload.Window(Vector(EntrySeq(3)), Vector.empty, carry = Some(carry))
      val boundary =
        Payload.Window(
          Vector(EntrySeq(0)),
          Vector.empty,
          carry = Some(Payload.Carry(None, Tokens(7), None, None))
        )
      val stored = PayloadJson.write(appended).render()
      val older = """{"kind":"window","entries":[0],"recalled":[]}"""
      (
        stored,
        PayloadJson.read(ujson.read(stored)),
        PayloadJson.write(boundary).render(),
        PayloadJson.read(PayloadJson.write(boundary)),
        PayloadJson.read(ujson.read(older))
      ) ==> (
        """{"kind":"window","entries":[3],"recalled":[],"carry":{"after":"window:w1","cost":42,"dated":"said","tag":"tag"}}""",
        Right(appended),
        """{"kind":"window","entries":[0],"recalled":[],"carry":{"cost":7}}""",
        Right(boundary),
        Right(Payload.Window(Vector(EntrySeq(0)), Vector.empty, carry = None))
      )
    }

    test(
      "a boundary's brief is stored by version and its digest as text, and a window without either as before"
    ) {
      val brief = DocumentVersionId.of(9).toRight("version")
      val shown = brief.map { b =>
        Payload.Window(
          Vector(EntrySeq(0)),
          Vector.empty,
          carry = Some(Payload.Carry(None, Tokens(7), None, None)),
          brief = Some(b),
          sessionLog = Some("Committed a1b2c3d Keep a brief.")
        )
      }
      val plain = Payload.Window(Vector(EntrySeq(0)), Vector.empty, carry = None)
      (
        shown.map(w => PayloadJson.write(w).render()),
        shown.flatMap(w => PayloadJson.read(PayloadJson.write(w))),
        PayloadJson.write(plain).render(),
        PayloadJson
          .read(ujson.read("""{"kind":"window","entries":[0],"recalled":[],"brief":0}"""))
          .left
          .toOption
      ) ==> (
        Right(
          """{"kind":"window","entries":[0],"recalled":[],"carry":{"cost":7},"brief":9,"digest":"Committed a1b2c3d Keep a brief."}"""
        ),
        shown,
        """{"kind":"window","entries":[0],"recalled":[]}""",
        Some("a document version is a whole number from 1")
      )
    }

    test(
      "a boundary's task is stored by its entry's seq, and a window stored without one reads as holding none"
    ) {
      // The "task" key is stored in every window record a continuation's boundary keeps.
      val held =
        Payload.Window(Vector(EntrySeq(3)), Vector.empty, carry = None, task = Some(EntrySeq(0)))
      (
        PayloadJson.write(held).render(),
        PayloadJson.read(PayloadJson.write(held)),
        PayloadJson.read(ujson.read("""{"kind":"window","entries":[3],"recalled":[]}""")),
        PayloadJson
          .read(ujson.read("""{"kind":"window","entries":[3],"recalled":[],"task":-1}"""))
          .left
          .toOption
      ) ==> (
        """{"kind":"window","entries":[3],"recalled":[],"task":0}""",
        Right(held),
        Right(held.copy(task = None)),
        Some("an entry seq is not a non-negative whole number")
      )
    }

    test("a turn's last prefix is stored as its count of messages and its digest, and read back") {
      // A later turn compares its own digest with these bytes to carry the turn (ADR 0052).
      val prefix = Payload.Prefix(4, Sha256.text("abc"))
      val stored = PayloadJson.write(prefix).render()
      (stored, PayloadJson.read(ujson.read(stored))) ==> (
        """{"kind":"prefix","messages":4,"digest":"ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"}""",
        Right(prefix)
      )
    }

    test("a prefix's pair is stored as a catalog writes a pair, and read back") {
      // A later turn carries only to the pair the prefix went to (ADR 0052).
      val pair = grit.core.model.ModelRef(
        grit.core.model.ModelId.of("anthropic/claude-sonnet").getOrElse(sys.error("id")),
        grit.core.model.Upstream.of("anthropic")
      )
      val prefix = Payload.Prefix(4, Sha256.text("abc"), Some(pair))
      val stored = PayloadJson.write(prefix).render()
      (stored, PayloadJson.read(ujson.read(stored))) ==> (
        """{"kind":"prefix","messages":4,"digest":"ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",""" +
          """"pair":{"model":"anthropic/claude-sonnet","upstream":"anthropic"}}""",
        Right(prefix)
      )
    }

    test(
      "a window's pieces are stored by id with their counts of further matches after its documents, and read back; one stored without them holds none"
    ) {
      val versions = Vector(7L).flatMap(DocumentVersionId.of)
      val pieces = Vector(12L, 4L).flatMap(PieceId.of).zip(Vector(2, 0))
      val window = Payload.Window(
        Vector(EntrySeq(0)),
        Vector.empty,
        Vector.empty,
        versions,
        pieces,
        carry = None
      )
      val stored = PayloadJson.write(window).render()
      val older = """{"kind":"window","entries":[0],"recalled":[],"documents":[7]}"""
      (
        stored,
        PayloadJson.read(ujson.read(stored)),
        PayloadJson.read(ujson.read(older)),
        PayloadJson
          .read(ujson.read("""{"kind":"window","entries":[0],"recalled":[],"pieces":[0]}"""))
          .isLeft
      ) ==> (
        """{"kind":"window","entries":[0],"recalled":[],"documents":[7],"pieces":[{"id":12,"more":2},{"id":4,"more":0}]}""",
        Right(window),
        Right(
          Payload.Window(Vector(EntrySeq(0)), Vector.empty, Vector.empty, versions, carry = None)
        ),
        true
      )
    }

    test("a closed nearby section is stored with its closing, and read back") {
      // Stored data: an open section keeps the form above; a closed one names its closing.
      val thread = Place.read("slack:T1/C1/1.0").fold(e => sys.error(e), identity)
      val window = Payload.Window(
        Vector(EntrySeq(0)),
        Vector.empty,
        Vector(Nearby.Closed(ConversationId("c9"), thread, EntrySeq(8))),
        carry = None
      )
      PayloadJson.write(window).render() ==>
        """{"kind":"window","entries":[0],"recalled":[],""" +
        """"nearby":[{"conversation":"c9","place":"slack:T1/C1/1.0","closing":8}]}"""
      PayloadJson.read(ujson.read(PayloadJson.write(window).render())) ==> Right(window)
    }

    test("a strand section is stored marked as one, and read back; an unmarked one is open") {
      val thread = Place.read("slack:T/C1/1.0").fold(e => sys.error(e), identity)
      val along: Payload.Window = Payload.Window(
        Vector(EntrySeq(0)),
        Vector.empty,
        Vector(Nearby.Along(ConversationId("c9"), thread, Vector(EntrySeq(5), EntrySeq(6)))),
        carry = None
      )
      val json = PayloadJson.write(along)
      // The stored mark: windows recorded with a strand must keep reading as one.
      json("nearby")(0)("strand") ==> ujson.True
      PayloadJson.read(json) ==> Right(along)
      json("nearby")(0).obj.remove("strand")
      PayloadJson.read(json) ==> Right(
        along.copy(nearby =
          Vector(Nearby.Open(ConversationId("c9"), thread, Vector(EntrySeq(5), EntrySeq(6))))
        )
      )
    }

    test("an asked section is stored marked as one, and read back as one") {
      val thread = Place.read("slack:T/C2/3.0").fold(e => sys.error(e), identity)
      val asked: Payload.Window = Payload.Window(
        Vector(EntrySeq(0)),
        Vector.empty,
        Vector(Nearby.Asked(ConversationId("c9"), thread, Vector(EntrySeq(5), EntrySeq(6)))),
        carry = None
      )
      val json = PayloadJson.write(asked)
      json("nearby")(0)("asked") ==> ujson.True
      PayloadJson.read(json) ==> Right(asked)
    }

    test("agenda") {
      PayloadJson
        .write(
          Payload.Agenda(
            Vector(
              Agenda.Event.Opened(Agenda.ItemId("t1")),
              Agenda.Event
                .Placed(TurnSeq(2), Weights.same(Agenda.ItemId("t1"), 0.5), Placement.First)
            )
          )
        )
        .render() ==>
        """{"kind":"topic","events":[{"event":"opened","topic":"t1"},""" +
        """{"event":"placed","turn":2,"weights":[["t1",0.5]],"elsewhere":0.5,"by":{"kind":"first"}}]}"""
    }

    test("exchange, result, attempt and ask") {
      val result: Message.ToolResult =
        Message.ToolResult(ToolCallId("c1"), "no matches", isError = true)
      // The message inside, as a plain message's; only the kind differs.
      PayloadJson.write(Payload.Exchange(assistant))("message") ==>
        PayloadJson.write(Payload.Message(assistant))("message")
      PayloadJson.write(Payload.Exchange(assistant))("kind") ==> ujson.Str("exchange")
      PayloadJson.write(Payload.Exchange(assistant)).obj.keySet ==> Set("kind", "message")
      PayloadJson.write(Payload.Result(result, "search \"x\" .")).render() ==>
        """{"kind":"exchange","message":{"role":"tool_result","callId":"c1",""" +
        """"content":"no matches","isError":true},"shown":"search \"x\" ."}"""
      // A result kept before calls were shown reads, its call's id in the call's place.
      PayloadJson.read(
        ujson.read(
          """{"kind":"exchange","message":{"role":"tool_result","callId":"c1",""" +
            """"content":"no matches","isError":true}}"""
        )
      ) ==> Right(Payload.Result(result, "c1"))
      PayloadJson.read(
        ujson.Obj("kind" -> "exchange", "message" -> ujson.Obj("role" -> "user", "text" -> "hi"))
      ) ==> Left("an exchange holds no user message")
      PayloadJson.write(Payload.Attempt(ToolCallId("c1"))).render() ==>
        """{"kind":"attempt","call":"c1"}"""
      PayloadJson.write(Payload.Ask(ToolCallId("c1"), "Run ls")).render() ==>
        """{"kind":"ask","call":"c1","shown":"Run ls"}"""
    }

    test("a declined call's reason is kept by its call, and reads back") {
      val declined = Payload.Declined(ToolCallId("c1"), "not that file")
      PayloadJson.write(declined).render() ==>
        """{"kind":"declined","call":"c1","reason":"not that file"}"""
      PayloadJson.read(PayloadJson.write(declined)) ==> Right(declined)
    }

    test("an ask keeps its until as an instant; an ask recorded without until reads with none") {
      val until = java.time.Instant.parse("2026-10-21T18:30:00Z")
      PayloadJson.write(Payload.Ask(ToolCallId("c1"), "Run ls", Some(until))).render() ==>
        """{"kind":"ask","call":"c1","shown":"Run ls","until":"2026-10-21T18:30:00Z"}"""
      PayloadJson.read(
        ujson.read("""{"kind":"ask","call":"c1","shown":"Run ls","until":"2026-10-21T18:30:00Z"}""")
      ) ==> Right(Payload.Ask(ToolCallId("c1"), "Run ls", Some(until)))
      PayloadJson.read(ujson.read("""{"kind":"ask","call":"c1","shown":"Run ls"}""")) ==>
        Right(Payload.Ask(ToolCallId("c1"), "Run ls", None))
      PayloadJson
        .read(
          ujson.read("""{"kind":"ask","call":"c1","shown":"Run ls","until":"tomorrow"}""")
        )
        .isLeft ==> true
    }

    test("closed") {
      PayloadJson.write(Payload.Closed(PeriodSeq.First, CloseReason.Lapsed, closing)).render() ==>
        """{"kind":"closed","period":1,"reason":"lapsed","closing":""" +
        """{"v":3,"flows":{"prose":"Small talk.","outcome":"none","changes":[]},"balance":{"open":[],"standing":[],"topics":[]}}}"""
      // A pin of the stored form: a resolved close keeps its confidence beside its reason, and
      // a closing entry outlives every raw entry of its period.
      val resolved = CloseReason.Resolved(
        Probability.of(0.86).getOrElse(throw new java.lang.AssertionError("p"))
      )
      PayloadJson.write(Payload.Closed(PeriodSeq.First, resolved, closing)).render() ==>
        """{"kind":"closed","period":1,"reason":"resolved","confidence":0.86,"closing":""" +
        """{"v":3,"flows":{"prose":"Small talk.","outcome":"none","changes":[]},"balance":{"open":[],"standing":[],"topics":[]}}}"""
      PayloadJson.read(
        ujson.read(
          """{"kind":"closed","period":1,"reason":"resolved","closing":{"v":2,"flows":{"prose":"x"}}}"""
        )
      ) ==> Left("a resolved close has no confidence")
      // An unearned close, as a period only heard and kept nothing of closes (ADR 0020).
      val unearned = Payload.Closed(PeriodSeq.First, CloseReason.Unearned, closing)
      PayloadJson.write(unearned).render() ==>
        """{"kind":"closed","period":1,"reason":"unearned","closing":""" +
        """{"v":3,"flows":{"prose":"Small talk.","outcome":"none","changes":[]},"balance":{"open":[],"standing":[],"topics":[]}}}"""
      PayloadJson.read(PayloadJson.write(unearned)) ==> Right(unearned)
      PayloadJson.readReason("unearned", Some(0.5)) ==> Left("an unearned close has a confidence")
      // A run's close, written without a model from its opening and reply.
      val ran = Payload.Closed(PeriodSeq.First, CloseReason.Ran, closing)
      PayloadJson.write(ran).render() ==>
        """{"kind":"closed","period":1,"reason":"ran","closing":""" +
        """{"v":3,"flows":{"prose":"Small talk.","outcome":"none","changes":[]},"balance":{"open":[],"standing":[],"topics":[]}}}"""
      PayloadJson.read(PayloadJson.write(ran)) ==> Right(ran)
      PayloadJson.readReason("ran", Some(0.5)) ==> Left("a ran close has a confidence")
      // A room's rolled close (ADR 0060).
      val rolled = Payload.Closed(PeriodSeq.First, CloseReason.Rolled, closing)
      PayloadJson.write(rolled).render() ==>
        """{"kind":"closed","period":1,"reason":"rolled","closing":""" +
        """{"v":3,"flows":{"prose":"Small talk.","outcome":"none","changes":[]},"balance":{"open":[],"standing":[],"topics":[]}}}"""
      PayloadJson.read(PayloadJson.write(rolled)) ==> Right(rolled)
      PayloadJson.readReason("rolled", Some(0.5)) ==> Left("a rolled close has a confidence")
      PayloadJson.read(
        ujson.read("""{"kind":"closed","period":0,"reason":"lapsed","closing":{}}""")
      ) ==>
        Left("period 0 is below the first")
      PayloadJson.read(
        ujson.read(
          """{"kind":"closed","period":1,"reason":"quit","closing":{"v":2,"flows":{"prose":"x"}}}"""
        )
      ) ==> Left("unknown close reason: quit")
    }

    test("every sample round-trips, through text too") {
      val window = Payload.Window(Vector(EntrySeq(0)), Vector(TurnSeq(0), TurnSeq(7)), carry = None)
      val (t1, t2) = (Agenda.ItemId("topic:c:0"), Agenda.ItemId("topic:c:3"))
      val agenda = Payload.Agenda(
        Vector(
          Agenda.Event.Opened(t1),
          Agenda.Event.Placed(TurnSeq(0), Weights.whole(t1), Placement.First),
          Agenda.Event.Placed(TurnSeq(1), Weights.whole(t1), Placement.Unclassified("no key")),
          Agenda.Event.Placed(
            TurnSeq(3),
            Weights.changed(
              t1,
              0.1,
              Vector(Placement.Chance(Some(t1), 0.2), Placement.Chance(None, 0.8)),
              Some(t2)
            ),
            Placement.Classified(
              0.1,
              Placement.Outcome.Changed(
                Vector(Placement.Chance(Some(t1), 0.2), Placement.Chance(None, 0.8))
              )
            )
          ),
          Agenda.Event
            .Placed(
              TurnSeq(4),
              Weights.same(t1, 0.5),
              Placement.Asked(Agenda.Verdict.Current, None)
            ),
          Agenda.Event.Placed(
            TurnSeq(4),
            Weights.whole(t2),
            Placement.Asked(Agenda.Verdict.Earlier("Knots"), Some("called a tool again"))
          ),
          Agenda.Event
            .Placed(TurnSeq(5), Weights.whole(t2), Placement.Asked(Agenda.Verdict.New(None), None)),
          Agenda.Event.Placed(
            TurnSeq(6),
            Weights.whole(t2),
            Placement.Asked(Agenda.Verdict.New(Some("Sailing")), None)
          ),
          Agenda.Event.Placed(
            TurnSeq(7),
            Weights.whole(t2),
            Placement.Asked(Agenda.Verdict.Unreadable("{}"), None)
          ),
          Agenda.Event.Described(t2, "Knots", "Which knot holds under load.")
        )
      )
      (samples.map(Payload.Message(_)) ++ samples.collect { case a: Message.Assistant =>
        Payload.Exchange(a)
      } ++ samples.collect { case r: Message.ToolResult => Payload.Result(r, "read a.txt") } :+
        Payload.Summary("s") :+
        Payload.Query("q") :+ window :+ agenda :+ Payload.Attempt(ToolCallId("c1")) :+
        Payload.Declined(ToolCallId("c1"), "not\nthat") :+
        Payload.Ask(ToolCallId("c1"), "Edit a.txt") :+
        Payload.Closed(
          PeriodSeq.First,
          CloseReason.Resolved(
            Probability.of(0.86).getOrElse(throw new java.lang.AssertionError("p"))
          ),
          closing
        ))
        .foreach { p =>
          PayloadJson.read(ujson.read(PayloadJson.write(p).render())) ==> Right(p)
        }
    }

    test("a malformed payload is a Left, not a throw") {
      def placed(weights: ujson.Value, elsewhere: Double, by: ujson.Value): ujson.Value =
        ujson.Obj(
          "kind" -> "topic",
          "events" -> ujson.Arr(
            ujson.Obj(
              "event" -> "placed",
              "turn" -> 0,
              "weights" -> weights,
              "elsewhere" -> elsewhere,
              "by" -> by
            )
          )
        )
      val bad = Seq(
        ujson.Arr(),
        ujson.Obj("kind" -> "summary"),
        ujson.Obj("kind" -> "summary", "text" -> 3),
        ujson.Obj("kind" -> "topic", "events" -> ujson.Arr(ujson.Obj("event" -> "renamed"))),
        ujson.Obj(
          "kind" -> "topic",
          "events" -> ujson.Arr(
            ujson.Obj(
              "event" -> "placed",
              "turn" -> -1,
              "weights" -> ujson.Arr(),
              "elsewhere" -> 1,
              "by" -> ujson.Obj("kind" -> "first")
            )
          )
        ),
        placed(ujson.Arr(), 1, ujson.Obj("kind" -> "first")),
        placed(ujson.Arr(ujson.Arr("t", 0.5)), 0.4, ujson.Obj("kind" -> "first")),
        placed(
          ujson.Arr(ujson.Arr("t", 0.5), ujson.Arr("t", 0.5)),
          0,
          ujson.Obj("kind" -> "first")
        ),
        placed(ujson.Arr(ujson.Arr("t", 1.5)), -0.5, ujson.Obj("kind" -> "first")),
        placed(
          ujson.Arr(ujson.Arr("t", 1)),
          0,
          ujson.Obj(
            "kind" -> "classified",
            "pSame" -> 0.9,
            "band" -> "same",
            "choice" -> ujson.Arr(ujson.Arr(ujson.Null, 1))
          )
        ),
        ujson.Obj("kind" -> "message", "message" -> ujson.Obj("role" -> "user")),
        ujson.Obj(
          "kind" -> "message",
          "message" -> ujson.Obj(
            "role" -> "tool_result",
            "callId" -> "c",
            "content" -> "x",
            "isError" -> "no"
          )
        )
      )
      bad.foreach(v => assert(PayloadJson.read(v).isLeft))
    }
  }
}
