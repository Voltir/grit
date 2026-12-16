package grit.act.moves

import grit.act.phase.Spawning
import grit.core.act.Dreaming.Showing
import grit.core.act.MovesFixtures.shown
import grit.core.act.{Answer, Called, Declassifying, Delegated}
import grit.core.agent.{SubagentFixtures, WorkBrief}
import grit.core.classify.{Answer as Judged, Ask, Criterion, Level as Rung, Request, StateJson}
import grit.core.document.{Declassified, DocText, PolicyApplication}
import grit.core.durable.Journaled
import grit.core.edge.RequestState
import grit.core.files.TestPieces
import grit.core.flow.{TestTainted, Trusted}
import grit.core.host.Argv
import grit.core.id.{
  ConversationId,
  DocKey,
  DocumentVersionId,
  EntryId,
  PluginName,
  ToolCallId,
  TurnRef,
  TurnSeq
}
import grit.core.message.{AssistantBlock, Message, SpendCap, StopReason, Tokens, Usage}
import grit.core.place.{Namespace, Place, Service, WorkName}
import grit.core.provider.{ModelRequest, ToolSchema, ToolUse}
import grit.core.schema.JsonSchema
import grit.core.screen.{Benched, Checks, Must, Screen}
import grit.core.stitch.{Strand, StrandDigest, StrandWorld}
import grit.core.store.{Payload, PayloadJson}
import grit.core.tool.{Outcome, ToolName}
import grit.core.visibility.{
  DeclassificationPolicy,
  Facts,
  Integrity,
  Label,
  Level,
  Provenance,
  Readers,
  ResultPart,
  TestLabels
}

import utest.*

/** A planner's recorded step outputs and its input digests. Each form is pinned as written, not
  * only round-tripped: a run in flight reads back what an earlier build recorded, and a digest
  * an earlier build recorded is compared with one this build computes, so a changed key or
  * canonical form strands every run in flight.
  */
object MovesJournalTests extends TestSuite {
  import MovesJournal.given

  private def pinned[A](value: A, written: String)(using j: Journaled[A]): Unit = {
    j.encode(value) ==> written
    j.decode(written) ==> Right(value)
  }

  /** The answer step `written` read back, its run starting at `start`: what it came to, and,
    * when done, what it is believed at.
    */
  private def answer(
      written: String,
      start: Integrity = Integrity.Authority
  ): Either[String, Either[String, (String, Option[Integrity])]] =
    MovesJournal
      .answered(start)
      .decode(written)
      .map(_.map {
        case c @ Called.Done(text, _) => (shown(c), Some(text.integrity))
        case other => (shown(other), None)
      })

  /** The facts a done answer stated; none for any other. */
  private def stated(called: Called): Option[Outcome.Stated] = called match {
    case Called.Done(answer, _) => Some(Trusted.asIs(answer).extract.stated)
    case _ => None
  }

  private val message: Message.Assistant = Message.Assistant(
    Vector(AssistantBlock.Text("hello")),
    StopReason.EndTurn,
    Usage(Tokens(10), Tokens(2), Tokens.Zero, Some(BigDecimal("0.001"))),
    "test/summary"
  )

  /** A schema of `a`, a string, and `b`, an integer, its properties in `order`. */
  private def schema(order: String*): JsonSchema = {
    val types = Map("a" -> "string", "b" -> "integer")
    JsonSchema
      .read(
        ujson.Obj(
          "type" -> "object",
          "properties" -> ujson.Obj.from(
            order.map(p => p -> ujson.Obj("type" -> types.getOrElse(p, "string")))
          ),
          "required" -> ujson.Arr.from(order.map(ujson.Str(_))),
          "additionalProperties" -> false
        )
      )
      .fold(e => throw new java.lang.AssertionError(e.message), identity)
  }

  /** A choice with a described key and a bare one, a yes/no saying what yes means, and a score
    * of two levels, asked about `state` in one request.
    */
  private def judged(state: ujson.Value): Request = {
    given StateJson[ujson.Value] = StateJson.instance(v => v)
    val asked = for {
      choice <- Ask
        .choice[ujson.Value, Int](
          "Pick.",
          Criterion(1, "k1", Some("one")),
          Criterion(2, "k2", None)
        )
        .left
        .map(_.toString)
      score <- Ask
        .score[ujson.Value, Int]("How?", Rung(0, "low"), Rung(1, "high"))
        .left
        .map(_.toString)
    } yield choice.zip(Ask.yesNo[ujson.Value]("Yes?", Some("y"), None)).zip(score)
    asked.map(Request.of(state, _)).fold(e => throw new java.lang.AssertionError(e), identity)
  }

  private val probe: Service =
    Service.of("probe").fold(e => throw new java.lang.AssertionError(e), identity)

  val tests = Tests {
    test(
      "an ask's move step is written as ok with its digest, message, label and the estimate of the request it sent, or refused"
    ) {
      val internal = Label.at(Level.Internal)
      pinned[AskMade](
        AskMade.Made("v1:ab", message, internal, Tokens(42)),
        ujson.write(
          ujson.Obj(
            "ok" -> ujson.Obj(
              "digest" -> "v1:ab",
              "message" -> PayloadJson.write(Payload.Message(message)),
              "at" -> "internal",
              "estimate" -> 42
            )
          )
        )
      )
      pinned[AskMade](
        AskMade.Refused(AskMade.Kind.Capped, "cap", "v1:ab"),
        """{"refused":"capped","why":"cap","digest":"v1:ab"}"""
      )
      pinned[AskMade](
        AskMade.Refused(AskMade.Kind.Model, "down", "v1:ab"),
        """{"refused":"model","why":"down","digest":"v1:ab"}"""
      )
      pinned[AskMade](
        AskMade.Refused(AskMade.Kind.Store, "gone", "v1:ab"),
        """{"refused":"store","why":"gone","digest":"v1:ab"}"""
      )
    }

    test(
      "an uncleared ask's refusal is written with the label it was made from, and one without it does not read"
    ) {
      pinned[AskMade](
        AskMade.Refused(
          AskMade.Kind.Uncleared,
          "no model cleared for internal",
          "v1:ab",
          Some(Label.at(Level.Internal))
        ),
        """{"refused":"uncleared","why":"no model cleared for internal","digest":"v1:ab","at":"internal"}"""
      )
      summon[Journaled[AskMade]]
        .decode("""{"refused":"uncleared","why":"no model cleared","digest":"v1:ab"}""")
        .isLeft ==> true
    }

    test(
      "a call's cost is written with who served it, and one recorded before reads with nobody"
    ) {
      val served = AskMade.Call("test/summary", message.usage, Tokens(42), Some("acme"))
      pinned[AskMade](
        AskMade.Unshaped("v1:ab", "no call", Vector(served)),
        """{"unshaped":{"digest":"v1:ab","why":"no call","calls":[{"model":"test/summary",""" +
          """"usage":{"input":10,"output":2,"cachedInput":0,"costUsd":"0.001"},"estimate":42,"upstream":"acme"}]}}"""
      )
      pinned[AskMade](
        AskMade.Judged(
          "v1:ab",
          "[]",
          Label.at(Level.Internal),
          served.copy(upstream = Some("service:jev"))
        ),
        """{"judged":{"digest":"v1:ab","answers":[],"model":"test/summary",""" +
          """"usage":{"input":10,"output":2,"cachedInput":0,"costUsd":"0.001"},"estimate":42,""" +
          """"upstream":"service:jev","at":"internal"}}"""
      )
      summon[Journaled[AskMade]].decode(
        """{"unshaped":{"digest":"v1:ab","why":"no call","calls":[{"model":"test/summary",""" +
          """"usage":{"input":10,"output":2,"cachedInput":0,"costUsd":"0.001"},"estimate":42}]}}"""
      ) ==> Right(AskMade.Unshaped("v1:ab", "no call", Vector(served.copy(upstream = None))))
    }

    test(
      "a JSON ask's move step is written shaped with its digest, reply, label, posing level and each call's model, usage and estimate, or unshaped saying why"
    ) {
      val calls = Vector(
        AskMade.Call("test/summary", message.usage, Tokens(42)),
        AskMade.Call("test/summary", Usage(Tokens(3), Tokens(1), Tokens.Zero, None), Tokens(57))
      )
      val written =
        """[{"model":"test/summary","usage":{"input":10,"output":2,"cachedInput":0,"costUsd":"0.001"},"estimate":42},""" +
          """{"model":"test/summary","usage":{"input":3,"output":1,"cachedInput":0},"estimate":57}]"""
      pinned[AskMade](
        AskMade.Shaped(
          "v1:ab",
          """{"b":2,"a":"x"}""",
          Label.at(Level.Internal),
          Integrity.Member,
          calls
        ),
        s"""{"shaped":{"digest":"v1:ab","reply":{"b":2,"a":"x"},"at":"internal","level":"member","calls":$written}}"""
      )
      pinned[AskMade](
        AskMade.Unshaped("v1:ab", "no call of `reply`", calls),
        s"""{"unshaped":{"digest":"v1:ab","why":"no call of `reply`","calls":$written}}"""
      )
    }

    test(
      "a summary's shaped step holds the versions it showed after its calls; one recorded without them showed none"
    ) {
      val versions = Vector(3L, 7L).map(n =>
        DocumentVersionId.of(n).getOrElse(throw new java.lang.AssertionError(s"version $n"))
      )
      val shaped =
        AskMade.Shaped("v2:ab", """{"a":"x"}""", Label.Public, Integrity.Member, Vector())
      pinned[AskMade](
        shaped.withShown(versions),
        """{"shaped":{"digest":"v2:ab","reply":{"a":"x"},"at":"public","level":"member","calls":[],"shown":[3,7]}}"""
      )
      summon[Journaled[AskMade]].decode(
        """{"shaped":{"digest":"v1:ab","reply":{"a":"x"},"at":"public","level":"member","calls":[]}}"""
      ) ==> Right(
        AskMade.Shaped("v1:ab", """{"a":"x"}""", Label.Public, Integrity.Member, Vector())
      )
    }

    test(
      "a judgment's move step is written judged with its digest, answers as written, call and label, or unjudged saying why"
    ) {
      val call = AskMade.Call(
        "jev",
        Usage(Tokens(300), Tokens(0), Tokens.Zero, Some(BigDecimal("0.000013"))),
        Tokens(250)
      )
      val answers =
        """[{"choice":"k1","weights":[{"key":"k1","p":0.75},{"key":"k2","p":0.25}]},{"yes":0.5}]"""
      val cost =
        """"model":"jev","usage":{"input":300,"output":0,"cachedInput":0,"costUsd":"0.000013"},"estimate":250"""
      pinned[AskMade](
        AskMade.Judged("v1:ab", answers, Label.at(Level.Internal), call),
        s"""{"judged":{"digest":"v1:ab","answers":$answers,$cost,"at":"internal"}}"""
      )
      pinned[AskMade](
        AskMade.Unjudged("v1:ab", "chose k9, not an option", call),
        s"""{"unjudged":{"digest":"v1:ab","why":"chose k9, not an option",$cost}}"""
      )
    }

    test(
      "a workflow's judgment step is written with what it made, its calls and the label it was asked under, and one recorded before it held a label reads with none"
    ) {
      given Journaled[Judging.Posed[String]] = MovesJournal.posed[String]
      val call = AskMade.Call("jev", Usage(Tokens(300), Tokens(0), Tokens.Zero, None), Tokens(250))
      val cost =
        """{"model":"jev","usage":{"input":300,"output":0,"cachedInput":0},"estimate":250}"""
      pinned(
        Judging.Posed("kept", Vector(call), Some(Label.at(Level.Internal))),
        s"""{"made":"kept","calls":[$cost],"at":"internal"}"""
      )
      // A record made before the label was kept, as an earlier build wrote it.
      pinned(Judging.Posed("kept", Vector(), None), """{"made":"kept","calls":[]}""")
    }

    test(
      "an ask step's label reads alike from a workflow's judgment and a job's ask, and is none where it records none"
    ) {
      val internal = Label.at(Level.Internal)
      val judgment =
        MovesJournal.posed[String].encode(Judging.Posed("kept", Vector(), Some(internal)))
      val made = summon[Journaled[AskMade]].encode(
        AskMade.Made("v1:ab", message, Label.at(Level.Public), Tokens(10))
      )
      val unshaped =
        summon[Journaled[AskMade]].encode(AskMade.Unshaped("v1:ab", "no JSON", Vector()))
      val unasked = MovesJournal.posed[String].encode(Judging.Posed("kept", Vector(), None))
      Vector(judgment, made, unshaped, unasked, """{"recorded":true}""").map(
        MovesJournal.askedAt
      ) ==> Vector(Some(internal), Some(Label.at(Level.Public)), None, None, None)
    }

    test("an ask's record step is written recorded, or with its store's failure") {
      pinned[Either[String, Unit]](Right(()), """{"recorded":true}""")
      pinned[Either[String, Unit]](Left("gone"), """{"store":"gone"}""")
    }

    // A keep carries no digest: its input is its code, which a job's version names. Its value is
    // the keep's own type's journaled string, held as a string, so the moves' form never changes
    // when a plugin's does.
    test("a keep's step is written kept with its value's own journaled string, or store") {
      pinned[Either[String, String]](Right("note"), """{"kept":"note"}""")(using
        MovesJournal.kept[String]
      )
      pinned[Either[String, Either[String, Unit]]](
        Right(Right(())),
        """{"kept":"{\"recorded\":true}"}"""
      )(using MovesJournal.kept[Either[String, Unit]])
      pinned[Either[String, String]](Left("gone"), """{"store":"gone"}""")(using
        MovesJournal.kept[String]
      )
    }

    test(
      "a delegate's start is written with its digest beside its first turn and cap, or why no run began"
    ) {
      given Journaled[Spawning.Begun] = Spawning.begun
      val turn = TurnRef(ConversationId("c"), TurnSeq.First)
      val cap = SpendCap.of(BigDecimal("0.05")).fold(sys.error, identity)
      pinned(
        Spawning.Begun("v1:dd", Spawning.Began.Started(turn, cap)),
        """{"started":{"turn":{"conversation":"c","turn":0},"cap":"0.05"},"digest":"v1:dd"}"""
      )
      pinned(
        Spawning.Begun("v1:dd", Spawning.Began.Unstarted(Delegated.Unspawned("no"))),
        """{"unspawned":"no","digest":"v1:dd"}"""
      )
      pinned(
        Spawning.Begun("v1:dd", Spawning.Began.Unstarted(Delegated.OverDailyCap)),
        """{"overDailyCap":true,"digest":"v1:dd"}"""
      )
      pinned(
        Spawning.Begun("v1:dd", Spawning.Began.Unreadable("down")),
        """{"store":"down","digest":"v1:dd"}"""
      )
    }

    test("a delegate's digest is of its type, run, brief and check, and matches only its own") {
      val run = WorkName.of("w-fix").fold(sys.error, identity)
      val asked = WorkBrief(SubagentFixtures.coder, run, "Fix the typo.", None)
      val checked =
        asked.copy(check = Some(Argv.of("make", "test").fold(sys.error, identity)))
      val digest = MovesJournal.delegate(asked)
      (
        MovesJournal.sameDelegate(digest, asked),
        MovesJournal.sameDelegate(digest, asked.copy(brief = "Fix every typo.")),
        MovesJournal.sameDelegate(digest, checked),
        digest.startsWith("v1:")
      ) ==> (true, false, false, true)
    }

    test("a call's move step is written sent with its digest, or unsent saying why") {
      pinned[CallMade](CallMade.Sent("v1:cd"), """{"sent":{"digest":"v1:cd"}}""")
      CallMade.Kind.values.toVector.map { kind =>
        summon[Journaled[CallMade]].encode(CallMade.Unsent(kind, "w", "v1:cd"))
      } ==> Vector(
        """{"unsent":"unserved","why":"w","digest":"v1:cd"}""",
        """{"unsent":"unadvertised","why":"w","digest":"v1:cd"}""",
        """{"unsent":"refused","why":"w","digest":"v1:cd"}""",
        """{"unsent":"store","why":"w","digest":"v1:cd"}"""
      )
      CallMade.Kind.values.toVector.map(kind =>
        summon[Journaled[CallMade]].decode(
          summon[Journaled[CallMade]].encode(CallMade.Unsent(kind, "w", "v1:cd"))
        )
      ) ==> CallMade.Kind.values.toVector.map(kind => Right(CallMade.Unsent(kind, "w", "v1:cd")))
    }

    test("a call's expire and abandon steps are written with where its request stood") {
      pinned[Either[String, RequestState]](Right(RequestState.Expired), """{"state":"expired"}""")
      pinned[Either[String, RequestState]](Right(RequestState.Claimed), """{"state":"claimed"}""")
      pinned[Either[String, RequestState]](
        Right(RequestState.Answered(Outcome.Done("read"))),
        """{"answered":{"kind":"done","text":"read"}}"""
      )
      pinned[Either[String, RequestState]](Left("gone"), """{"store":"gone"}""")
    }

    // A recorded step must never hold what only some readers may read.
    test(
      "a call's expire or abandon step that found an answer cut by item records it without its parts"
    ) {
      val part = ResultPart(
        Provenance(probe.place, Integrity.Member),
        Readers.AtPlace,
        "only some may read this"
      )
      summon[Journaled[Either[String, RequestState]]].encode(
        Right(RequestState.Answered(Outcome.Done("read", parts = Some(Vector(part)))))
      ) ==> """{"answered":{"kind":"done","text":"read"}}"""
    }

    test(
      "a call's answer step is written done with its label and integrity, failed, interrupted, or store"
    ) {
      given Journaled[Either[String, Called]] = MovesJournal.answered(Integrity.Authority)
      val done = Called.Done(
        TestTainted.at(Answer("read", Outcome.Stated.None), Integrity.Member),
        Label.Public
      )
      val written = """{"done":{"text":"read","at":"public","integrity":"member"}}"""
      summon[Journaled[Either[String, Called]]].encode(Right(done)) ==> written
      answer(written) ==> Right(Right(("Done(read,public)", Some(Integrity.Member))))
      pinned[Either[String, Called]](Right(Called.Failed("no")), """{"failed":"no"}""")
      pinned[Either[String, Called]](Right(Called.Interrupted), """{"interrupted":true}""")
      pinned[Either[String, Called]](Left("gone"), """{"store":"gone"}""")
    }

    test("a done answer recorded before it held its integrity is read at the run's own") {
      answer("""{"done":{"text":"read","at":"public"}}""", Integrity.Outside) ==>
        Right(Right(("Done(read,public)", Some(Integrity.Outside))))
    }

    // A pin of the recorded form: every run recorded so far holds this form, and replays with
    // no patch only while it reads back as it did and encodes to the bytes it was recorded with.
    test(
      "an old-form done answer reads back with no facts, its text byte-identical, and writes back the same bytes"
    ) {
      val journaled = MovesJournal.answered(Integrity.Authority)
      val written =
        """{"done":{"text":"a \"quoted\" line\nand é","at":"public","integrity":"member"}}"""
      val read = journaled.decode(written)
      (read.map(_.map(shown)), read.map(_.map(stated)), read.map(journaled.encode)) ==> (
        Right(Right("Done(a \"quoted\" line\nand é,public)")),
        Right(Right(Some(Outcome.Stated.None))),
        Right(written)
      )
    }

    test("a done answer records its stated facts only when it has some") {
      val journaled = MovesJournal.answered(Integrity.Authority)
      val listed = Facts.of(ujson.Obj("complete" -> true))
      val file = Facts.of(ujson.Obj("id" -> "f1"))
      def done(s: Outcome.Stated): Either[String, Called] =
        Right(Called.Done(TestTainted.at(Answer("read", s), Integrity.Member), Label.Public))
      val prefix = """{"done":{"text":"read","at":"public","integrity":"member""""
      val all = Vector(
        Outcome.Stated(Some(listed), Vector(file, listed)) ->
          (prefix + ""","stated":{"answer":{"complete":true},"parts":[{"id":"f1"},{"complete":true}]}}}"""),
        Outcome.Stated(None, Vector(file)) -> (prefix + ""","stated":{"parts":[{"id":"f1"}]}}}"""),
        Outcome.Stated(Some(listed), Vector.empty) ->
          (prefix + ""","stated":{"answer":{"complete":true},"parts":[]}}}"""),
        Outcome.Stated.None -> (prefix + "}}")
      )
      all.map((s, _) => journaled.encode(done(s))) ==> all.map(_._2)
      all.map((_, w) => journaled.decode(w).map(_.map(stated))) ==>
        all.map((s, _) => Right(Right(Some(s))))
    }

    // Each vector is the SHA-256 of the canonical form spelled out beside it, computed outside
    // grit (`printf '%s' '<form>' | sha256sum`).
    test(
      "a summary of one strand alone is digested v1, of its root, strand digest, asOf, chars, system text and schema; of more, or dated, v2, its documents' budget and its zone included; and a changed strand is refused so"
    ) {
      val schema = JsonSchema
        .read(
          ujson.Obj(
            "type" -> "object",
            "properties" -> ujson.Obj("summary" -> ujson.Obj("type" -> "string")),
            "required" -> ujson.Arr("summary"),
            "additionalProperties" -> false
          )
        )
        .fold(e => throw new java.lang.AssertionError(e.message), identity)
      val digest = StrandDigest
        .read("0123456789abcdef")
        .fold(e => throw new java.lang.AssertionError(e), identity)
      val at = java.time.Instant.parse("2026-10-12T09:10:00Z")
      val seen = Strand.Digested(
        Place.under(Namespace.Task, Vector("room")),
        Label.Public,
        ConversationId("c1"),
        Vector(ConversationId("c1")),
        2,
        40,
        at,
        at,
        digest,
        at
      )
      // strand2:c116:0123456789abcdef20:2026-10-12T09:10:00Z1000;10:Summarise.112:{…}
      MovesJournal.strand(seen, "Summarise.", 1000, schema) ==>
        "v1:124bfd546ae887abb0a8afdd91774f22a6644f51e5bf01855aeb4789971ae667"
      assert(
        MovesJournal.sameStrands(
          MovesJournal.strand(seen, "Summarise.", 1000, schema),
          Vector(seen),
          Vector.empty,
          "Summarise.",
          1000,
          Showing.Head(0),
          schema,
          None
        ),
        !MovesJournal.sameStrands(
          MovesJournal.strand(seen, "Summarise.", 999, schema),
          Vector(seen),
          Vector.empty,
          "Summarise.",
          1000,
          Showing.Head(0),
          schema,
          None
        )
      )
      // One strand and no documents is digested as v1 was, whatever the documents' budget.
      MovesJournal.strands(
        Vector(seen),
        Vector.empty,
        "Summarise.",
        1000,
        Showing.Head(500),
        schema,
        None
      ) ==>
        MovesJournal.strand(seen, "Summarise.", 1000, schema)
      val version =
        DocumentVersionId.of(7).getOrElse(throw new java.lang.AssertionError("version"))
      val many =
        MovesJournal.strands(
          Vector(seen),
          Vector(version),
          "Summarise.",
          1000,
          Showing.Head(500),
          schema,
          None
        )
      (
        many,
        MovesJournal.sameStrands(
          many,
          Vector(seen),
          Vector(version),
          "Summarise.",
          1000,
          Showing.Head(500),
          schema,
          None
        ),
        MovesJournal.sameStrands(
          many,
          Vector(seen),
          Vector(version),
          "Summarise.",
          1000,
          Showing.Head(400),
          schema,
          None
        ),
        MovesJournal.sameStrands(
          many,
          Vector(seen, seen),
          Vector.empty,
          "Summarise.",
          1000,
          Showing.Head(500),
          schema,
          None
        )
      ) ==> (
        "v2:d45de61289993f40fdb6057d4b43904f8b6d38fde33b5f81b8a4ad0eccb5a879",
        true,
        false,
        false
      )
      // A dated summary is digested apart from an undated one, and by its zone.
      val dated = (zone: String) =>
        MovesJournal.strands(
          Vector(seen),
          Vector.empty,
          "Summarise.",
          1000,
          Showing.Head(500),
          schema,
          Some(java.time.ZoneId.of(zone))
        )
      (
        Set(
          MovesJournal.strand(seen, "Summarise.", 1000, schema),
          dated("UTC"),
          dated("Pacific/Auckland")
        ).size,
        dated("UTC").startsWith("v2:")
      ) ==> (3, true)
      pinned[AskMade](
        AskMade.Refused(AskMade.Kind.StrandChanged, "moved", "v1:ab"),
        """{"refused":"changed","why":"moved","digest":"v1:ab"}"""
      )
    }

    test(
      "a summary showing its documents whole or by a head is digested as their character count was, so a recorded ask still matches; a lead apart from both"
    ) {
      val schema = JsonSchema
        .read(
          ujson.Obj(
            "type" -> "object",
            "properties" -> ujson.Obj("summary" -> ujson.Obj("type" -> "string")),
            "required" -> ujson.Arr("summary"),
            "additionalProperties" -> false
          )
        )
        .fold(e => throw new java.lang.AssertionError(e.message), identity)
      val digest = StrandDigest
        .read("0123456789abcdef")
        .fold(e => throw new java.lang.AssertionError(e), identity)
      val at = java.time.Instant.parse("2026-10-12T09:10:00Z")
      val seen = Strand.Digested(
        Place.under(Namespace.Task, Vector("room")),
        Label.Public,
        ConversationId("c1"),
        Vector(ConversationId("c1")),
        2,
        40,
        at,
        at,
        digest,
        at
      )
      val version =
        DocumentVersionId.of(7).getOrElse(throw new java.lang.AssertionError("version"))
      def form(documents: Showing) =
        MovesJournal.strandsForm(
          Vector(seen),
          Vector(version),
          "Summarise.",
          1000,
          documents,
          schema,
          None
        )
      // The forms the documents' character count gave, Int.MaxValue for a whole topic's write
      // and 500 here; the first digest computed outside grit (`printf '%s' '<form>' | sha256sum`).
      val (before, after) = (
        "strands1;2:c116:0123456789abcdef20:2026-10-12T09:10:00Z1;1:71000;",
        "10:Summarise.112:{\"type\":\"object\",\"properties\":{\"summary\":{\"type\":\"string\"}}," +
          "\"required\":[\"summary\"],\"additionalProperties\":false}"
      )
      (
        form(Showing.Whole),
        form(Showing.Head(500)),
        MovesJournal.strands(
          Vector(seen),
          Vector(version),
          "Summarise.",
          1000,
          Showing.Whole,
          schema,
          None
        ),
        Set(form(Showing.Lead(500)), form(Showing.Head(500)), form(Showing.Whole)).size
      ) ==> (
        before + "2147483647;" + after,
        before + "500;" + after,
        "v2:0b5fe0d7a8b83c429fe9a2ff8c1ed93055d83447f30d07cece16b1731a67fc0a",
        3
      )
    }

    test("a run's summary and sort are digested with its span; a whole strand's as before") {
      val schema = JsonSchema
        .read(
          ujson.Obj(
            "type" -> "object",
            "properties" -> ujson.Obj(),
            "additionalProperties" -> false
          )
        )
        .fold(e => throw new java.lang.AssertionError(e.message), identity)
      val digest = StrandDigest
        .read("0123456789abcdef")
        .fold(e => throw new java.lang.AssertionError(e), identity)
      val at = java.time.Instant.parse("2026-10-12T09:10:00Z")
      val whole = Strand.Digested(
        Place.under(Namespace.Slack, Vector("T", "C1")),
        Label.Public,
        ConversationId("c1"),
        Vector(ConversationId("c1")),
        2,
        40,
        at,
        at,
        digest,
        at
      )
      def run(first: String) =
        whole.copy(span = Strand.Span.Run(EntryId(first), EntryId("b")))
      val among =
        grit.core.act.Sorting.Among[MovesContract.Pick](Vector.empty, Vector.empty, 0)
      def forms(s: Strand.Digested): (String, String, String) = (
        MovesJournal.strand(s, "Summarise.", 1000, schema),
        MovesJournal.strands(
          Vector(s, s),
          Vector.empty,
          "Summarise.",
          1000,
          Showing.Head(0),
          schema,
          None
        ),
        MovesJournal.sortingForm(
          grit.core.act.Dreaming.Item.Discussion(s),
          among,
          MovesContract.Choosing
        )
      )
      val (a, b, c) = (forms(whole), forms(run("a")), forms(run("c")))
      assert(
        a._1 != b._1 && a._2 != b._2 && a._3 != b._3,
        b._1 != c._1 && b._2 != c._2 && b._3 != c._3,
        !a._3.contains("run")
      )
    }

    test(
      "a rewrite or check that read nothing is written unread with its reason's case, and reads back as written"
    ) {
      Vector(
        Declassifying.Unread.Lapsed -> "lapsed",
        Declassifying.Unread.Unchecked -> "unchecked",
        Declassifying.Unread.Unpieced -> "unpieced"
      ).foreach { (why, key) =>
        pinned[AskMade](
          AskMade.Refused(AskMade.Kind.Unread(why), "said", "v2:ab"),
          s"""{"refused":"unread:$key","why":"said","digest":"v2:ab"}"""
        )
      }
    }

    test("a strand's summary records none of what its members said, and its reply's level") {
      val (world, root) = MovesContract.strand()
      val seen = StrandWorld.right(
        world.shelf.of(Vector(root), StrandWorld.at(600))(using grit.dbos.sql.TestTx.fake)
      )
      val w = new MovesWorld(broken = false, MovesContract.Floor)
      val _ = w.dreaming(MovesContract.limits(1, 0), world)(m =>
        MovesContract.Seen(Vector(MovesContract.summarised(m, "s", seen)))
      )
      val outputs = w.durable.history(MovesWorld.Turn.workflowId).map(_.toString)
      assert(
        outputs.nonEmpty,
        outputs.forall(o => !o.contains("deploy") && !o.contains("stuck")),
        outputs.exists(_.contains("\"level\":\"outside\""))
      )
    }

    test("an ask's v1 digest is of its system text, messages, tools' names and tool use") {
      // ask10:Say hello.1;u2:hi0;4:auto
      MovesJournal.ask(ModelRequest("Say hello.", Vector(Message.User("hi")))) ==>
        "v1:50383539a7ceebdc8ef75dd02f1d8f9b48fa3993e3f7067c1f96e9b7f7135e20"
      // ask1:s3;u1:qa3;r5:thinkt1:tc2:c110:probe_reado1;4:paths1:ax2:c14:read01;10:probe_read4:auto
      val call = ToolCallId("c1")
      MovesJournal.ask(
        ModelRequest(
          "s",
          Vector(
            Message.User("q"),
            Message.Assistant(
              Vector(
                AssistantBlock.Reasoning("think", Some(ujson.Str("opaque"))),
                AssistantBlock.Text("t"),
                AssistantBlock.ToolCall(call, "probe_read", ujson.Obj("path" -> "a"))
              ),
              StopReason.ToolUse,
              Usage.Zero,
              "m"
            ),
            Message.ToolResult(call, "read", isError = false)
          ),
          Vector(ToolSchema("probe_read", "Reads a path.", ujson.Obj())),
          ToolUse.Auto
        )
      ) ==> "v1:4adc27fecff9c27ebc6600f0236f613e37ce2c120f2f066b5be85e7beaecd171"
      // ask10:Say hello.1;u2:hi0;8:required
      MovesJournal.ask(
        ModelRequest("Say hello.", Vector(Message.User("hi")), use = ToolUse.Required)
      ) ==> "v1:f5299b53da2561d7621e8442dcbd322ca7b0c9e19bd9dc2972026cf0cd05919f"
    }

    test(
      "a JSON ask's v1 digest is of its system text, messages and schema as sent, its properties in order"
    ) {
      val asked = Vector(Message.User("hi"))
      // json10:Say hello.1;u2:hi127:{"type":"object","properties":{"a":{"type":"string"},
      //   "b":{"type":"integer"}},"required":["a","b"],"additionalProperties":false}
      // and the same with b before a, in properties and required.
      (
        MovesJournal.json("Say hello.", asked, schema("a", "b")),
        MovesJournal.json("Say hello.", asked, schema("b", "a"))
      ) ==> (
        "v1:3e4db55a8bbd765864607dc393e7e4daa04844d32440b7727d1a74fddd3f413e",
        "v1:ce9b28636014d3a670105b17991e2ea46cde272d44975b8ec0dda8733bd975b3"
      )
    }

    test(
      "a judgment's v1 digest is of its state, its keys in order, and each question's kind, words, and keys, levels or meanings"
    ) {
      // judgeo2;1:bd1:11:as1:x3;c5:Pick.2;2:k1s3:one2:k2ny4:Yes?s1:yns4:How?2;3:low4:high
      // and the same with the state's a before b.
      (
        MovesJournal.judgment(judged(ujson.Obj("b" -> 1, "a" -> "x"))),
        MovesJournal.judgment(judged(ujson.Obj("a" -> "x", "b" -> 1)))
      ) ==> (
        "v1:fe412c8e2e684e93d4c008f8ea2a09f1a0cd827174fb7bca724eb8f1c5010991",
        "v1:d6b59dee7b0a3d0a65058b41912ef4937241a3bfaa7d0c8c00f3777561b78cb6"
      )
    }

    test(
      "a v1 rewrite digest is still compared under v1's form; a new one is v2 and differs by revision"
    ) {
      val source = DocumentVersionId.of(7).getOrElse(sys.error("no version"))
      val applied = PolicyApplication(
        DeclassificationPolicy(
          DeclassificationPolicy.Over.Compartment(TestLabels.compartment("team")),
          1
        ),
        TestPieces.pointer("f"),
        1
      )
      // v1's form (no revision) of the same source and application, under the framing kept
      // from before Tag.SessionLog (MovesJournal's Framings), as recorded histories hold it.
      val v1Rewrite = "v1:0a8fe49f35ecce8bd7d1c8fa3defb7b1b1bcc8bb6b7626374cf46d58db300b6a"
      val (r1, r2) =
        (MovesJournal.rewrite(source, "r1", applied), MovesJournal.rewrite(source, "r2", applied))
      (
        MovesJournal.sameRewrite(v1Rewrite, source, "r1", applied, None),
        r1.take(3),
        r1 == r2,
        MovesJournal.sameRewrite(r1, source, "r1", applied, None),
        MovesJournal.sameRewrite(r1, source, "r2", applied, None)
      ) ==> (true, "v2:", false, true, false)
    }

    test(
      "a retry digest is v3, of its draft and what fired; a first rewrite's digest is no retry's, nor a retry's a first's"
    ) {
      val source = DocumentVersionId.of(7).getOrElse(sys.error("no version"))
      val applied = PolicyApplication(
        DeclassificationPolicy(
          DeclassificationPolicy.Over.Compartment(TestLabels.compartment("team")),
          1
        ),
        TestPieces.pointer("f"),
        1
      )
      val shape = Screen.Shape(2, Vector(Must.Present))
      def again(draft: String, answers: Vector[Double]): Declassifying.Again =
        (for {
          text <- DocText.of(draft).left.map(_.toString)
          screened <- Screen.read(shape, answers.map(Judged.YesNo(_))).left.map(_.said)
          a <- Declassifying.Again.of(text, "m", screened.fired(None)).toRight("no retry")
        } yield a).fold(e => throw new java.lang.AssertionError(e), identity)
      val floor = again("The draft.", Vector(0.5, 0.0, 0.9))
      val digest = MovesJournal.retry(source, "r1", applied, floor)
      val first = MovesJournal.rewrite(source, "r1", applied)
      (
        digest.take(3),
        digest == MovesJournal.retry(
          source,
          "r1",
          applied,
          again("Another.", Vector(0.5, 0.0, 0.9))
        ),
        digest == MovesJournal.retry(
          source,
          "r1",
          applied,
          again("The draft.", Vector(0.0, 0.0, 0.2))
        ),
        MovesJournal.sameRewrite(digest, source, "r1", applied, Some(floor)),
        MovesJournal.sameRewrite(first, source, "r1", applied, Some(floor)),
        MovesJournal.sameRewrite(digest, source, "r1", applied, None)
      ) ==> ("v3:", false, false, true, false, false)
    }

    test(
      "a screening digest is v3, of its kind, revision, attempt and rewrite; a v1 or v2 check digest compares unequal"
    ) {
      val source = DocumentVersionId.of(7).getOrElse(sys.error("no version"))
      val applied = PolicyApplication(
        DeclassificationPolicy(
          DeclassificationPolicy.Over.Compartment(TestLabels.compartment("team")),
          1
        ),
        TestPieces.pointer("f"),
        1
      )
      def text(s: String) = DocText.of(s).getOrElse(sys.error("no text"))
      val rewrite = text("The team meets offsite.")
      val first = Declassified.Attempt.First
      val check = MovesJournal.check(source, "r1", applied, rewrite, first)
      // Recorded by the builds before the screen, of the same source, application and rewrite.
      val v1Check = "v1:1b496f70387cf51430faee0be1acb208efdda5992a0a38627609faf9bd1489a5"
      val v2Check = "v2:" + check.drop(3)
      val others = Vector(
        MovesJournal.check(source, "r2", applied, rewrite, first),
        MovesJournal.check(source, "r1", applied, rewrite, Declassified.Attempt.Second),
        MovesJournal.check(source, "r1", applied, text("The team meets."), first),
        MovesJournal.baseline(source, "r1", applied)
      )
      (
        check.take(3),
        MovesJournal.baseline(source, "r1", applied).take(3),
        MovesJournal.sameScreening(check, check),
        others.filter(MovesJournal.sameScreening(_, check)),
        MovesJournal.sameScreening(v1Check, check),
        MovesJournal.sameScreening(v2Check, check)
      ) ==> ("v3:", "v3:", true, Vector(), false, false)
    }

    test(
      "a screening's step is written with its shape, floor size and each signal's must, beside its answers, and reads back as written; one that read nothing has no shape"
    ) {
      val call = AskMade.Call("jev", Usage.Zero, Tokens(250))
      val judged = AskMade.Judged("v3:ab", """[{"yes":0.1},{"yes":0.2}]""", Label.Public, call)
      val shape = Screen.Shape(2, Vector(Must.Absent, Must.Present))
      pinned[(AskMade, Option[Act.Beside])](
        (judged, Some(Act.Beside.Shaped(shape))),
        s"""{"screen":${MovesJournal.askMade.encode(
            judged
          )},"shape":{"floor":2,"musts":["absent","present"]}}"""
      )
      pinned[(AskMade, Option[Act.Beside])](
        (
          AskMade.Refused(
            AskMade.Kind.Unread(Declassifying.Unread.Unchecked),
            "no checks",
            "v3:ab"
          ),
          None
        ),
        """{"screen":{"refused":"unread:unchecked","why":"no checks","digest":"v3:ab"}}"""
      )
    }

    test(
      "a bench's ask is written with its example's kind and its checks' screening beside its shape, or past the last with the screening alone, and reads back as written"
    ) {
      val call = AskMade.Call("jev", Usage.Zero, Tokens(250))
      val judged = AskMade.Judged("v3:ab", """[{"yes":0.1}]""", Label.Public, call)
      val hex = "0123456789abcdef" * 4
      val screening =
        Declassified.Screening.read(hex).getOrElse(throw new java.lang.AssertionError("hex"))
      val ended = AskMade.Refused(AskMade.Kind.Ended, "no example at its position", "v3:ab")
      pinned[(AskMade, Option[Act.Beside])](
        (
          judged,
          Some(
            Act.Beside.Example(Benched.Kind.Refuse, Screen.Shape(0, Vector(Must.Absent)), screening)
          )
        ),
        s"""{"screen":${MovesJournal.askMade.encode(
            judged
          )},"shape":{"floor":0,"musts":["absent"]},"example":{"kind":"refuse","screening":"$hex"}}"""
      )
      pinned[(AskMade, Option[Act.Beside])](
        (ended, Some(Act.Beside.Ended(screening))),
        s"""{"screen":{"refused":"ended","why":"no example at its position","digest":"v3:ab"},"ended":{"screening":"$hex"}}"""
      )
    }

    test(
      "a bench's ask of checks that do not read writes the fault by position alone, and reads it back as written"
    ) {
      val refused =
        AskMade.Refused(AskMade.Kind.Unread(Declassifying.Unread.Unchecked), "said", "v3:ab")
      val faults = Vector(
        Checks.Unreadable.Missing -> """{"fault":"missing"}""",
        Checks.Unreadable.Shape(Checks.Part.Signals) -> """{"fault":"shape","part":"signals"}""",
        Checks.Unreadable.Count(Checks.Part.Accept, 3) ->
          """{"fault":"count","part":"accept","most":3}""",
        Checks.Unreadable
          .Signal(4, Checks.Fault.Long) -> """{"fault":"signal","at":4,"is":"long"}""",
        Checks.Unreadable.Example(Benched.Kind.Accept, 1, Checks.Fault.Blank) ->
          """{"fault":"example","kind":"accept","at":1,"is":"blank"}"""
      )
      faults.foreach { (why, written) =>
        pinned[(AskMade, Option[Act.Beside])](
          (refused, Some(Act.Beside.Unreadable(why))),
          s"""{"screen":{"refused":"unread:unchecked","why":"said","digest":"v3:ab"},"unreadable":$written}"""
        )
      }
    }

    test(
      "a bench's ask is digested v3, and differs by its policy's version and by its position"
    ) {
      val team = DeclassificationPolicy.Over.Compartment(TestLabels.compartment("team"))
      val asked = MovesJournal.example(DeclassificationPolicy(team, 3), 1)
      (
        asked.take(3),
        asked == MovesJournal.example(DeclassificationPolicy(team, 3), 1),
        asked == MovesJournal.example(DeclassificationPolicy(team, 4), 1),
        asked == MovesJournal.example(DeclassificationPolicy(team, 3), 2)
      ) ==> ("v3:", true, false, false)
    }

    // Pinned as written: a new check, baseline and bench key hashes the floor, the signals'
    // templates and the rewrite's framing, so a byte of any of them moved re-keys every screen
    // made after it. A key recorded before is compared under the framing it was made with (the
    // next test).
    test("a new screen's digests are these") {
      val source = DocumentVersionId.of(7).getOrElse(sys.error("no version"))
      val team = DeclassificationPolicy.Over.Compartment(TestLabels.compartment("team"))
      val applied = PolicyApplication(DeclassificationPolicy(team, 1), TestPieces.pointer("f"), 1)
      val rewrite = DocText.of("The team meets offsite.").getOrElse(sys.error("no text"))
      Vector(
        MovesJournal.check(source, "r1", applied, rewrite, Declassified.Attempt.First),
        MovesJournal.baseline(source, "r1", applied),
        MovesJournal.example(DeclassificationPolicy(team, 3), 1)
      ) ==> Vector(
        "v3:172b78a51c7056ac671849e55a455778ee5f1beda689e437e85bfaeb0076cb8e",
        "v3:003981429172e0b9cf60ebc38be80d8aa7a4fbcac5499aed81884631ae33f85e",
        "v3:eb1ed11d51bffa793e23e7b79313a7e754b725ad8760e51760b3677e602d2a4f"
      )
    }

    // The check and baseline digests a screen made while Fenced.Rule named <reply> and no
    // <findings>.
    test(
      "a check or baseline recorded before the rule named <findings> is the same as one made now"
    ) {
      val source = DocumentVersionId.of(7).getOrElse(sys.error("no version"))
      val team = DeclassificationPolicy.Over.Compartment(TestLabels.compartment("team"))
      val applied = PolicyApplication(DeclassificationPolicy(team, 1), TestPieces.pointer("f"), 1)
      val rewrite = DocText.of("The team meets offsite.").getOrElse(sys.error("no text"))
      (
        MovesJournal.sameCheck(
          "v3:3464ce76fd495615db49f4b5f4e95e2a889287aafc2d20d6331d726f55617e0b",
          source,
          "r1",
          applied,
          rewrite,
          Declassified.Attempt.First
        ),
        MovesJournal.sameBaseline(
          "v3:7e2028c399134da30bf6f891dfcae5c4d063758c18ac28ba1cf3c12dec065ef6",
          source,
          "r1",
          applied
        )
      ) ==> (true, true)
    }

    // The check and baseline digests a screen made while Fenced.Rule named no <reply>.
    test(
      "a check, baseline or retry recorded before the rule named <reply> is the same as one made now"
    ) {
      val source = DocumentVersionId.of(7).getOrElse(sys.error("no version"))
      val team = DeclassificationPolicy.Over.Compartment(TestLabels.compartment("team"))
      val applied = PolicyApplication(DeclassificationPolicy(team, 1), TestPieces.pointer("f"), 1)
      val rewrite = DocText.of("The team meets offsite.").getOrElse(sys.error("no text"))
      val floor = (for {
        text <- DocText.of("The draft.").left.map(_.toString)
        screened <- Screen
          .read(Screen.Shape(2, Vector(Must.Present)), Vector(0.5, 0.0, 0.9).map(Judged.YesNo(_)))
          .left
          .map(_.said)
        a <- Declassifying.Again.of(text, "m", screened.fired(None)).toRight("no retry")
      } yield a).fold(e => throw new java.lang.AssertionError(e), identity)
      (
        MovesJournal.sameCheck(
          "v3:578fd7f4a48a141384949c7b5e49bc4eafa1099896c65fdfbe3e16ec2ae4111c",
          source,
          "r1",
          applied,
          rewrite,
          Declassified.Attempt.First
        ),
        MovesJournal.sameBaseline(
          "v3:4e19d66de3839866dc81ed678c6ace0c2dbcc535604501746f1cb10f465d9c3b",
          source,
          "r1",
          applied
        ),
        MovesJournal.sameRewrite(
          "v3:9aff33c40a74726f94c83278d62e859168ba27b51f15baee15a5dd1cc1499d64",
          source,
          "r1",
          applied,
          Some(floor)
        ),
        MovesJournal.retry(source, "r1", applied, floor) ==
          "v3:9aff33c40a74726f94c83278d62e859168ba27b51f15baee15a5dd1cc1499d64"
      ) ==> (true, true, true, false)
    }

    // The check, baseline and retry digests a screen and a retry made while Fenced.Rule named
    // no <session_log>, as the recorded declassify histories hold them.
    test(
      "a check, baseline or retry recorded before the rule named <session_log> is the same as one made now"
    ) {
      val source = DocumentVersionId.of(7).getOrElse(sys.error("no version"))
      val team = DeclassificationPolicy.Over.Compartment(TestLabels.compartment("team"))
      val applied = PolicyApplication(DeclassificationPolicy(team, 1), TestPieces.pointer("f"), 1)
      val rewrite = DocText.of("The team meets offsite.").getOrElse(sys.error("no text"))
      val floor = (for {
        text <- DocText.of("The draft.").left.map(_.toString)
        screened <- Screen
          .read(Screen.Shape(2, Vector(Must.Present)), Vector(0.5, 0.0, 0.9).map(Judged.YesNo(_)))
          .left
          .map(_.said)
        a <- Declassifying.Again.of(text, "m", screened.fired(None)).toRight("no retry")
      } yield a).fold(e => throw new java.lang.AssertionError(e), identity)
      val first = Declassified.Attempt.First
      (
        MovesJournal.sameCheck(
          "v3:93709e5202e09f489cd3ae1599fc237062621f151a100e72ced9d6f18c73d9d6",
          source,
          "r1",
          applied,
          rewrite,
          first
        ),
        MovesJournal.sameBaseline(
          "v3:db71504c0ed160fadab9ac24f8b13449b7a867ccd3b273ff0201b1758b438ddd",
          source,
          "r1",
          applied
        ),
        MovesJournal.sameRewrite(
          "v3:8b8adcaff1025ede0ac745f6c770b66907fc7d5fabe096f7f0cd37e8826cd466",
          source,
          "r1",
          applied,
          Some(floor)
        ),
        MovesJournal.sameCheck(
          "v3:93709e5202e09f489cd3ae1599fc237062621f151a100e72ced9d6f18c73d9d6",
          source,
          "r2",
          applied,
          rewrite,
          first
        )
      ) ==> (true, true, true, false)
    }

    test(
      "a rewrite's step is written with what it read of its source, its version and its file's revision among it, and reads back as written"
    ) {
      val j = summon[Journaled[(AskMade, Option[Act.Sourced])]]
      val from = Declassified.Source(
        DocumentVersionId.of(7).getOrElse(sys.error("no version")),
        PluginName.of("cards").getOrElse(sys.error("no plugin")),
        DocKey.of("k").getOrElse(sys.error("no key")),
        Place.Everywhere,
        Label.Public,
        TestPieces.pointer("f"),
        "r1"
      )
      val step = (
        AskMade.Refused(AskMade.Kind.Model, "down", "v2:ab"),
        Some(Act.Sourced(from, Integrity.Member))
      )
      val written = j.encode(step)
      val source = ujson.read(written)("source").obj
      (source.keys.toVector, source("version"), source("revision"), j.decode(written)) ==> (
        Vector("version", "plugin", "key", "place", "label", "pointer", "revision", "level"),
        ujson.Num(7),
        ujson.Str("r1"),
        Right(step)
      )
    }

    test("a call's v1 digest is of its place, tool and arguments, their keys sorted") {
      // call13:service:probe10:probe_reado2;1:nd1:14:paths1:a
      val digest = "v1:0319dd8777604bcd34fab2f4971030dd5956196539cf7b3a73f93a6a6c92899c"
      (
        MovesJournal.call(probe, ToolName("probe_read"), ujson.Obj("path" -> "a", "n" -> 1)),
        MovesJournal.call(probe, ToolName("probe_read"), ujson.Obj("n" -> 1, "path" -> "a"))
      ) ==> (digest, digest)
    }

    test(
      "a recorded digest is compared under its own version and kind, and one of no known version or another kind differs"
    ) {
      val request = ModelRequest("Say hello.", Vector(Message.User("hi")))
      val args = ujson.Obj("path" -> "a")
      (
        MovesJournal.sameAsk(MovesJournal.ask(request), request),
        MovesJournal.sameAsk(MovesJournal.ask(request).replace("v1:", "v9:"), request),
        MovesJournal.sameCall(
          MovesJournal.call(probe, ToolName("probe_read"), args),
          probe,
          ToolName("probe_read"),
          args
        ),
        MovesJournal.sameCall(
          MovesJournal.call(probe, ToolName("probe_read"), args),
          probe,
          ToolName("other"),
          args
        ),
        MovesJournal.sameJson(
          MovesJournal.json("Say hello.", request.messages, schema("a", "b")),
          "Say hello.",
          request.messages,
          schema("a", "b")
        ),
        MovesJournal.sameJson(
          MovesJournal.ask(request),
          "Say hello.",
          request.messages,
          schema("a")
        ),
        MovesJournal.sameJudgment(
          MovesJournal.judgment(judged(ujson.Obj("a" -> 1))),
          judged(ujson.Obj("a" -> 1))
        ),
        MovesJournal.sameJudgment(
          MovesJournal.judgment(judged(ujson.Obj("a" -> 1))),
          judged(ujson.Obj("a" -> 2))
        )
      ) ==> (true, false, true, false, true, false, true, false)
    }
  }
}
