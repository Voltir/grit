package grit.core.tool

import scala.collection.immutable.VectorMap

import grit.core.approval.Approval
import grit.core.flow.{Tainted, TestTainted}
import grit.core.id.{TestCallSlots, ToolCallId}
import grit.core.message.{AssistantBlock, Message}
import grit.core.model.{ArgRepair, NameRepair}
import grit.core.place.Place
import grit.core.visibility.Integrity
import grit.core.visibility.TestLabels.place
import grit.dbos.sql.TestTx

import utest.*

/** [[Toolbox]]: distinct names, schemas in order, and what binding a call comes to; and the
  * result each [[Outcome]] gives the model.
  */
object ToolboxTests extends TestSuite {

  private val echo: Tool[String] = Tool(
    ToolSpec(
      ToolName("echo"),
      "Says it back.",
      Args.of((text = Field.text("What to say."))).map(_.text)
    ),
    Gate.Free,
    t => t,
    Believed.Default,
    t => Outcome.Done(t)
  )

  private val shout: Tool[String] = Tool(
    ToolSpec(
      ToolName("shout"),
      "Says it loudly.",
      Args.of((text = Field.text("What to shout."))).map(_.text)
    ),
    Gate.Ask(t => s"shout $t"),
    t => s"\n  $t\nloudly ",
    Believed.Default,
    t => Outcome.Done(t.toUpperCase)
  )

  /** A call of `name` with `args`, stamped above every requirement here. */
  private def call(name: String, args: ujson.Value): Tainted[AssistantBlock.ToolCall] =
    TestTainted.authority(AssistantBlock.ToolCall(ToolCallId("c1"), name, args))

  private val box = Toolbox.of(echo, shout) match {
    case Right(b) => b
    case Left(d) => throw new java.lang.AssertionError(s"duplicate $d")
  }

  val tests = Tests {
    test("a name offered twice is refused") {
      Toolbox.of(echo, shout, echo).map(_.names) ==> Left(DuplicateName(ToolName("echo")))
    }

    test("joined: the first's tools, then the second's; a name both hold is refused") {
      val echoes =
        Toolbox.of(echo).fold(d => throw new java.lang.AssertionError(d.toString), identity)
      val shouts =
        Toolbox.of(shout).fold(d => throw new java.lang.AssertionError(d.toString), identity)
      Toolbox.joined(shouts, echoes).map(_.names) ==> Right(
        Vector(ToolName("shout"), ToolName("echo"))
      )
      Toolbox.joined(box, echoes).map(_.names) ==> Left(DuplicateName(ToolName("echo")))
    }

    test("schemas and names come in the order given") {
      box.names ==> Vector(ToolName("echo"), ToolName("shout"))
      box.schemas(strict = true).map(s => (s.name, s.strict)) ==>
        Vector(("echo", true), ("shout", true))
    }

    test(
      "a tool that asks first tells the model that calling it is how the person is asked; a free one is as written"
    ) {
      // Pinned whole: the model is told this of every gated tool, hosted and gone ones too.
      val asks = "Calling this tool asks the person to approve the call; do not ask in your " +
        "reply. If they decline, nothing runs."
      box.schemas(strict = false).map(_.description) ==>
        Vector("Says it back.", s"Says it loudly. $asks")
      val hosted =
        new Hosted(shout.spec, Gate.Ask((t: String) => t), (t: String) => t, Believed.Default)
      hosted.schema(false).description ==> s"Says it loudly. $asks"
      Tool.gone(hosted.entry).schema(false).description ==> s"Says it loudly. $asks"
      Tool.gone(echo.entry).schema(false).description ==> "Says it back."
    }

    test(
      "an advertised tool is offered as its entry, a call bound as sent and shown as its compact JSON cut to ShownMax; one that asks first is not offered"
    ) {
      val schema = ujson.Obj(
        "type" -> "object",
        "properties" -> ujson.Obj("query" -> ujson.Obj("type" -> "string"))
      )
      val entry = ToolSet.Entry(ToolName("github_search"), "Searches.", schema, false, Retry.Rerun)
      val advertised =
        Hosted.advertised(entry).getOrElse(throw new java.lang.AssertionError("not offered"))
      advertised.entry ==> entry
      val sent = ujson.Obj("query" -> ("x" * 200), "page" -> 2)
      val boxed = Toolbox.of(advertised).getOrElse(throw new java.lang.AssertionError())
      boxed.bind(call("github_search", sent), Repairs.All) match {
        case Right(b: Bound.Hosted) =>
          (b.shown, b.arguments, b.ask, b.retry) ==>
            (s"github_search ${sent.render().take(Hosted.ShownMax)}", sent, None, Retry.Rerun)
        case other => throw new java.lang.AssertionError(s"not hosted: $other")
      }
      Hosted.ShownMax ==> 120
      boxed.bind(call("github_search", ujson.Str("x")), Repairs.All).map(_.tool) ==>
        Left(CallError.BadArgs(ToolName("github_search"), ArgsError.NotAnObject("\"x\""), "x"))
      Hosted.advertised(entry.copy(asks = true)).map(_.entry) ==> None
    }

    test(
      "a call stamped below its tool's requirement is withheld, saying plainly what can't be done; one at or above it binds"
    ) {
      val guarded = Toolbox
        .of(
          new Hosted(echo.spec, Gate.Free, (t: String) => t, Believed.Default)
            .requiring(Integrity.Member)
            .over { t =>
              Outcome.Done(t)
            }
        )
        .fold(d => throw new java.lang.AssertionError(d.toString), identity)
      val sent: AssistantBlock.ToolCall =
        AssistantBlock.ToolCall(ToolCallId("c1"), "echo", ujson.Obj("text" -> "hi"))
      def stamped(at: Integrity) = guarded.bind(TestTainted.at(sent, at), Repairs.All)
      stamped(Integrity.Outside).map(_.tool) ==>
        Left(CallError.Withheld(ToolName("echo"), "use echo", Integrity.Member, Integrity.Outside))
      stamped(Integrity.Outside).left.map(_.message) ==> Left(
        "You can't use echo right now, because of something you read; nothing was done, so " +
          "answer without it."
      )
      stamped(Integrity.Member).map(_.tool) ==> Right(ToolName("echo"))
      stamped(Integrity.Authority).map(_.tool) ==> Right(ToolName("echo"))
      // A tool requiring nothing binds a call stamped at the least.
      box.bind(TestTainted.at(sent, Integrity.Untrusted), Repairs.All).map(_.tool) ==>
        Right(ToolName("echo"))
    }

    test("a request an edge was sent binds unstamped, whatever its tool requires") {
      val guarded = Toolbox
        .of(
          new Hosted(echo.spec, Gate.Free, (t: String) => t, Believed.Default)
            .requiring(Integrity.Member)
            .over { t =>
              Outcome.Done(t)
            }
        )
        .fold(d => throw new java.lang.AssertionError(d.toString), identity)
      val sent: AssistantBlock.ToolCall =
        AssistantBlock.ToolCall(ToolCallId("c1"), "echo", ujson.Obj("text" -> "hi"))
      guarded.requested(sent, Repairs.All, None, Place.Everywhere).map(_.tool) ==> Right(
        ToolName("echo")
      )
    }

    test(
      "a changing tool gone from this build stands in under its entry, changing: a request naming no destination is misdirected"
    ) {
      val entry =
        new Hosted(echo.spec, Gate.Free, (t: String) => t, Believed.Default).changing.entry
      val gone = Tool.gone(entry)
      val box = Toolbox.of(gone).fold(d => throw new java.lang.AssertionError(d.toString), identity)
      (
        gone.entry,
        box
          .requested(
            AssistantBlock.ToolCall(ToolCallId("c1"), "echo", ujson.Obj("text" -> "hi")),
            Repairs.All,
            None,
            Place.Everywhere
          )
          .left
          .map(_.message)
      ) ==> (entry, Left("echo was told no place to write to; it did not run."))
    }

    test(
      "a changing tool binds no call, which would run with no destination; its description binds one changing"
    ) {
      val described = new Hosted(echo.spec, Gate.Free, (t: String) => t, Believed.Default).changing
      val ran = new StringBuilder
      val box = Toolbox
        .of(described.over { t =>
          ran.append(t)
          Outcome.Done(t)
        })
        .fold(d => throw new java.lang.AssertionError(d.toString), identity)
      val engine = Toolbox
        .of(described)
        .fold(d => throw new java.lang.AssertionError(d.toString), identity)
      val sent = call("echo", ujson.Obj("text" -> "hi"))
      (
        box.bind(sent, Repairs.All).map(_.tool),
        engine.bind(sent, Repairs.All).map {
          case h: Bound.Hosted => (h.destination, h.changes)
          case other => throw new java.lang.AssertionError(s"not hosted: $other")
        },
        ran.result()
      ) ==> (
        Left(CallError.Misdirected(ToolName("echo"), None)),
        Right((None, true)),
        ""
      )
    }

    test("a tool requires member when it writes and nothing otherwise, unless it declares more") {
      val writes = Writes
        .of[Place](VectorMap("general" -> place("slack:T/C1")), p => p, "The channel.")
        .fold(e => throw new java.lang.AssertionError(e), identity)
      val writing = Hosted
        .writing(echo.spec, Gate.Free, (t: String) => t, writes, Believed.Default)
        .fold(e => throw new java.lang.AssertionError(e), identity)
      (
        echo.entry.requires,
        writing.entry.requires,
        writing.over((t, _) => Outcome.Done(t)).entry.requires,
        new Hosted(echo.spec, Gate.Free, (t: String) => t, Believed.Default)
          .requiring(Integrity.Member)
          .entry
          .requires
      ) ==> (Integrity.Untrusted, Integrity.Member, Integrity.Member, Integrity.Member)
      // A recorded tool this build lacks keeps what it required.
      val required = echo.entry.copy(requires = Integrity.Member)
      Tool.gone(required).entry ==> required
    }

    test(
      "a keeping call is told the integrity it was stamped at, and runs in the transaction given"
    ) {
      val keeper = Hosted.keeping(echo.spec, (t: String) => t, Integrity.Outside, Believed.Own) {
        (t, _, stamped) => Right(Outcome.Done(t, Some(stamped)))
      }
      val keeps =
        Toolbox.of(keeper).fold(d => throw new java.lang.AssertionError(d.toString), identity)
      val sent: AssistantBlock.ToolCall =
        AssistantBlock.ToolCall(ToolCallId("c1"), "echo", ujson.Obj("text" -> "hi"))
      keeps.bind(TestTainted.at(sent, Integrity.Member), Repairs.All) match {
        case Right(k: Bound.Keeping) =>
          (k.shown, k(TestCallSlots.First)(using TestTx.fake)) ==> (
            "echo hi",
            Right(Outcome.Done("hi", Some(Integrity.Member)))
          )
        case other => throw new java.lang.AssertionError(s"not keeping: $other")
      }
    }

    test(
      "a believing tool's call is believed as its arguments say, bound for an edge or run here"
    ) {
      val described = new Hosted(echo.spec, Gate.Free, (t: String) => t, Believed.Default)
        .believing(t => Believed.At(if (t == "page") Integrity.Untrusted else Integrity.Member))
      val engine = Toolbox
        .of(described)
        .fold(d => throw new java.lang.AssertionError(d.toString), identity)
      val here = Toolbox
        .of(described.over(t => Outcome.Done(t)))
        .fold(d => throw new java.lang.AssertionError(d.toString), identity)
      def believed(box: Toolbox[{}], text: String): Option[Believed] =
        box.bind(call("echo", ujson.Obj("text" -> text)), Repairs.All).toOption.collect {
          case h: Bound.Hosted => h.output
          case f: Bound.Free => f.output
        }
      (
        believed(engine, "page"),
        believed(engine, "code"),
        believed(here, "page"),
        believed(here, "code")
      ) ==> (
        Some(Believed.At(Integrity.Untrusted)),
        Some(Believed.At(Integrity.Member)),
        Some(Believed.At(Integrity.Untrusted)),
        Some(Believed.At(Integrity.Member))
      )
    }

    test("believing holds through requiring, logging and changing, made before or after them") {
      val plain = new Hosted(echo.spec, Gate.Free, (t: String) => t, Believed.Own)
      val reads: String -> Believed =
        t => Believed.At(if (t == "page") Integrity.Untrusted else Integrity.Member)
      def rest(h: Hosted[String]): Hosted[String] =
        h.requiring(Integrity.Member).logging((_, _, _) => None).changing
      val made = Vector(
        rest(plain.believing(reads)),
        plain.requiring(Integrity.Member).believing(reads).logging((_, _, _) => None).changing,
        plain.requiring(Integrity.Member).logging((_, _, _) => None).believing(reads).changing,
        rest(plain).believing(reads)
      )
      made.map { h =>
        Toolbox
          .of(h)
          .fold(d => throw new java.lang.AssertionError(d.toString), identity)
          .bind(call("echo", ujson.Obj("text" -> "page")), Repairs.All)
          .toOption
          .collect { case b: Bound.Hosted => (b.output, b.changes) }
      } ==> Vector.fill(4)(Some((Believed.At(Integrity.Untrusted), true)))
    }

    test("a free call binds with nothing to ask, and runs") {
      box.bind(call("echo", ujson.Obj("text" -> "hi")), Repairs.All) match {
        case Right(b: Bound.Free) =>
          (b.tool, b.shown, b(TestCallSlots.First)) ==> (
            ToolName("echo"),
            "echo hi",
            Outcome.Done("hi")
          )
        case other => throw new java.lang.AssertionError(s"not free: $other")
      }
    }

    test("a gated call carries what the person is shown, and runs only when approved") {
      box.bind(call("shout", ujson.Obj("text" -> "hi")), Repairs.All) match {
        case Right(b: Bound.Gated) =>
          b.ask ==> "shout hi"
          b.shown ==> "shout hi loudly"
          b(Approval.Approved, TestCallSlots.First) ==> Outcome.Done("HI")
          b(Approval.Declined(Some("too loud")), TestCallSlots.First) ==> Outcome.Declined(
            Some("too loud")
          )
          b(Approval.Declined(None), TestCallSlots.First) ==> Outcome.Declined(None)
          // Nobody answering is not the person declining.
          b(Approval.TimedOut, TestCallSlots.First) ==> Outcome.Unanswered
        case other => throw new java.lang.AssertionError(s"not gated: $other")
      }
    }

    test("a pure tool included comes first, and not under a name already offered") {
      box.including(shout).map(_.names) ==> Left(DuplicateName(ToolName("shout")))
      val loud = Tool(
        ToolSpec(ToolName("loud"), "Loud.", Args.of((text = Field.text("What."))).map(_.text)),
        Gate.Free,
        _ => " ",
        Believed.Default,
        t => Outcome.Done(t)
      )
      // Shown with nothing after its name when what it acts on is blank.
      Toolbox
        .of(loud)
        .toOption
        .flatMap(_.bind(call("loud", ujson.Obj("text" -> "x")), Repairs.All).toOption)
        .map(_.shown) ==> Some("loud")
      box.including(loud).map(_.names) ==>
        Right(Vector(ToolName("loud"), ToolName("echo"), ToolName("shout")))
    }

    test("an unknown tool is refused, naming the tools there are") {
      val refused = box.bind(call("sing", ujson.Obj()), Repairs.All)
      refused.map(_.tool) ==> Left(CallError.Unknown("sing", box.names))
      refused.left.map(_.message) ==>
        Left("There is no tool named `sing`; the tools are `echo`, `shout`.")
    }

    test("arguments that do not read are refused, echoing what was sent") {
      val refused = box.bind(call("echo", ujson.Obj("text" -> 3)), Repairs.All)
      refused.left.map(_.message) ==> Left(
        "The call to `echo` was not run: `text` takes text, not 3. You sent: {\"text\":3}"
      )
    }

    test("a name with leaked harmony tokens binds to the tool it names") {
      val bound =
        box.bind(call("echo<|channel|>commentary", ujson.Obj("text" -> "hi")), Repairs.All)
      bound.map(_.tool) ==> Right(ToolName("echo"))
      Toolbox.named("grep<|channel|>json", NameRepair.HarmonyCut) ==> "grep"
      Toolbox.named("<|x", NameRepair.HarmonyCut) ==> ""
      box.bind(call("sing<|channel|>x", ujson.Obj()), Repairs.All).left.map(_.message) ==>
        Left("There is no tool named `sing<|channel|>x`; the tools are `echo`, `shout`.")
    }

    test("a name is taken as sent when its pair's names are not repaired") {
      val asSent = Repairs(NameRepair.AsSent, ArgRepair.values.toSet)
      Toolbox.named("grep<|channel|>json", NameRepair.AsSent) ==> "grep<|channel|>json"
      box
        .bind(call("echo<|channel|>commentary", ujson.Obj("text" -> "hi")), asSent)
        .left
        .map(_.message) ==>
        Left("There is no tool named `echo<|channel|>commentary`; the tools are `echo`, `shout`.")
      box.bind(call("echo", ujson.Obj("text" -> "hi")), asSent).map(_.tool) ==> Right(
        ToolName("echo")
      )
    }

    test("arguments that were not JSON are refused, echoing their text") {
      // The wire keeps text that does not parse as a JSON string (OpenRouterJson).
      box.bind(call("echo", ujson.Str("{text: hi")), Repairs.All).left.map(_.message) ==> Left(
        "The call to `echo` was not run: The arguments must be a JSON object, not " +
          "\"{text: hi\". You sent: {text: hi"
      )
    }

    test("the echo of what was sent is cut") {
      val long = "x" * 1000
      box.bind(call("echo", ujson.Obj("text" -> 1, "pad" -> long)), Repairs.All).left.map {
        case CallError.BadArgs(_, _, sent) => sent.length
        case _ => -1
      } ==> Left(CallError.Echoed)
    }

    test("an empty toolbox says no tool is offered") {
      val empty = Toolbox.of[{}]() match {
        case Right(b) => b
        case Left(d) => throw new java.lang.AssertionError(s"duplicate $d")
      }
      empty.bind(call("echo", ujson.Obj()), Repairs.All).left.map(_.message) ==>
        Left("There is no tool named `echo`, and no tool is offered.")
    }

    test("each outcome as the model reads it") {
      val id = ToolCallId("c1")
      Outcome.Done("ok").result(id) ==> Message.ToolResult(id, "ok", isError = false)
      Outcome.Failed("bad").result(id) ==> Message.ToolResult(id, "bad", isError = true)
      // Each labelled first, so the model reads neither as a broken result; and nobody
      // answering is never told as the person declining, nor grit's words as theirs.
      Outcome.Declined(None).result(id) ==>
        Message.ToolResult(
          id,
          "Declined: the person you are answering declined this call; it did not run.",
          isError = true
        )
      // Their reason is their own message (Payload.Declined), never the result's.
      Outcome.Declined(Some("not now")).result(id) ==> Outcome.Declined(None).result(id)
      Outcome.Unanswered.result(id) ==>
        Message.ToolResult(
          id,
          "Unanswered: nobody answered in time; the call did not run.",
          isError = true
        )
      Outcome.Interrupted.result(id).isError ==> true
      assert(Outcome.Interrupted.result(id).content.contains("may have partly run"))
      CallError.Unknown("x", Vector.empty).outcome ==>
        Outcome.Failed("There is no tool named `x`, and no tool is offered.")
    }
  }
}
