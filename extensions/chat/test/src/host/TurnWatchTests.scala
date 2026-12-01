package grit.chat.host

import java.time.Instant

import grit.chat.screen.ChatScreen
import grit.core.durable.StepRecord
import grit.core.edge.{RecordedStep, TurnStatus}
import grit.core.id.{ConversationId, EntryId, EntrySeq, PeriodSeq, TurnRef, TurnSeq}
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.period.{Balance, CloseReason, Closing, Flows, Probability}
import grit.core.store.{Entry, Payload, WentOn}
import grit.core.visibility.Integrity

import utest.*

/** Following a conversation, with no database: what the screen is told as entries appear
  * and turns run, finish or fail.
  */
object TurnWatchTests extends TestSuite {

  private val c = ConversationId("c")

  private def entry(seq: Long, turn: Long, message: Message): Entry =
    Entry(
      EntryId(s"e$seq"),
      c,
      TurnSeq(turn),
      None,
      EntrySeq(seq),
      Payload.Message(message),
      Instant.EPOCH,
      Integrity.Member
    )

  private def user(seq: Long, turn: Long, text: String) = entry(seq, turn, Message.User(text))

  private def reply(seq: Long, turn: Long, text: String) = entry(
    seq,
    turn,
    Message.Assistant(
      Vector(AssistantBlock.Text(text)),
      StopReason.EndTurn,
      Usage(Tokens.Zero, Tokens.Zero, Tokens.Zero, None),
      "m"
    )
  )

  /** A turn running, having recorded `recorded`, each with no output. The step the screen is
    * told is grit.turn's (`Turn.running`), not TurnWatch's: these tests pin that TurnWatch passes it
    * on. Records with no outputs do not read as a turn of this build, which `Turn.running`
    * shows in its last record; with none recorded, in `pin-models`.
    */
  private def running(recorded: String*): TurnStatus =
    TurnStatus.Running(recorded.toVector.map(n => RecordedStep(StepRecord(n, None, None), None)))

  private def all(status: TurnStatus): TurnRef => TurnStatus = _ => status

  val tests = Tests {
    test("a closing entry arrives as a closed divider: its reason and its headline") {
      val closing = Closing(
        Flows.of("We chose staging. Then lunch.", None, Vector()).getOrElse(sys.error("flows")),
        Balance.empty
      )
      val closed = Entry(
        EntryId("closing:c:1"),
        c,
        TurnSeq(1),
        None,
        EntrySeq(2),
        Payload.Closed(
          PeriodSeq.First,
          CloseReason.Resolved(Probability.of(0.86).getOrElse(sys.error("p"))),
          closing
        ),
        Instant.EPOCH,
        Integrity.Member
      )
      val entries = Vector(user(0, 0, "hi"), reply(1, 0, "hello"), closed)
      TurnWatch.step(TurnWatch.start, entries, all(TurnStatus.Unknown))._2 ==> Vector(
        ChatScreen.Msg.Arrived(
          Vector(
            ChatScreen.Said(ChatScreen.Voice.User, "hi"),
            ChatScreen.Said(ChatScreen.Voice.Reply, "hello"),
            ChatScreen
              .Said(ChatScreen.Voice.Closed, "resolved (0.86) · We chose staging.", TurnSeq(1))
          ),
          None
        )
      )
    }

    test(
      "grit's continuation note arrives as a line saying grit went on, and which turn of the task"
    ) {
      val went = Entry(
        EntryId("continued:2"),
        c,
        TurnSeq(1),
        None,
        EntrySeq(2),
        Payload.Continuation(
          TurnSeq(0),
          2,
          grit.core.store.WentOn.AtLimit,
          grit.core.store.CheckoutState.Unread
        ),
        Instant.EPOCH,
        Integrity.Member
      )
      val entries = Vector(user(0, 0, "hi"), reply(1, 0, "hello"), went)
      TurnWatch.step(TurnWatch.start, entries, all(TurnStatus.Unknown))._2 ==> Vector(
        ChatScreen.Msg.Arrived(
          Vector(
            ChatScreen.Said(ChatScreen.Voice.User, "hi"),
            ChatScreen.Said(ChatScreen.Voice.Reply, "hello"),
            ChatScreen.Said(
              ChatScreen.Voice.WentOn,
              "── grit went on (turn 2): the last turn reached its limit ──",
              TurnSeq(1)
            )
          ),
          None
        )
      )
    }

    test(
      "grit's continuation note after a failed check arrives as a line saying the check failed"
    ) {
      val failed = grit.core.store.TestWentOn.failed("make test", Some(1), "1 failed")
      val went = Entry(
        EntryId("continued:3"),
        c,
        TurnSeq(2),
        None,
        EntrySeq(2),
        Payload.Continuation(TurnSeq(0), 3, failed, grit.core.store.CheckoutState.Unread),
        Instant.EPOCH,
        Integrity.Member
      )
      (
        Replies.wentOn(went),
        Replies.wentOn(
          went.copy(payload =
            Payload
              .Continuation(TurnSeq(0), 3, WentOn.Unpushed, grit.core.store.CheckoutState.Unread)
          )
        ),
        Replies.wentOn(
          went.copy(payload =
            Payload.Continuation(
              TurnSeq(0),
              3,
              WentOn.Unopened,
              grit.core.store.CheckoutState.Unread
            )
          )
        )
      ) ==> (
        Some("── grit went on (turn 3): the check failed ──"),
        Some("── grit went on (turn 3): the branch was not offered ──"),
        Some("── grit went on (turn 3): the branch was not offered ──")
      )
    }

    test("grit's continuation note for a reviewer's findings says grit went on for them") {
      val findings = WentOn.Findings.of("Fix the doc.").fold(e => sys.error(e), identity)
      val went = Entry(
        EntryId("continued:2"),
        c,
        TurnSeq(1),
        None,
        EntrySeq(2),
        Payload.Continuation(TurnSeq(0), 2, findings, grit.core.store.CheckoutState.Unread),
        Instant.EPOCH,
        Integrity.Member
      )
      Replies.wentOn(went) ==> Some("── grit went on (turn 2): a reviewer sent findings ──")
    }

    test("the conversation so far arrives once, in order") {
      val entries = Vector(user(0, 0, "hi"), reply(1, 0, "hello"))
      val (next, msgs) = TurnWatch.step(TurnWatch.start, entries, all(TurnStatus.Unknown))
      msgs ==> Vector(
        ChatScreen.Msg
          .Arrived(
            Vector(
              ChatScreen.Said(ChatScreen.Voice.User, "hi"),
              ChatScreen.Said(ChatScreen.Voice.Reply, "hello")
            ),
            None
          )
      )
      TurnWatch.step(next, entries, all(TurnStatus.Unknown))._2 ==> Vector.empty
    }

    test("a turn's tool loop arrives as one line per call, with what it came to, in order") {
      def at(seq: Long, p: Payload) =
        Entry(
          EntryId(s"x$seq"),
          c,
          TurnSeq(0),
          None,
          EntrySeq(seq),
          p,
          Instant.EPOCH,
          Integrity.Member
        )
      def result(seq: Long, id: String, content: String, failed: Boolean, shown: String) =
        at(
          seq,
          Payload.Result(Message.ToolResult(grit.core.id.ToolCallId(id), content, failed), shown)
        )
      val called: Message.Assistant = Message.Assistant(
        Vector(
          AssistantBlock.Text("let me look"),
          AssistantBlock
            .ToolCall(grit.core.id.ToolCallId("a"), "read", ujson.Obj("path" -> "x.txt")),
          AssistantBlock.ToolCall(grit.core.id.ToolCallId("b"), "list", ujson.Obj("depth" -> 2)),
          AssistantBlock.ToolCall(
            grit.core.id.ToolCallId("s"),
            "search",
            ujson.Obj("path" -> "grit/turn", "pattern" -> "Round\\b")
          )
        ),
        StopReason.ToolUse,
        Usage(Tokens.Zero, Tokens.Zero, Tokens.Zero, None),
        "m"
      )
      val entries = Vector(
        user(0, 0, "hi"),
        at(1, Payload.Exchange(called)),
        result(2, "a", "one\ntwo\nthree", false, "read x.txt"),
        result(3, "b", "No such dir.\nat .", true, "list"),
        result(4, "s", "a:1: x", false, "search \"Round\\b\" grit/turn"),
        // A call that did not read is shown by the name it sent.
        result(5, "u", "There is no tool named `sing`.", true, "sing"),
        reply(7, 0, "done")
      )
      val (_, msgs) = TurnWatch.step(TurnWatch.start, entries, all(TurnStatus.Unknown))
      msgs ==> Vector(
        ChatScreen.Msg.Arrived(
          Vector(
            ChatScreen.Said(ChatScreen.Voice.User, "hi"),
            ChatScreen.Said(ChatScreen.Voice.Tool, "read x.txt ← 3 lines"),
            ChatScreen.Said(ChatScreen.Voice.Tool, "list ← No such dir."),
            ChatScreen.Said(ChatScreen.Voice.Tool, "search \"Round\\b\" grit/turn ← 1 line"),
            ChatScreen.Said(ChatScreen.Voice.Tool, "sing ← There is no tool named `sing`."),
            ChatScreen.Said(ChatScreen.Voice.Reply, "done")
          ),
          None
        )
      )
    }

    test("a running turn's call that asks is told once, and put away once it moves on") {
      val call = grit.core.id.ToolCallId("t1")
      def at(seq: Long, p: Payload) =
        Entry(
          EntryId(s"x$seq"),
          c,
          TurnSeq(0),
          None,
          EntrySeq(seq),
          p,
          Instant.EPOCH,
          Integrity.Member
        )
      val asking = Vector(user(0, 0, "edit it"), at(1, Payload.Ask(call, "Edit a.txt")))
      val turn = TurnRef(c, TurnSeq(0))
      val (waiting, first) =
        TurnWatch.step(TurnWatch.start, asking, all(running("call:0:0:approve")))
      first.lastOption ==>
        Some(ChatScreen.Msg.Asking(Some(ChatScreen.Asked(turn.workflowId, call, "Edit a.txt"))))
      TurnWatch.step(waiting, asking, all(running("call:0:0:approve")))._2 ==> Vector.empty
      val begun = asking :+ at(2, Payload.Attempt(call))
      TurnWatch.step(waiting, begun, all(running("call:0:0:approve")))._2.lastOption ==>
        Some(ChatScreen.Msg.Asking(None))
      val done = asking :+ at(
        2,
        Payload.Result(Message.ToolResult(call, "denied", true), "edit a.txt")
      )
      TurnWatch.step(waiting, done, all(running("call:0:0")))._2.lastOption ==>
        Some(ChatScreen.Msg.Asking(None))
    }

    test("the first look says what it saw, even an empty conversation, and only the first") {
      val (looked, msgs) = TurnWatch.step(TurnWatch.start, Vector.empty, all(TurnStatus.Unknown))
      msgs ==> Vector(ChatScreen.Msg.Arrived(Vector(), None))
      TurnWatch.step(looked, Vector.empty, all(TurnStatus.Unknown))._2 ==> Vector.empty
    }

    test("a message without a reply, whose turn runs, is thinking until the reply lands") {
      val asked = Vector(user(0, 0, "hi"))
      val (thinking, first) = TurnWatch.step(TurnWatch.start, asked, all(running()))
      first ==> Vector(
        ChatScreen.Msg
          .Arrived(Vector(ChatScreen.Said(ChatScreen.Voice.User, "hi")), Some("pin-models"))
      )
      TurnWatch.step(thinking, asked, all(running()))._2 ==> Vector.empty
      TurnWatch
        .step(thinking, asked :+ reply(1, 0, "hello"), all(TurnStatus.Finished("replied")))
        ._2 ==>
        Vector(
          ChatScreen.Msg.Arrived(Vector(ChatScreen.Said(ChatScreen.Voice.Reply, "hello")), None)
        )
    }

    test("the screen is told each step the turn moves to, once") {
      val asked = Vector(user(0, 0, "hi"))
      val (assembling, _) = TurnWatch.step(TurnWatch.start, asked, all(running()))
      val (answering, moved) = TurnWatch.step(assembling, asked, all(running("assemble")))
      moved ==> Vector(ChatScreen.Msg.Arrived(Vector(), Some("assemble")))
      TurnWatch.step(answering, asked, all(running("assemble")))._2 ==> Vector.empty
    }

    test("a turn that finished with no reply is reported once, as failed") {
      val asked = Vector(user(0, 0, "hi"))
      val (after, msgs) =
        TurnWatch.step(TurnWatch.start, asked, all(TurnStatus.Finished("failed: Model(down)")))
      msgs ==> Vector(
        ChatScreen.Msg.Arrived(Vector(ChatScreen.Said(ChatScreen.Voice.User, "hi")), None),
        ChatScreen.Msg.Failed("failed: Model(down)")
      )
      TurnWatch
        .step(after, asked, all(TurnStatus.Finished("failed: Model(down)")))
        ._2 ==> Vector.empty
    }

    test("a turn's summary is told once, when it is written") {
      val answered = Vector(user(0, 0, "hi"), reply(1, 0, "hello"))
      val (seen, _) = TurnWatch.step(TurnWatch.start, answered, all(TurnStatus.Finished("replied")))
      val summary = Entry(
        EntryId("e2"),
        c,
        TurnSeq(0),
        None,
        EntrySeq(2),
        Payload.Summary("greeted"),
        Instant.EPOCH,
        Integrity.Member
      )
      val (after, msgs) =
        TurnWatch.step(seen, answered :+ summary, all(TurnStatus.Finished("replied")))
      msgs ==> Vector(
        ChatScreen.Msg.Arrived(Vector(), None, Vector(ChatScreen.Summarised(TurnSeq(0), "greeted")))
      )
      TurnWatch.step(after, answered :+ summary, all(TurnStatus.Finished("replied")))._2 ==>
        Vector.empty
    }

    test("only the latest message's turn decides thinking") {
      val entries = Vector(user(0, 0, "old"), reply(1, 0, "answered"), user(2, 1, "new"))
      val asked: TurnRef => TurnStatus =
        t => if (t.turnSeq == TurnSeq(1)) running() else TurnStatus.Finished("x")
      TurnWatch.step(TurnWatch.start, entries, asked)._1.thinking ==> true
    }
  }
}
