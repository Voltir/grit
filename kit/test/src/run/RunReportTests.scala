package grit.kit.run

import java.time.Instant

import grit.core.id.{ConversationId, EntryId, EntrySeq, ToolCallId, TurnSeq}
import grit.core.message.{AssistantBlock, Message, StopReason, Usage}
import grit.core.store.{Entry, Payload}
import grit.core.visibility.Integrity

import utest.*

object RunReportTests extends TestSuite {

  private val conversation = ConversationId("c1")

  private val at = Instant.parse("2026-11-02T10:00:00Z")

  private def call(name: String): RunReport.Call = RunReport.Call(name, ujson.Obj())

  private def reading(path: String): RunReport.Call =
    RunReport.Call("read", ujson.Obj("path" -> ujson.Str(path)))

  private def round(calls: Vector[RunReport.Call]): RunReport.Round =
    RunReport.Round(calls, None)

  private def entry(seq: Int, payload: Payload): Entry =
    Entry(
      EntryId(s"e$seq"),
      conversation,
      TurnSeq(0),
      None,
      EntrySeq(seq),
      payload,
      at,
      Integrity.Member
    )

  private def turn(
      seq: Int,
      rounds: Vector[RunReport.Round],
      results: Vector[RunReport.Result] = Vector.empty
  ): RunReport.Turn = RunReport.Turn(TurnSeq(seq), rounds, results)

  val tests = Tests {
    test("a round with two calls is counted as a round with more than one") {
      RunReport.lines(
        conversation,
        Vector(
          turn(0, Vector(round(Vector(reading("a"), reading("b"))), round(Vector(reading("c")))))
        )
      ) ==> Vector(
        "conversation c1",
        "turn 0 · 2 rounds with tool calls · 3 calls · 1 round with more than one",
        "  tool read · 3 calls · 0 bytes",
        "  no edit or write",
        "  run wait: 0s",
        "all turns · 2 rounds with tool calls · 3 calls · 1 round with more than one",
        "  tool read · 3 calls · 0 bytes",
        "  no edit or write",
        "  run wait: 0s"
      )
    }

    test("a path read twice is listed with its count, and one read once is not") {
      RunReport.lines(
        conversation,
        Vector(
          turn(
            0,
            Vector(
              round(Vector(reading("src/a.scala"), reading("src/b.scala"), reading("src/a.scala")))
            )
          )
        )
      ) ==> Vector(
        "conversation c1",
        "turn 0 · 1 round with tool calls · 3 calls · 1 round with more than one",
        "  tool read · 3 calls · 0 bytes",
        "  read src/a.scala · 2 times",
        "  no edit or write",
        "  run wait: 0s",
        "all turns · 1 round with tool calls · 3 calls · 1 round with more than one",
        "  tool read · 3 calls · 0 bytes",
        "  read src/a.scala · 2 times",
        "  no edit or write",
        "  run wait: 0s"
      )
    }

    test("rounds before the first edit count the rounds with no edit or write") {
      val edited = turn(
        0,
        Vector(
          round(Vector(reading("a"))),
          round(Vector(reading("b"))),
          round(Vector(call("edit"))),
          round(Vector(reading("c")))
        )
      )
      val unedited = turn(1, Vector(round(Vector(reading("d"))), round(Vector(reading("e")))))
      RunReport.lines(conversation, Vector(edited, unedited)) ==> Vector(
        "conversation c1",
        "turn 0 · 4 rounds with tool calls · 4 calls · 0 rounds with more than one",
        "  tool read · 3 calls · 0 bytes",
        "  tool edit · 1 call · 0 bytes",
        "  rounds before first edit: 2",
        "  run wait: 0s",
        "turn 1 · 2 rounds with tool calls · 2 calls · 0 rounds with more than one",
        "  tool read · 2 calls · 0 bytes",
        "  no edit or write",
        "  run wait: 0s",
        "all turns · 6 rounds with tool calls · 6 calls · 0 rounds with more than one",
        "  tool read · 5 calls · 0 bytes",
        "  tool edit · 1 call · 0 bytes",
        "  rounds before first edit: 2",
        "  run wait: 0s"
      )
    }

    test("bytes per tool sum its results' content lengths") {
      val ran = turn(
        0,
        Vector(
          RunReport.Round(Vector(call("run"), reading("a")), Some(at)),
          RunReport.Round(Vector(reading("b")), Some(at.plusSeconds(3)))
        ),
        Vector(
          RunReport.Result("run", 40),
          RunReport.Result("read", 60),
          RunReport.Result("read", 5)
        )
      )
      RunReport.lines(conversation, Vector(ran)) ==> Vector(
        "conversation c1",
        "turn 0 · 2 rounds with tool calls · 3 calls · 1 round with more than one",
        "  tool run · 1 call · 40 bytes",
        "  tool read · 2 calls · 65 bytes",
        "  no edit or write",
        "  run wait: 3s",
        "all turns · 2 rounds with tool calls · 3 calls · 1 round with more than one",
        "  tool run · 1 call · 40 bytes",
        "  tool read · 2 calls · 65 bytes",
        "  no edit or write",
        "  run wait: 3s"
      )
    }

    test("a turn read from its entries counts a result's bytes as UTF-8") {
      val asked = ToolCallId("call-1")
      val written = Vector(
        entry(
          1,
          Payload.Exchange(
            Message.Assistant(
              Vector(AssistantBlock.ToolCall(asked, "read", ujson.Obj("path" -> ujson.Str("a")))),
              StopReason.ToolUse,
              Usage.Zero,
              "test"
            )
          )
        ),
        entry(2, Payload.Result(Message.ToolResult(asked, "héllo", false), "read a"))
      )
      RunReport.lines(
        conversation,
        Vector(RunReport.Turn.of(TurnSeq(0), written, Vector.empty))
      ) ==>
        Vector(
          "conversation c1",
          "turn 0 · 1 round with tool calls · 1 call · 0 rounds with more than one",
          "  tool read · 1 call · 6 bytes",
          "  no edit or write",
          "  run wait: 0s",
          "all turns · 1 round with tool calls · 1 call · 0 rounds with more than one",
          "  tool read · 1 call · 6 bytes",
          "  no edit or write",
          "  run wait: 0s"
        )
    }

    test("the totals line sums every turn") {
      val first = turn(0, Vector(round(Vector(reading("a")))))
      val second = turn(
        1,
        Vector(
          RunReport.Round(Vector(call("run"), reading("b")), Some(at)),
          RunReport.Round(Vector(reading("c")), Some(at.plusSeconds(4)))
        )
      )
      RunReport.lines(conversation, Vector(first, second)) ==> Vector(
        "conversation c1",
        "turn 0 · 1 round with tool calls · 1 call · 0 rounds with more than one",
        "  tool read · 1 call · 0 bytes",
        "  no edit or write",
        "  run wait: 0s",
        "turn 1 · 2 rounds with tool calls · 3 calls · 1 round with more than one",
        "  tool run · 1 call · 0 bytes",
        "  tool read · 2 calls · 0 bytes",
        "  no edit or write",
        "  run wait: 4s",
        "all turns · 3 rounds with tool calls · 4 calls · 1 round with more than one",
        "  tool read · 3 calls · 0 bytes",
        "  tool run · 1 call · 0 bytes",
        "  no edit or write",
        "  run wait: 4s"
      )
    }

    test(
      "a run round's wait is the time to the next model call, and unknown when a start is not recorded"
    ) {
      def waited(second: Option[Instant]): Option[String] =
        RunReport
          .lines(
            conversation,
            Vector(
              RunReport.Turn(
                TurnSeq(0),
                Vector(
                  RunReport.Round(Vector(call("run")), Some(at)),
                  RunReport.Round(Vector(reading("a")), second)
                ),
                Vector.empty
              )
            )
          )
          .find(_.startsWith("  run wait"))
      waited(Some(at.plusSeconds(65))) ==> Some("  run wait: 1m 5s")
      waited(None) ==> Some("  run wait: unknown")
    }
  }
}
