package grit.app.main

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import grit.core.host.{Allowlist, Argv, HostError}
import grit.core.id.{ToolCallId, TurnRef}
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.place.{Directory, Place}
import grit.core.provider.{ModelRequest, Provider, ProviderError}
import grit.core.store.{Entry, Payload}
import grit.core.visibility.{
  Cleared,
  Compartments,
  DeclaredLabel,
  Label,
  Labelled,
  Level,
  Party,
  RoomLabels,
  Subject,
  Visibility
}
import grit.dbos.engine.{Engine, LiveEngine}
import grit.dbos.sql.TestPostgres
import grit.kit.deployment.Offered
import grit.models.{StubClassifier, StubModels}
import grit.turn.Turn

import utest.*

/** A turn offered an allowlisted set, against Postgres and DBOS with the real coding tools over a
  * temporary checkout: its model writes a file, runs a listed program and an unlisted one, and
  * nothing asks.
  */
object AllowlistLiveTests extends TestSuite {
  import LiveTurn.*

  private def right[A](e: Either[String, A]): A =
    e.fold(why => throw new java.lang.AssertionError(why), identity)

  private val touch = right(Argv.of("touch", "x"))

  /** The checkout's allowlist: its own `./hello` script, with any arguments, cleared so the
    * machine guard starts it unasked when its arguments stay inside, as a deployment clears its
    * builds (ADR 0069): this turn runs with no classifier for the guard to ask.
    */
  private val allowlist = {
    val hello = Allowlist.Rule.Leading(right(Argv.of("./hello")))
    right(Allowlist.of(Vector(hello), 30.seconds, Vector(hello)))
  }

  /** Calls `write`, then `run` of `./hello`, then `run` of `touch x`, one per model call, then
    * answers with each result in order.
    */
  private final class Calling extends Provider {
    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = {
      val usage = Usage(Tokens.Zero, Tokens.Zero, Tokens.Zero, Some(BigDecimal(0)))
      def calling(id: String, tool: String, args: ujson.Obj): Message.Assistant =
        Message.Assistant(
          Vector(AssistantBlock.ToolCall(ToolCallId(id), tool, args)),
          StopReason.ToolUse,
          usage,
          "m"
        )
      val results = request.messages.collect { case Message.ToolResult(_, content, _) => content }
      Right(results.size match {
        case 0 => calling("w", "write", ujson.Obj("path" -> "made.txt", "content" -> "made\n"))
        case 1 => calling("r", "run", ujson.Obj("program" -> "./hello"))
        case 2 => calling("t", "run", ujson.Obj("program" -> "touch", "args" -> ujson.Arr("x")))
        case _ =>
          Message.Assistant(
            Vector(AssistantBlock.Text(results.mkString("\n---\n"))),
            StopReason.EndTurn,
            usage,
            "m"
          )
      })
    }
  }

  /** A checkout holding an executable `./hello` that says where it ran, handed to `body`, then
    * deleted.
    */
  private def checkout[A](body: Path => A): A = {
    val root = Files.createTempDirectory("grit-allowlist").toRealPath()
    try {
      val hello = root.resolve("hello")
      val _ = Files.writeString(hello, "#!/bin/sh\necho \"hello from $(pwd)\"\n")
      val _ = Files.setPosixFilePermissions(hello, PosixFilePermissions.fromString("rwx------"))
      body(root)
    } finally
      Files.walk(root).sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.delete(p))
  }

  /** The checkout's `./hello` listed but not cleared, so the machine guard asks of each run. */
  private val unclearedHello =
    right(Allowlist.of(Vector(Allowlist.Rule.Leading(right(Argv.of("./hello")))), 30.seconds))

  /** Calls `run` of `./hello` once, then answers with its result. */
  private final class Running extends Provider {
    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = {
      val usage = Usage(Tokens.Zero, Tokens.Zero, Tokens.Zero, Some(BigDecimal(0)))
      val results = request.messages.collect { case Message.ToolResult(_, content, _) => content }
      Right(
        if (results.isEmpty)
          Message.Assistant(
            Vector(
              AssistantBlock.ToolCall(ToolCallId("r"), "run", ujson.Obj("program" -> "./hello"))
            ),
            StopReason.ToolUse,
            usage,
            "m"
          )
        else
          Message.Assistant(
            Vector(AssistantBlock.Text(results.mkString)),
            StopReason.EndTurn,
            usage,
            "m"
          )
      )
    }
  }

  /** A deployment whose unplaced rooms are not labelled yet (ADR 0033), `root` declared at
    * `declared` (`None`: unplaced); the stub's models cleared for everything, and the stub
    * classifier, the machine guard's, for internal.
    */
  private def labelling(root: Path, declared: Option[DeclaredLabel]): Visibility = {
    val internal = Label.at(Level.Internal)
    val checkout = Place.of(right(Directory.of(root.toString)))
    right(
      for {
        rooms <- RoomLabels
          .of(
            declared.map(checkout -> _).toVector,
            Labelled.Unmapped(Label.Public)
          )
          .left
          .map(_.written)
        stub <- Party.of(StubModels.Ref).toRight("the stub's party")
        v <- Visibility
          .of(
            Compartments.Shipped,
            rooms,
            Vector.empty,
            Vector.empty,
            clearances = Vector(
              Cleared(stub, Compartments.Shipped.top),
              Cleared(Party.Service(StubClassifier.Service), internal)
            )
          )
          .left
          .map(_.toString)
      } yield v
    )
  }

  private def own(engine: Engine^, turn: TurnRef): Vector[Entry] =
    engine.db
      .read(Subject.Conversation(turn.conversationId))(engine.entries.list(turn.conversationId))
      .getOrElse(Vector.empty)
      .filter(_.turnSeq == turn.turnSeq)

  val tests = Tests {
    test(
      "an allowlisted turn writes and runs a listed program unasked, and its unlisted run fails, running nothing"
    ) {
      checkout { root =>
        val engine = LiveEngine.open(TestPostgres.freshDatabase("allowlist_run"), Turn.Epoch)
        try {
          launchIn(
            engine,
            engine.entries,
            new Calling,
            root,
            offered = Offered.Allowlisted(allowlist)
          )
          val turn = say(engine, "make it")
          val _ = engine.awaitTurn(turn)
          val entries = own(engine, turn)
          (
            entries.collect { case Entry(_, _, _, _, _, a: Payload.Ask, _, _) => a },
            entries.collect {
              case Entry(
                    _,
                    _,
                    _,
                    _,
                    _,
                    Payload.Result(Message.ToolResult(_, content, failed), _),
                    _,
                    _
                  ) =>
                (content, failed)
            },
            Some(root.resolve("made.txt")).filter(Files.exists(_)).map(Files.readString),
            Files.exists(root.resolve("x"))
          ) ==> (
            Vector.empty,
            Vector(
              ("Wrote made.txt: 1 line.", false),
              (s"Exit code 0. Output:\nhello from $root\n", false),
              (
                s"${HostError.Unlisted(touch).message} Only these programs run here: " +
                  "`./hello`, each as the run tool's description lists it.",
                true
              )
            ),
            Some("made\n"),
            false
          )
        } finally engine.close()
      }
    }

    test(
      "under an unmapped default, a run code does not clear is asked of the classifier from a room it is cleared for, refused unasked from one above it, and not sent from an unplaced one"
    ) {
      def ran(name: String, declared: Option[DeclaredLabel]): String = checkout { root =>
        val visibility = labelling(root, declared)
        val engine = LiveEngine.open(
          TestPostgres.freshDatabase(s"allowlist_guard_$name"),
          Turn.Epoch,
          visibility = visibility
        )
        try {
          launchIn(
            engine,
            engine.entries,
            new Running,
            root,
            offered = Offered.Allowlisted(unclearedHello),
            guarded = Some(visibility.clearances)
          )
          val turn = say(engine, s"run it $name")
          val _ = engine.awaitTurn(turn)
          own(engine, turn).collect {
            case Entry(_, _, _, _, _, Payload.Result(Message.ToolResult(_, c, _), _), _, _) => c
          }.mkString
        } finally engine.close()
      }
      val internal = ran("internal", Some(Label.at(Level.Internal)))
      val confidential = ran("confidential", Some(Label.at(Level.Confidential)))
      // Unplaced, the checkout is not written to at all: the request is refused before any edge
      // opens it, so the guard is not reached.
      val unlabelled = ran("unlabelled", None)
      assert(
        internal.contains("judged that this command would"),
        !internal.contains("may not be shown it"),
        confidential.contains(
          "The check may not be shown it (service:stub is not cleared for what this " +
            "conversation has read, which is labelled [level: confidential]), so nothing was " +
            "sent to it"
        ),
        unlabelled.startsWith("Nothing was sent: this conversation may not write to fs:")
      )
    }
  }
}
