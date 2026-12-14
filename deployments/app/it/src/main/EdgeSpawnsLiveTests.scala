package grit.app.main

import scala.concurrent.duration.DurationInt

import grit.act.phase.Spawning
import grit.core.agent.{Subagent, SubagentFixtures, Subagents, WorkBrief}
import grit.core.identity.TestAccounts
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.place.WorkName
import grit.core.provider.{Delta, ModelRequest, Provider, ProviderError}
import grit.core.tool.Outcome
import grit.core.visibility.{Integrity, Subject}
import grit.dbos.engine.LiveEngine
import grit.dbos.sql.TestPostgres
import grit.models.StubModels
import grit.turn.{Spawnable, Turn}

import utest.*

/** A run of work an edge starts ([[grit.core.edge.EdgeSpawns]]), run by the real turn against
  * Postgres and DBOS: its status reads its reply once it ends, and its ending leaves nothing for
  * an edge to deliver.
  */
object EdgeSpawnsLiveTests extends TestSuite {
  import LiveTurn.*

  private def right[A](e: Either[Any, A]): A = e.fold(x => sys.error(x.toString), identity)

  private val ana = TestAccounts.account("task:ana-edge-spawns-live")

  /** A coder in the repository `scratch`, its calls going to the turn's provider. */
  private val coder: Subagent = right(
    Subagent.of(
      SubagentFixtures.coder,
      SubagentFixtures.persona,
      StubModels.Catalog.policy.turn,
      SubagentFixtures.coding,
      SubagentFixtures.spendCap,
      Integrity.WritesOut
    )
  )

  private val coders: Subagents = right(Subagents.of(Vector(coder)))

  /** Replies at once, whatever it is asked. */
  private final class Replying extends Provider {
    def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] =
      Right(
        Message.Assistant(
          Vector(AssistantBlock.Text("Fixed.")),
          StopReason.EndTurn,
          Usage(Tokens(10), Tokens(2), Tokens.Zero, None),
          "m"
        )
      )

    override def stream(
        request: ModelRequest,
        onDelta: Delta => Unit
    ): Either[ProviderError, Message.Assistant] = complete(request)
  }

  val tests = Tests {
    test(
      "a run an edge starts replies through its status once it ends, leaving no delivery pending"
    ) {
      val engine = LiveEngine.open(TestPostgres.freshDatabase("edge_spawns"), Turn.Epoch)
      try {
        launchIn(
          engine,
          engine.entries,
          new Replying,
          java.nio.file.Path.of("").toAbsolutePath,
          subagents = Spawnable.of(coders, (_, _) => Vector.empty, Set(SubagentFixtures.scratch))
        )
        val spawns = engine.spawns(coders, Set(SubagentFixtures.scratch), Spawning.delegated)
        val run =
          right(
            spawns.start(
              ana,
              Integrity.Member,
              WorkBrief(SubagentFixtures.coder, WorkName.named("Fix it."), "Fix it.", None)
            )
          )
        val stood = spawns.status(ana, run, 1.minute)
        val pending = right(engine.db.read(Subject.Public)(engine.deliveries.pending()))
        // The stub prices nothing, so the reply says no spend.
        (
          stood.getClass.getSimpleName,
          grit.core.act.Delegated.said(SubagentFixtures.coder, stood) match {
            case Outcome.Done(text, _, _, _, _) => text
            case other => other.toString
          },
          pending
        ) ==> (
          "Replied",
          "The coder run replied:\n<reply>\nFixed.\n</reply>",
          Vector.empty
        )
      } finally engine.close()
    }
  }
}
