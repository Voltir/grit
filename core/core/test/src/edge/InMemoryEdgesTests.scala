package grit.core.edge

import grit.core.id.{ConversationId, TurnRef, TurnSeq}
import grit.core.message.Cost
import grit.core.place.{Directory, Namespace, Place, WorkName}
import grit.core.store.{Origin, Tx}
import grit.core.visibility.{Clearance, Visibility}
import grit.dbos.sql.TestTx

/** The edges contract, kept by the in-memory fake. */
object InMemoryEdgesTests extends EdgesContract {

  private val edges = new InMemoryEdges

  protected val requests: ToolRequests = edges
  protected val directory: EdgeDirectory = edges

  protected def transaction[A](body: (Tx^) ?=> A): A = body(using TestTx.fake)

  protected def transaction[A](clearance: Clearance, visibility: Visibility)(
      body: (Tx^) ?=> A
  ): A = body(using TestTx.fake(clearance, visibility))

  protected def conversation(name: String): ConversationId = ConversationId(name)

  protected def session(directory: Directory, name: String): ConversationId = {
    val id = ConversationId(s"tui-$name")
    edges.originates(id, Origin.Tui(directory, name))
    id
  }

  protected def spawned(parent: ConversationId, name: String): ConversationId = {
    val id = ConversationId(s"spawned-$name")
    edges.originates(
      id,
      Origin.Spawned(
        TurnRef(parent, TurnSeq.First),
        WorkName.of(name).getOrElse(throw new java.lang.AssertionError(name)),
        Place.under(Namespace.Task, Vector("spends"))
      )
    )
    id
  }

  protected def recorded(conversation: ConversationId, entry: String, usd: Option[String]): Unit =
    edges.records(
      conversation,
      usd.fold(Cost.AtLeast(BigDecimal(0)))(u => Cost.Exact(BigDecimal(u)))
    )

  protected def desk(places: Set[Place]): Desk^ = edges.desk(places)

  protected def kill(desk: Desk^): Unit = edges.kill(desk.registration.edge)
}
