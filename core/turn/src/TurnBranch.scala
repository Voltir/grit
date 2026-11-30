package grit.turn

import grit.act.phase.{Calling, WaitSteps, Waiting}
import grit.core.durable.{Flow, Step, StepName}
import grit.core.edge.{BranchRequest, Permit, ToolRequest}
import grit.core.store.Tx
import grit.core.tool.Retry
import grit.core.visibility.Subject

import TurnSteps.{Ended, Env}

/** grit's own call for a coding run's branch as a turn of it ends ([[BranchRequest]]), which the
  * run's starter reads with its reply: made by every turn whose offer was rooted on a spawn note
  * once its steps to `append` are done, answered, failed or over its cap alike, and before it
  * rings whoever waits on it. `branch:send` reads the note's type and check, and sends the call
  * to the edge serving the type's repository, for the turn's asker; nothing when the type codes
  * nowhere, is no longer declared, or no edge serves it. The call is then waited for as a
  * hosted call is ([[Calling.await]], `branch:expire`, `branch:abandon`), its answer left on
  * the request for its readers. A turn whose offer is rooted otherwise takes no step here, and
  * one that recorded a step past this point before the call was made takes none either
  * (ADR 0004: the patch [[Patch]]).
  */
private[turn] object TurnBranch {

  /** The patch the call's steps are taken under. */
  val Patch: String = "branch-state"

  /** The names of its steps. */
  object Names {
    val send: StepName[Any] = StepName("branch:send")
    val expire: StepName[Any] = StepName("branch:expire")
    val abandon: StepName[Any] = StepName("branch:abandon")
  }

  /** `e` once its branch call, when it makes one, is answered or given up on. */
  def flow: Flow[Env, Ended, Nothing, Ended] =
    Flow.branch((e: Ended) =>
      e.at.offer.root match {
        case TurnOffer.Root.Spawned(_) => Right(e)
        case _ => Left(e)
      }
    )(Flow.pass[Ended], Flow.patch(Patch)(Flow.pass[Ended], called))

  private def called: Flow[Env, Ended, Nothing, Ended] = {
    import TurnJournal.given
    val send = Step.transact[Env, Ended, Either[TurnFailure, Boolean]](
      Names.send,
      e => Subject.Turn(e.turn)
    )(r => e => sent(r, e))
    val waited = Calling
      .await[Ended, TurnFailure](
        WaitSteps(Names.expire, Names.abandon),
        e =>
          Waiting(
            BranchRequest.slot(e.turn),
            e.at.offer.workspace,
            Subject.Turn(e.turn),
            e.at.routed.bound
          )
      )
      .over[Env](r => r.env.hosting.requests)
    Flow
      .step(send)
      .keeping
      .andThen(
        Flow.branch((at: (Ended, Either[TurnFailure, Boolean])) =>
          if (at._2 == Right(true)) Right(at._1) else Left(at._1)
        )(Flow.pass[Ended], waited.keeping.map(_._1))
      )
  }

  /** `e`'s call sent to the edge serving its type's repository, for its asker, at what its
    * route sends at: true. False, sending nothing, for a conversation with no spawn note, a type
    * not declared or coding nowhere, no asker, or no edge serving the repository.
    */
  private def sent(r: Env^, e: Ended)(using Tx^): Either[TurnFailure, Boolean] = {
    val hosting = r.env.hosting
    SpawnNote
      .read(r.env.records.entries, e.turn.conversationId)
      .left
      .map(TurnFailure.ofStore)
      .flatMap {
        case None => Right(false)
        case Some(note) =>
          r.spawnedAs(note).toOption.flatMap(_.workspace) match {
            case None => Right(false)
            case Some(place) =>
              Calling
                .asker(e.turn, hosting.askers)
                .flatMap(
                  _.fold(Right(false)) { asker =>
                    val q = ToolRequest(
                      BranchRequest.slot(e.turn),
                      ToolRequest.Protocol,
                      e.turn.conversationId,
                      place,
                      asker,
                      BranchRequest.Tool,
                      Permit.Free,
                      Retry.Rerun,
                      BranchRequest.arguments(note.check),
                      Set.empty,
                      None,
                      e.at.routed.at
                    )
                    Calling.dispatch(hosting.requests, hosting.edges, place, Vector(q))
                  }
                )
                .left
                .map(TurnFailure.ofStore)
          }
      }
  }
}
