package grit.core.inbox

import grit.core.host.Argv
import grit.core.id.{AgentType, ConversationId, TurnRef}
import grit.core.identity.Account
import grit.core.message.{Cost, SpendCap}
import grit.core.place.WorkName
import grit.core.store.{Origin, StoreError, Tx, WentOn}
import grit.core.visibility.{Classification, Integrity, Label}

/** A [[SpawnInbox]] forwarding every member to `to`, for a test double that changes one or two
  * of them.
  */
class ForwardingSpawnInbox(to: SpawnInbox^) extends SpawnInbox {
  def spawned(
      origin: Origin.Spawned,
      agent: AgentType,
      brief: String,
      spendCap: SpendCap,
      believed: Integrity,
      classification: Label
  ): Either[InboxError, TurnRef] =
    to.spawned(origin, agent, brief, spendCap, believed, classification)

  def spawned(
      origin: Origin.Work,
      by: Account,
      agent: AgentType,
      brief: String,
      check: Option[Argv],
      spendCap: SpendCap,
      believed: Integrity,
      classification: Classification
  ): Either[InboxError, TurnRef] =
    to.spawned(origin, by, agent, brief, check, spendCap, believed, classification)

  def sentBack(
      run: TurnRef,
      findings: WentOn.Findings,
      by: Account,
      believed: Integrity,
      classification: Label,
      waiter: Option[TurnRef]
  ): Either[InboxError, NextTurn] =
    to.sentBack(run, findings, by, believed, classification, waiter)

  def child(
      conversation: ConversationId,
      name: WorkName
  ): Either[InboxError, Option[SpawnInbox.Child]] = to.child(conversation, name)

  def ended(child: TurnRef): Either[InboxError, Option[TurnEnding]] = to.ended(child)

  def reply(child: TurnRef)(using Tx^): Either[StoreError, SpawnReply] = to.reply(child)

  def spent(turn: TurnRef)(using Tx^): Either[StoreError, Cost] = to.spent(turn)

  def granted(parent: TurnRef)(using Tx^): Either[StoreError, Vector[SpendCap]] =
    to.granted(parent)

  def returned(child: TurnRef, ending: TurnEnding): Either[InboxError, Unit] =
    to.returned(child, ending)
}
