package grit.turn

import grit.core.id.{ConversationId, EntrySeq}
import grit.core.store.{Entry, EntryStore, Payload, StoreError, Tx}

/** The note a spawn-rooted conversation begins with: its first entry when that is a
  * [[Payload.Spawn]]. Read by [[Rounding]]'s cap, [[TurnSteps.pinModels]] and
  * [[TurnOffer.decide]] alike, so a run's cap, pins and tools come from one place.
  */
object SpawnNote {

  /** `entries`' spawn note: the entry at [[EntrySeq.First]] when it is one. */
  def of(entries: Vector[Entry]): Option[Payload.Spawn] =
    entries.collectFirst { case Entry(_, _, _, _, EntrySeq.First, note: Payload.Spawn, _, _) =>
      note
    }

  /** `conversation`'s note, as the transaction reads it: `None` when its first entry is anything
    * else, or the transaction reads none (hidden from its clearance, or purged with its period).
    */
  def read(entries: EntryStore, conversation: ConversationId)(using
      Tx^
  ): Either[StoreError, Option[Payload.Spawn]] =
    entries.at(conversation, Vector(EntrySeq.First)).map(of)
}
