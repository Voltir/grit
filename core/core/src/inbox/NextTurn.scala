package grit.core.inbox

import grit.core.id.TurnRef

/** What [[SpawnInbox.sentBack]] did. */
enum NextTurn extends caps.Pure {

  /** Recorded and started `turn`, or found it already recorded for the same findings. */
  case Started(turn: TurnRef)

  /** The run's newest turn has not ended. */
  case Running

  /** The run has had `most` turns. */
  case Spent(most: Int)
}
