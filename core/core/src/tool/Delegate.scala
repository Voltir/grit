package grit.core.tool

import grit.core.id.AgentType
import grit.core.place.WorkName
import grit.core.store.WentOn

/** What a `delegate` call asks: a run of `agent` started on `task`, or `findings` sent back to
  * the run `run`, one this conversation started.
  */
enum Delegate extends caps.Pure {

  /** A run of `agent` briefed `task`. */
  case Start(agent: AgentType, task: String)

  /** `findings` sent back to the run `run` as its next turn. */
  case SendBack(run: WorkName, findings: WentOn.Findings)
}
