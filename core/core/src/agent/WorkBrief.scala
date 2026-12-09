package grit.core.agent

import grit.core.host.Argv
import grit.core.id.AgentType
import grit.core.place.WorkName

/** A run of work asked for by name: of the coding type `agent`, in the repository that type
  * works in, on `brief`, held to its acceptance check `check` when given.
  */
final case class WorkBrief(agent: AgentType, name: WorkName, brief: String, check: Option[Argv])
    extends caps.Pure
