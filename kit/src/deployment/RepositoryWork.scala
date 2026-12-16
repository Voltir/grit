package grit.kit.deployment

import grit.core.host.{Argv, SetUp, Shutdown}
import grit.core.place.{BranchPrefix, Repository}
import grit.tools.SourceTools

/** How runs work in `repository`, wherever its clone is ([[grit.kit.environment.HeldClone]]), in
  * working copies of the clone ([[grit.host.git.WorkingCopies]]), never a second clone. Each run's
  * branch is cut from the clone's origin's default branch, fetched first, never from its HEAD, so
  * the clone needs an origin. Declared for a repository a coding subagent works in, it lets a turn
  * believed at that type's `requires`, in a room that is not a direct message's and whose
  * classification the repository's label dominates, start a child that runs there what the type's
  * allowlist permits.
  *
  * `compile`: the command coding turns' commits must pass, exiting 0 at the checkout's root; `None`:
  * only the tree is checked. `sources`: the tools its runs read code with; `None`: none. `shutdown`:
  * what stops a copy's builds, run before grit removes or gives up the copy, only as a rule the
  * allowlist hosting it clears; `None`: nothing. `pullRequests`: which of its runs push and offer
  * pull requests ([[PullRequests]]). `setUp`: what readies each copy made ([[grit.core.host.SetUp]]),
  * only as a rule the allowlist clears; `None`: nothing. `branchPrefix`: what its runs' branches sit
  * under ([[BranchPrefix]]). Changing it leaves branches under the earlier prefix for a person: no
  * sweep reads them, and a copy still checked out on one refuses its run until the age rule removes it.
  */
final case class RepositoryWork(
    repository: Repository,
    compile: Option[Argv],
    sources: Option[SourceTools] = None,
    shutdown: Option[Shutdown] = None,
    pullRequests: PullRequests = PullRequests.Off,
    setUp: Option[SetUp] = None,
    branchPrefix: BranchPrefix = BranchPrefix.Grit
) extends caps.Pure
