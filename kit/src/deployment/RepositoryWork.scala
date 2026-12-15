package grit.kit.deployment

import grit.core.host.{Argv, SetUp, Shutdown}
import grit.core.place.{BranchPrefix, Repository}
import grit.tools.SourceTools

/** How runs work in `repository`, wherever its clone is ([[grit.kit.environment.HeldClone]]): in
  * working copies made of the clone ([[grit.host.git.WorkingCopies]]), worktrees of it, never a
  * second one. Each run's branch is cut from the clone's origin's default branch, fetched first,
  * never from the clone's HEAD, so the clone needs an origin. Declared for a repository a coding
  * subagent works in, it lets any turn believed at that type's `requires`, in a room that is not
  * a direct message's and whose classification the repository's label dominates, start a child
  * that runs there what the type's allowlist permits, as the user the deployment is served as.
  * `compile`: the command its coding turns' commits must pass, exiting 0 at the checkout's root,
  * permitted by the allowlist hosting it; `None`: only the tree is checked. `sources`: the tools
  * its runs read code with, named before a shell read of them answers; `None`: none.
  * `shutdown`: what stops a copy's builds' leftovers, run in the copy before grit removes or
  * gives it up and once a turn's `branch_state` has read it, only as a rule the allowlist
  * hosting it clears, as it runs a script the copy's runs may edit; `None`: nothing.
  * `pullRequests`: which of its runs push and offer pull requests ([[PullRequests]]). `setUp`:
  * what readies each copy made ([[grit.core.host.SetUp]]), only as a rule the allowlist of a
  * coding subagent working in the repository clears, as it runs files a run may have written;
  * `None`: nothing. `branchPrefix`: what its runs' branches sit under ([[BranchPrefix]]).
  * Changing it leaves branches under the earlier prefix for a person: no sweep reads them, and a
  * copy still checked out on one refuses its run until the age rule removes it.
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
