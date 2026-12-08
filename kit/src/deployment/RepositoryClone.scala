package grit.kit.deployment

import java.nio.file.Path

import grit.core.host.{Argv, RemoteRepository, SetUp, Shutdown}
import grit.core.place.{BranchPrefix, Repository}
import grit.tools.SourceTools

/** A repository's clone on this machine, at `at`, and the directory its working copies are made
  * under, `copies` ([[grit.host.git.WorkingCopies]]): worktrees of the clone, never a second one.
  * `copies/{name}` is grit's alone: a sweep deletes every directory there that holds no lock. Each
  * run's branch is cut from the clone's origin's default branch, fetched first, never from the
  * clone's HEAD, so the clone needs an origin. Declared for a repository a coding subagent works
  * in, it lets any turn believed at that type's `requires`, in a room that is not a direct
  * message's and whose classification the repository's label dominates, start a child that runs
  * there what the type's allowlist permits, as the user the deployment is served as. `compile`:
  * the command its coding turns' commits must pass, exiting 0 at the checkout's root, permitted by
  * the allowlist hosting it; `None`: only the tree is checked. `sources`: the tools its runs read
  * code with, named before a shell read of them answers; `None`: none. `shutdown`: what stops a
  * copy's builds' leftovers, run in the copy before grit removes or gives it up and once a turn's
  * `branch_state` has read it, only as a rule the allowlist hosting it clears, as it runs a script
  * the copy's runs may edit; `None`: nothing. `remote`: where `work --in`'s runs push their
  * branches and offer their pull requests; `None`: they push nothing. A served deployment's coding
  * children push nothing either way. `setUp`: what readies each copy made
  * ([[grit.core.host.SetUp]]), only as a rule the allowlist of a coding subagent working in the
  * repository clears, as it runs files a run may have written; `None`: nothing. `branchPrefix`:
  * what its runs' branches sit under ([[BranchPrefix]]). Changing it leaves branches under the
  * earlier prefix for a person: no sweep reads them, and a copy still checked out on one refuses
  * its run until the age rule removes it.
  */
final case class RepositoryClone(
    repository: Repository,
    at: Path,
    copies: Path,
    compile: Option[Argv],
    sources: Option[SourceTools] = None,
    shutdown: Option[Shutdown] = None,
    remote: Option[RemoteRepository.Declared] = None,
    setUp: Option[SetUp] = None,
    branchPrefix: BranchPrefix = BranchPrefix.Grit
) extends caps.Pure
