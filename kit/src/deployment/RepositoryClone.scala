package grit.kit.deployment

import java.nio.file.Path

import grit.core.host.{Argv, Shutdown}
import grit.core.place.Repository
import grit.tools.SourceTools

/** A repository's clone on this machine, at `at`, and the directory its working copies are made
  * under, `copies` ([[grit.host.git.WorkingCopies]]): worktrees of the clone, never a second one.
  * `copies/{name}` is grit's alone: a sweep deletes every directory there that holds no lock. Each
  * run's branch is cut from the clone's origin's default branch, fetched first, never from the
  * clone's HEAD, so the clone needs an origin. Declared for a repository a coding subagent works
  * in, it lets any turn believed at that type's `requires`, in a room that is not a direct
  * message's and whose classification the repository's label dominates, start a child that runs
  * there what the type's allowlist permits, as the user the deployment is served as. `compile`:
  * the command this repository's coding turns' commits must pass, exiting 0 at the checkout's
  * root; permitted by the allowlist hosting it. `None`: only the tree is checked. `sources`: the
  * tools its runs read its code with, named before a shell read of those sources answers; `None`:
  * none named. `shutdown`: the command that stops what a copy's builds leave running, run in the
  * copy before grit removes or gives it up and once a turn's `branch_state` has read it; a
  * deployment declares it only as a rule the allowlist hosting it clears, as it runs a script the
  * copy's runs may edit. `None`: nothing is run.
  */
final case class RepositoryClone(
    repository: Repository,
    at: Path,
    copies: Path,
    compile: Option[Argv],
    sources: Option[SourceTools] = None,
    shutdown: Option[Shutdown] = None
) extends caps.Pure
