package grit.kit.deployment

import grit.core.host.RemoteRepository

/** Which of a clone's runs push their branches to a remote repository and offer pull requests
  * there. The remote's CI runs whatever a pushed branch holds.
  */
enum PullRequests extends caps.Pure {

  /** No run pushes. */
  case Off

  /** `grit work`'s runs alone push. */
  case FromWorkCommand(remote: RemoteRepository.Declared)

  /** Every run in the clone pushes: `grit work`'s, and each run serve starts (a turn's delegated
    * run, the commands edge's, a job's), with no approval first. The pull request is the
    * person's review. A run that has read outside text, such as a web page or a Slack message,
    * can still push. Programs a run executes from its copy can read the remote's token and the
    * deployment's environment file, so a deployment that turns this on should wrap every
    * allowlisted program that runs the copy's code (ADR 0055).
    */
  case FromEveryRun(remote: RemoteRepository.Declared)

  private[kit] def forWorkCommand: Option[RemoteRepository.Declared] = this match {
    case Off => None
    case FromWorkCommand(remote) => Some(remote)
    case FromEveryRun(remote) => Some(remote)
  }

  private[kit] def forServed: Option[RemoteRepository.Declared] = this match {
    case FromEveryRun(remote) => Some(remote)
    case Off | FromWorkCommand(_) => None
  }
}
