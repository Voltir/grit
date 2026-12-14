package grit.core.host

import java.net.URI

/** One run's branch, kept in the clone its working copy was made from. */
trait Branch extends caps.SharedCapability {

  /** The branch pushed to its declared repository, never forced, when its pull request is open
    * or none was opened, opening one with `title` and `body` when none is open. Offered again,
    * it pushes what was committed since and gives the same address. A push the repository
    * refuses (one that is not a fast-forward) opens nothing.
    */
  def offer(title: String, body: String): Either[HostError, Branch.OfferAnswer]

  /** How the branch stands in its declared repository. */
  def stands: Either[HostError, Branch.Stands]
}

object Branch {

  /** What offering a run's branch came to. */
  enum OfferAnswer derives CanEqual {

    /** Pushed; its pull request open at `at`. */
    case Open(at: URI)

    /** Nothing pushed: its pull request at `at` was merged; grit opens no other. */
    case Merged(at: URI)

    /** Nothing pushed: its pull request at `at` was closed unmerged; grit opens no other. */
    case Closed(at: URI)

    /** Nothing pushed or opened: the branch holds nothing origin's default branch lacks. */
    case NothingAhead
  }

  /** How a run's branch stands. */
  enum Stands derives CanEqual {

    /** The repository lacks the branch's last commit, and no pull request from it was merged
      * or closed.
      */
    case Unpushed

    /** Pushed as it stands, with no pull request opened. */
    case Pushed

    /** Pushed as it stands, its pull request open at `at`. */
    case Open(at: URI)

    /** Its pull request was merged, at `at`, whatever was committed since. */
    case Merged(at: URI)

    /** Its pull request was closed unmerged, at `at`, whatever was committed since. */
    case Closed(at: URI)
  }
}
