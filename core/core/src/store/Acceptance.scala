package grit.core.store

import grit.core.message.Cut

/** What a run's acceptance check came to, run in its copy as any of its commands is. */
enum Acceptance extends caps.Pure {
  case Passed
  case Failed(failed: WentOn.CheckFailed)

  /** Not run: its type's allowlist does not permit it, its machine guard refused it, or it
    * could not start, as `why` says.
    */
  case Unrun(why: String)
}

object Acceptance {

  /** 300: the most characters [[unrun]] keeps of why a check did not run, at most 1 KB of
    * UTF-8 with its `…`.
    */
  val WhyChars: Int = 300

  /** Not run, for `why` cut to [[WhyChars]] at a word's edge ([[Cut.head]]). */
  def unrun(why: String): Acceptance = Unrun(Cut.head(why, WhyChars))
}
