package grit.core.place

import grit.core.id.Slug

/** The word a repository's run branches sit under, `{prefix}/{work}`: a lowercase letter, then at
  * most 15 lowercase letters, digits or `-`. A sweep reads and deletes branches under it alone,
  * on the clone and on its origin, whoever made them: two repositories sharing a remote must not
  * share one. A clone holding a branch named exactly the prefix makes no run's branch: git
  * refuses `{prefix}/{work}` beside it, and the copy's open fails with git's words.
  */
opaque type BranchPrefix = String

object BranchPrefix {

  /** `s` as a branch prefix, or why not. */
  def of(s: String): Either[String, BranchPrefix] =
    Slug.check("a branch prefix", s, Some(16), leadingDigit = false)

  /** `grit`. */
  val Grit: BranchPrefix = "grit"

  def value(prefix: BranchPrefix): String = prefix

  /** `{prefix}/{work}`: the branch a run's copy works on. */
  def branch(prefix: BranchPrefix, work: WorkName): String = s"$prefix/${WorkName.value(work)}"

  /** `refs/heads/{prefix}/`: where its branches' refs sit, for git's ref listings. */
  def refs(prefix: BranchPrefix): String = s"refs/heads/$prefix/"

  /** The run a ref under [[refs]] names; `None` for any other ref. */
  def work(prefix: BranchPrefix, ref: String): Option[WorkName] =
    if (ref.startsWith(refs(prefix))) WorkName.of(ref.stripPrefix(refs(prefix))).toOption
    else None
}
