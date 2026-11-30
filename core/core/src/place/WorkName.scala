package grit.core.place

import grit.core.id.{Sha256, Slug}
import grit.std.either.Proven

/** One run of work's name: a lowercase letter, then at most 39 lowercase letters, digits or `-`.
  * A place segment, a directory's name and a git ref.
  */
opaque type WorkName = String

object WorkName {

  /** `s` as a run of work's name, or why not. */
  def of(s: String): Either[String, WorkName] =
    Slug.check("a run of work's name", s, Some(40), leadingDigit = false)

  def value(work: WorkName): String = work

  /** `grit/{work}`: the branch a run's copy works on. */
  def branch(work: WorkName): String = s"grit/$work"

  /** The run `text` is when none is named: `w` and the first 11 hex digits of its UTF-8
    * SHA-256, so the same text is the same run.
    */
  def named(text: String): WorkName =
    // `w` then 11 lowercase hex digits: a lowercase letter, then 11 of the rule's characters.
    Proven.right(of("w" + Sha256.text(text).hex.take(11)))
}
