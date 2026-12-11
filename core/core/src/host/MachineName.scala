package grit.core.host

import grit.core.id.Slug
import grit.core.place.{Directory, Namespace, Place}

/** The name of a machine, a computer or sandbox that holds files and runs commands: its
  * host's name unless configured otherwise (ADR 0062); a slug ([[Slug.check]],
  * a leading digit allowed) of at most [[MachineName.Longest]] characters.
  */
opaque type MachineName = String

object MachineName {

  /** `local`: the engine's machine where a deployment names none, as DBOS names its executor. */
  val Local: MachineName = "local"

  /** 32. */
  val Longest: Int = 32

  /** `s` as a machine's name, or why not. */
  def of(s: String): Either[String, MachineName] =
    Slug.check("a machine's name", s, Some(Longest), leadingDigit = true)

  /** `host`'s first DNS label, lower-cased, as a machine's name; or why not. */
  def ofHost(host: String): Either[String, MachineName] =
    of(host.takeWhile(_ != '.').toLowerCase(java.util.Locale.ROOT)).left.map(why =>
      s"the host $host: $why"
    )

  def value(m: MachineName): String = m

  /** `dir` on `machine`: `machine:<name>/<dir>`; one path on two machines is two places. */
  def place(machine: MachineName, dir: Directory): Place =
    Place.under(Namespace.Machine, Vector(machine, Directory.value(dir)))
}
