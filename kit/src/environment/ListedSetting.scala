package grit.kit.environment

/** A setting written as a comma-separated list. */
object ListedSetting {

  /** The items `variable` lists in `env`, each trimmed, blank ones dropped; none when unset. */
  def csv(env: Map[String, String], variable: String): Vector[String] =
    env.get(variable).fold(Vector.empty)(_.split(',').toVector.map(_.trim).filter(_.nonEmpty))

  /** `item` as `name=value`, each side trimmed; `None` unless it holds one `=` with something on
    * either side.
    */
  def named(item: String): Option[(String, String)] =
    item.split('=') match {
      case Array(name, value) if name.trim.nonEmpty && value.trim.nonEmpty =>
        Some((name.trim, value.trim))
      case _ => None
    }
}
