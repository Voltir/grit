package grit.app.config

import grit.core.identity.Domain
import grit.kit.environment.ListedSetting

/** The email domains the reference deployment claims as its own (ADR 0071), as a person sets
  * them: `GRIT_CLAIMED_DOMAINS`.
  */
object Claimed {

  val DomainsVar = "GRIT_CLAIMED_DOMAINS"

  /** The domains `GRIT_CLAIMED_DOMAINS` lists, comma-separated, each as [[Domain.of]] reads it;
    * none when it is unset or blank. Why not, naming the variable and the first domain refused.
    */
  def fromEnv(env: Map[String, String]): Either[String, Set[Domain]] =
    ListedSetting
      .csv(env, DomainsVar)
      .foldLeft[Either[String, Set[Domain]]](Right(Set.empty)) { (so, raw) =>
        so.flatMap(domains => Domain.of(raw).map(domains + _).left.map(why => s"$DomainsVar: $why"))
      }
}
