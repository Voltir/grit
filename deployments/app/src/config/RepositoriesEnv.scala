package grit.app.config

import grit.core.place.Repository
import grit.kit.environment.MachineClones

/** Where the environment declares that runs of `grit work --in` push and offer their branches. */
object RepositoriesEnv {

  /** The variable declaring where declared repositories' runs are pushed and offered:
    * `name=owner/repo` each, comma-separated, `name` one [[MachineClones.read]] declares a clone of and
    * `owner/repo` a GitHub repository. A repository it does not name offers nothing.
    */
  val RemoteRepositoriesVar = "GRIT_REMOTE_REPOSITORIES"

  /** The variable whose token pushes a run's branch and opens its pull request. */
  val RemoteTokenVar = "GRIT_REMOTE_REPOSITORY_TOKEN"

  /** The GitHub repository, `owner/repo` as written, that `env` declares for each repository
    * `declared` names ([[RemoteRepositoriesVar]]); none when unset. Why not, naming the
    * variable: an item that is not `name=owner/repo`, a name `declared` lacks, or a name
    * declared twice.
    */
  def remotes(
      env: Map[String, String],
      declared: Vector[Repository]
  ): Either[String, Map[Repository, String]] =
    Listed
      .csv(env, RemoteRepositoriesVar)
      .foldLeft[Either[String, Map[Repository, String]]](Right(Map.empty)) { (kept, item) =>
        kept.flatMap { named =>
          item.split('=') match {
            case Array(name, full) if name.trim.nonEmpty && full.trim.nonEmpty =>
              declared.find(_.name == name.trim) match {
                case None =>
                  Left(
                    s"$RemoteRepositoriesVar names ${name.trim}, which neither " +
                      s"${MachineClones.RepositoriesVar} nor ${MachineClones.OwnedVar} declares"
                  )
                case Some(r) if named.contains(r) =>
                  Left(s"$RemoteRepositoriesVar names ${r.name} twice")
                case Some(r) => Right(named.updated(r, full.trim))
              }
            case _ => Left(s"$RemoteRepositoriesVar: '$item' is not name=owner/repo")
          }
        }
      }
}
