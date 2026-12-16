package grit.app.config

import grit.core.place.Repository
import grit.kit.environment.{ListedSetting, MachineClones}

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
    ListedSetting
      .csv(env, RemoteRepositoriesVar)
      .foldLeft[Either[String, Map[Repository, String]]](Right(Map.empty)) { (kept, item) =>
        kept.flatMap { named =>
          ListedSetting.named(item) match {
            case Some((name, full)) =>
              declared.find(_.name == name) match {
                case None =>
                  Left(
                    s"$RemoteRepositoriesVar names $name, which neither " +
                      s"${MachineClones.RepositoriesVar} nor ${MachineClones.OwnedVar} declares"
                  )
                case Some(r) if named.contains(r) =>
                  Left(s"$RemoteRepositoriesVar names ${r.name} twice")
                case Some(r) => Right(named.updated(r, full))
              }
            case None => Left(s"$RemoteRepositoriesVar: '$item' is not name=owner/repo")
          }
        }
      }
}
