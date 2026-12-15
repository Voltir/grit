package grit.kit.environment

import java.nio.file.Path

import grit.core.place.Repository

/** Where a repository's clone on this machine comes from. `Existing`: a person's checkout, whose
  * working tree, index and HEAD grit never changes; runs work in worktrees of it under the
  * copies' root.
  */
enum CloneSource extends caps.Pure {
  case Existing(at: Path)
}

/** `repository`'s clone on this machine, and the directory, grit's alone, its runs' working copies
  * are made under.
  */
final case class HeldClone(repository: Repository, source: CloneSource, copies: Path)
    extends caps.Pure {

  /** The clone's directory on this machine. */
  def at: Path = source match {
    case CloneSource.Existing(at) => at
  }
}

/** The clones this machine holds, one to a repository at most. */
final class MachineClones private (val held: Vector[HeldClone]) extends caps.Pure {

  /** `repository`'s clone here; `None` when this machine holds none of it. */
  def of(repository: Repository): Option[HeldClone] = held.find(_.repository == repository)
}

object MachineClones {

  /** Why not: a repository held twice. */
  def of(held: Vector[HeldClone]): Either[String, MachineClones] =
    held
      .map(_.repository)
      .diff(held.map(_.repository).distinct)
      .headOption
      .map(r => s"${r.name} is held twice")
      .toLeft(new MachineClones(held))

  val Empty: MachineClones = new MachineClones(Vector.empty)

  /** The clones `env` declares: each `name=path` [[RepositoriesVar]] lists an `Existing` clone at
    * `path` as written, its copies under [[copiesDefault]]; none when it is unset. It checks no
    * directory. Why not, naming the variable: an item that is not `name=path`, a name that is no
    * repository's or held twice, or, with a clone declared, no copies' directory.
    */
  def read(env: Map[String, String]): Either[String, MachineClones] = {
    val items =
      env
        .get(RepositoriesVar)
        .fold(Vector.empty)(_.split(',').toVector.map(_.trim).filter(_.nonEmpty))
    if (items.isEmpty) Right(Empty)
    else
      for {
        copies <- copiesDefault(env)
        held <- items.foldLeft[Either[String, Vector[HeldClone]]](Right(Vector.empty)) {
          (kept, item) =>
            kept.flatMap { made =>
              item.split('=') match {
                case Array(name, path) if name.trim.nonEmpty && path.trim.nonEmpty =>
                  for {
                    repository <- Repository
                      .of(name.trim)
                      .left
                      .map(why => s"$RepositoriesVar: $why")
                    at <- scala.util
                      .Try(Path.of(path.trim))
                      .toEither
                      .left
                      .map(_ => s"$RepositoriesVar: '${path.trim}' is not a path")
                  } yield made :+ HeldClone(repository, CloneSource.Existing(at), copies)
                case _ => Left(s"$RepositoriesVar: '$item' is not name=path")
              }
            }
        }
        clones <- of(held).left.map(why => s"$RepositoriesVar: $why")
      } yield clones
  }

  /** Where this machine's working copies are made: [[CopiesVar]], else `grit/copies` under
    * `XDG_DATA_HOME`, else under `.local/share` in `HOME`, an empty variable as unset. Why not,
    * naming the variables: none is set, or the first set is not a path.
    */
  def copiesDefault(env: Map[String, String]): Either[String, Path] = {
    def path(variable: String): Option[Either[String, Path]] =
      env
        .get(variable)
        .map(_.trim)
        .filter(_.nonEmpty)
        .map(v => scala.util.Try(Path.of(v)).toOption.toRight(s"$variable: '$v' is not a path"))
    path(CopiesVar)
      .orElse(
        path("XDG_DATA_HOME")
          .orElse(path("HOME").map(_.map(_.resolve(".local").resolve("share"))))
          .map(_.map(_.resolve("grit").resolve("copies")))
      )
      .getOrElse(Left(s"working copies need a directory: set $CopiesVar, XDG_DATA_HOME or HOME"))
  }

  /** The variable declaring this machine's clones: `name=path` each, comma-separated. */
  val RepositoriesVar = "GRIT_REPOSITORIES"

  /** The variable naming the directory working copies are made under. */
  val CopiesVar = "GRIT_COPIES"
}
