package grit.kit.environment

import java.nio.file.Path

import grit.core.place.Repository
import grit.host.git.{OriginUrl, SshKey}

/** Where a repository's clone on this machine comes from. Runs work in worktrees of it under the
  * copies' root.
  */
enum CloneSource extends caps.Pure {

  /** A person's checkout, whose working tree, index and HEAD grit never changes. */
  case Existing(at: Path)

  /** A clone grit makes at `under/{repository}` from `origin` when none is there. `key`: a
    * private key needing no passphrase, the only identity its ssh offers, with no agent; `None`:
    * `origin` needs none.
    */
  case Owned(origin: OriginUrl, under: Path, key: Option[SshKey])
}

/** `repository`'s clone on this machine, and the directory, grit's alone, its runs' working copies
  * are made under.
  */
final case class HeldClone(repository: Repository, source: CloneSource, copies: Path)
    extends caps.Pure {

  /** The clone's directory on this machine. */
  def at: Path = source match {
    case CloneSource.Existing(at) => at
    case CloneSource.Owned(_, under, _) => under.resolve(repository.name)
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

  /** The clones `env` declares, their copies under [[copiesDefault]]: each `name=path`
    * [[RepositoriesVar]] lists an `Existing` clone at `path` as written; each `name=origin`
    * [[OwnedVar]] lists an `Owned` clone of `origin` under [[clonesDefault]], with the key
    * [[KeyVar]] names when set; none when both are unset. It checks no file. Why not, naming the
    * variable: an item that is not `name=path` or `name=origin`, a name that is no repository's
    * or held twice, a path, origin or key malformed, or, with a clone declared, no directory to
    * put copies or owned clones in.
    */
  def read(env: Map[String, String]): Either[String, MachineClones] = {
    val existing = items(env, RepositoriesVar)
    val owned = items(env, OwnedVar)
    for {
      key <- set(env, KeyVar).fold(Right(None))(k =>
        path(KeyVar, k).flatMap(SshKey.of).left.map(why => s"$KeyVar: $why").map(Some(_))
      )
      held <-
        if (existing.isEmpty && owned.isEmpty) Right(Vector.empty)
        else
          for {
            copies <- copiesDefault(env)
            atPaths <- declared(RepositoriesVar, "path", existing)((repository, written) =>
              path(RepositoriesVar, written)
                .map(at => HeldClone(repository, CloneSource.Existing(at), copies))
            )
            under <- if (owned.isEmpty) Right(copies) else clonesDefault(env)
            ofOrigins <- declared(OwnedVar, "origin", owned)((repository, written) =>
              OriginUrl
                .of(written)
                .left
                .map(why => s"$OwnedVar: $why")
                .map(origin => HeldClone(repository, CloneSource.Owned(origin, under, key), copies))
            )
          } yield atPaths ++ ofOrigins
      clones <- of(held).left.map { why =>
        val named = Vector(RepositoriesVar -> existing, OwnedVar -> owned).collect {
          case (variable, declared) if declared.nonEmpty => variable
        }
        s"${named.mkString(", ")}: $why"
      }
    } yield clones
  }

  /** `variable`'s comma-separated items, trimmed, none empty. */
  private def items(env: Map[String, String], variable: String): Vector[String] =
    env.get(variable).fold(Vector.empty)(_.split(',').toVector.map(_.trim).filter(_.nonEmpty))

  /** Each `name={value}` item of `variable` made a clone by `made`. */
  private def declared(variable: String, value: String, items: Vector[String])(
      made: (Repository, String) -> Either[String, HeldClone]
  ): Either[String, Vector[HeldClone]] =
    items.foldLeft[Either[String, Vector[HeldClone]]](Right(Vector.empty)) { (kept, item) =>
      kept.flatMap { done =>
        item.split('=') match {
          case Array(name, written) if name.trim.nonEmpty && written.trim.nonEmpty =>
            Repository
              .of(name.trim)
              .left
              .map(why => s"$variable: $why")
              .flatMap(made(_, written.trim))
              .map(done :+ _)
          case _ => Left(s"$variable: '$item' is not name=$value")
        }
      }
    }

  /** `variable`'s value, trimmed, an empty one as unset. */
  private def set(env: Map[String, String], variable: String): Option[String] =
    env.get(variable).map(_.trim).filter(_.nonEmpty)

  private def path(variable: String, written: String): Either[String, Path] =
    scala.util.Try(Path.of(written)).toOption.toRight(s"$variable: '$written' is not a path")

  /** Under `variable`, else `grit/{leaf}` under `XDG_DATA_HOME`, else under `.local/share` in
    * `HOME`.
    */
  private def dataDirectory(
      env: Map[String, String],
      variable: String,
      leaf: String,
      what: String
  ): Either[String, Path] =
    set(env, variable)
      .map(path(variable, _))
      .orElse(
        set(env, "XDG_DATA_HOME")
          .map(path("XDG_DATA_HOME", _))
          .orElse(set(env, "HOME").map(path("HOME", _).map(_.resolve(".local").resolve("share"))))
          .map(_.map(_.resolve("grit").resolve(leaf)))
      )
      .getOrElse(Left(s"$what need a directory: set $variable, XDG_DATA_HOME or HOME"))

  /** Where this machine's owned clones are made: [[ClonesVar]], else `grit/clones` under
    * `XDG_DATA_HOME`, else under `.local/share` in `HOME`, an empty variable as unset. Why not,
    * naming the variables: none is set, or the first set is not a path.
    */
  def clonesDefault(env: Map[String, String]): Either[String, Path] =
    dataDirectory(env, ClonesVar, "clones", "owned clones")

  /** Where this machine's working copies are made: [[CopiesVar]], else `grit/copies` under
    * `XDG_DATA_HOME`, else under `.local/share` in `HOME`, an empty variable as unset. Why not,
    * naming the variables: none is set, or the first set is not a path.
    */
  def copiesDefault(env: Map[String, String]): Either[String, Path] =
    dataDirectory(env, CopiesVar, "copies", "working copies")

  /** The variable declaring this machine's clones: `name=path` each, comma-separated. */
  val RepositoriesVar = "GRIT_REPOSITORIES"

  /** The variable naming the directory working copies are made under. */
  val CopiesVar = "GRIT_COPIES"

  /** The variable declaring this machine's owned clones: `name=origin` each, comma-separated. */
  val OwnedVar = "GRIT_OWNED"

  /** The variable naming the directory owned clones are made under. */
  val ClonesVar = "GRIT_CLONES"

  /** The variable naming the ssh key every owned clone fetches with. */
  val KeyVar = "GRIT_SSH_KEY"
}
