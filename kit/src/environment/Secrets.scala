package grit.kit.environment

import java.nio.file.Path

import grit.core.host.MachineName
import grit.core.secret.Secret
import grit.dbos.sql.DbConfig
import grit.kit.deployment.{Deployment, Placer}
import grit.models.{JevConfig, Keys}

/** Why [[Secrets.of]] refused; each names the variable, never its value. */
enum SecretsRefusal {

  /** The database's variables name no usable database. */
  case Database(invalid: DbConfig.Invalid)

  /** A model's key is set but blank, or Jev's is not read for [[Placer.Jev]]. */
  case Key(refusal: Secret.Refusal)

  /** The file area's directory is named, but not as an absolute path: `why`. */
  case FilesDir(why: String)

  /** The machine's admissions directory is named, but not as an absolute path: `why`. */
  case AdmissionsDir(why: String)

  /** The host's name is no machine's name, and `GRIT_MACHINE` is unset: set it. */
  case HostUnnamed(why: String)

  /** `GRIT_MACHINE` is set, but not to a machine's name: `why`. */
  case MachineMalformed(why: String)

  /** `GRIT_REPOSITORIES` or `GRIT_COPIES` is malformed ([[MachineClones.read]]): `why`. */
  case ClonesMalformed(why: String)

  /** A model key is set, and the deployment's policy assigns a pair whose gateway's key is
    * not.
    */
  case Unkeyed(unkeyed: Keys.Unkeyed)

  def message: String = this match {
    case Database(invalid) => invalid.message
    case Key(refusal) => refusal.message
    case FilesDir(why) => why
    case AdmissionsDir(why) => why
    case HostUnnamed(why) =>
      s"this host's name is no machine's name ($why): set ${Secrets.MachineVar}"
    case MachineMalformed(why) => s"${Secrets.MachineVar}: $why"
    case ClonesMalformed(why) => why
    case Unkeyed(unkeyed) => unkeyed.message
  }
}

/** What the process environment supplies the kit: the database (`GRIT_DATABASE_*`),
  * the model gateways' keys ([[Keys.of]]; `None`: the stub model, so no key, no spend), every
  * pair the deployment's policy assigns reached by one of them, Jev's settings (`None`
  * unless the deployment places messages with Jev), and the directory the file area keeps its
  * bytes in (`GRIT_FILES_DIR`; `None`: one of the machine's temporary directory, by the
  * database, [[grit.kit.run.Launch.area]]), and the directory this machine keeps its admissions in
  * (`GRIT_ADMISSIONS`, else `$XDG_STATE_HOME/grit/admissions`, else
  * `$HOME/.local/state/grit/admissions`; `None` when none of them is set), and the machine
  * this process runs on: `GRIT_MACHINE`, else its host's name, and the clones it holds.
  */
final case class Secrets private (
    database: DbConfig,
    keys: Option[Keys],
    jev: Option[JevConfig],
    files: Option[Path],
    admissions: Option[Path],
    machine: MachineName,
    clones: MachineClones
)

object Secrets {

  /** `env`'s secrets for `deployment`: the first variable missing or malformed that it needs
    * refuses it, as does, when a model key is set, the first pair its policy assigns whose
    * gateway's key is not ([[Keys.missing]]), with no `GRIT_MACHINE`, a `host` that names no
    * machine ([[SecretsRefusal.HostUnnamed]]), and clones declared unparsably
    * ([[SecretsRefusal.ClonesMalformed]]); no clone's directory is checked. `host` is the name this machine's host gives
    * itself, or why it cannot be read ([[grit.host.machine.LocalMachine.hostName]]).
    */
  def of(
      env: Map[String, String],
      deployment: Deployment,
      host: Either[String, String]
  ): Either[SecretsRefusal, Secrets] =
    for {
      database <- DbConfig.fromEnv(env).left.map(SecretsRefusal.Database(_))
      keys <- Keys.of(env).left.map(SecretsRefusal.Key(_))
      _ <- keys.flatMap(_.missing(deployment.policy)).map(SecretsRefusal.Unkeyed(_)).toLeft(())
      jev <- deployment.placer match {
        case Placer.Jev => JevConfig.fromEnv(env).map(Some(_)).left.map(SecretsRefusal.Key(_))
        case Placer.Stub | Placer.Off(_) => Right(None)
      }
      files <- env.get(FilesDirVar) match {
        case None => Right(None)
        case Some(raw) =>
          scala.util
            .Try(Path.of(raw.trim))
            .toOption
            .filter(_.isAbsolute)
            .map(Some(_))
            .toRight(SecretsRefusal.FilesDir(s"$FilesDirVar must be an absolute path"))
      }
      admissions <- admissionsIn(env)
      machine <- machineIn(env, host)
      clones <- MachineClones.read(env).left.map(SecretsRefusal.ClonesMalformed(_))
    } yield Secrets(database, keys, jev, files, admissions, machine, clones)

  /** The machine this process runs on, as [[Secrets.of]] reads it from `env` and `host`. */
  def machineIn(
      env: Map[String, String],
      host: Either[String, String]
  ): Either[SecretsRefusal, MachineName] =
    env.get(MachineVar) match {
      case Some(raw) => MachineName.of(raw.trim).left.map(SecretsRefusal.MachineMalformed(_))
      case None => host.flatMap(MachineName.ofHost).left.map(SecretsRefusal.HostUnnamed(_))
    }

  /** The machine's admissions directory, as [[Secrets]] says, each an absolute path. */
  private def admissionsIn(env: Map[String, String]): Either[SecretsRefusal, Option[Path]] = {
    def absolute(name: String, raw: String, under: String): Either[SecretsRefusal, Option[Path]] =
      scala.util
        .Try(Path.of(raw.trim))
        .toOption
        .filter(_.isAbsolute)
        .map(dir => Some(dir.resolve(under)))
        .toRight(SecretsRefusal.AdmissionsDir(s"$name must be an absolute path"))
    (env.get(AdmissionsVar), env.get("XDG_STATE_HOME"), env.get("HOME")) match {
      case (Some(dir), _, _) => absolute(AdmissionsVar, dir, "")
      case (None, Some(state), _) => absolute("XDG_STATE_HOME", state, "grit/admissions")
      case (None, None, Some(home)) => absolute("HOME", home, ".local/state/grit/admissions")
      case (None, None, None) => Right(None)
    }
  }

  /** The machine's admissions directory, when set: `GRIT_ADMISSIONS`. */
  val AdmissionsVar: String = "GRIT_ADMISSIONS"

  /** The machine this process runs on, when not its host's name: `GRIT_MACHINE`. */
  val MachineVar: String = "GRIT_MACHINE"

  /** The file area's directory, when set: `GRIT_FILES_DIR`. */
  val FilesDirVar: String = "GRIT_FILES_DIR"
}
