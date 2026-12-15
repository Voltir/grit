package grit.host.git

import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import grit.core.host.{Argv, HostError, Processes, RelPath}
import grit.core.place.Repository
import grit.host.checkout.{LocalProcesses, Redaction}

/** The clones grit makes and fetches itself, each at `under/{repository}`. */
object OwnedClones {

  /** Git's processes for an owned clone: rooted at `root`, seeing what `LocalShell.passed` keeps
    * of `environment`, never `SSH_AUTH_SOCK`, and `GIT_SSH_COMMAND`, `ssh -o IdentityAgent=none
    * -o BatchMode=yes`, with `-i <key> -o IdentitiesOnly=yes` before them when `key` is given:
    * ssh offers that key alone, or the user's own files with none, and asks nothing.
    */
  def processes(
      root: Path,
      environment: Map[String, String],
      redaction: Redaction,
      key: Option[SshKey]
  ): Processes^ = {
    val identity = key.fold("")(k => s" -i ${k.path} -o IdentitiesOnly=yes")
    new LocalProcesses(
      root,
      environment + (SshCommand -> s"ssh$identity -o IdentityAgent=none -o BatchMode=yes"),
      redaction,
      Set(SshCommand)
    )
  }

  private val SshCommand = "GIT_SSH_COMMAND"

  /** The clone at `under/{repository}`, cloned from `origin` when absent, through `processes`
    * rooted at `under` as [[processes]] makes them. `Failed` with git's words, then that the
    * origin must fetch with the key named, or with none, when git fails: a host key unknown
    * (ssh will not ask), authentication refused, any other failure; or `Failed` naming both
    * origins when the clone there fetches from another.
    */
  def ready(
      processes: Processes^,
      repository: Repository,
      origin: OriginUrl,
      under: Path
  ): Either[HostError, Path] = {
    val clone = under.resolve(repository.name)
    def git(timeout: FiniteDuration, args: String*): Either[HostError, String] =
      Argv
        .of("git", args*)
        .left
        .map(HostError.Failed(_))
        .flatMap(processes.succeeded(_, RelPath.Root, timeout))
        .map(_.output.text.trim)
        .left
        .map(e => HostError.Failed(s"${e.message} $Needs"))
    if (Files.exists(clone))
      git(Asked, "-C", clone.toString, "remote", "get-url", "origin").flatMap { theirs =>
        Either.cond(
          theirs == origin.written,
          clone,
          HostError.Failed(
            s"The clone at $clone fetches from ${Remote.shown(theirs)}, not ${origin.written}."
          )
        )
      }
    else
      scala.util
        .Try(Files.createDirectories(under))
        .toEither
        .left
        .map(e => HostError.Failed(s"$under could not be made: ${e.getMessage}"))
        .flatMap(_ => git(Cloned, "clone", "--quiet", "--", origin.written, clone.toString))
        .map(_ => clone)
  }

  /** 10 minutes: the longest a clone is waited for. */
  val Cloned: FiniteDuration = 10.minutes

  /** 30 seconds: the longest git is waited for to say a clone's origin. */
  val Asked: FiniteDuration = 30.seconds

  private val Needs = "The origin must fetch with the key named, or with none."
}

/** Where an owned clone is fetched from, as declared: an `https://` address with no user or
  * password in it, an `ssh://` address, a scp-like `user@host:path`, or an absolute path; written
  * only in ASCII letters, digits and `/._~:@-`, its host never starting with `-`.
  */
final case class OriginUrl private (written: String) extends caps.Pure

object OriginUrl {

  /** `written` as an origin, or why not. */
  def of(written: String): Either[String, OriginUrl] =
    if (Shape.matches(written)) Right(new OriginUrl(written))
    else
      Left(
        s"An origin is an https:// address with no user in it, an ssh:// address, " +
          s"user@host:path, or an absolute path, written in letters, digits and /._~:@- " +
          s"alone; not $written."
      )

  private val Host = "[A-Za-z0-9][A-Za-z0-9.-]*"
  private val User = "[A-Za-z0-9._-]+"
  private val Shape = (
    s"${Remote.HttpsShape}" +
      s"|ssh://(?:$User@)?$Host(?::[0-9]+)?${Remote.AbsoluteShape}" +
      s"|$User@$Host:[A-Za-z0-9._~/-]+" +
      s"|${Remote.AbsoluteShape}"
  ).r
}

/** A private key ssh is handed by its path: absolute, made only of ASCII letters, digits and
  * `/._~-`, since git hands it to a shell unquoted.
  */
final case class SshKey private (path: Path) extends caps.Pure

object SshKey {

  /** `path` as a key's, or why not. */
  def of(path: Path): Either[String, SshKey] =
    if (path.toString.matches(Remote.AbsoluteShape)) Right(new SshKey(path))
    else
      Left(
        s"An ssh key is named by an absolute path written in letters, digits and /._~- alone; " +
          s"not $path."
      )
}
