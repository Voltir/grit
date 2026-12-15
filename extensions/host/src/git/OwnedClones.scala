package grit.host.git

import java.nio.file.Path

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
