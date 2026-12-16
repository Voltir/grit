package grit.host.git

/** Where a repository is fetched from, as declared: an `https://` address with no user or
  * password in it, an `ssh://` address, a scp-like `user@host:path`, or an absolute path; written
  * only in ASCII letters, digits and `/._~:@-`, its host never starting with `-`.
  */
final case class OriginUrl private (written: String) extends caps.Pure {

  /** Whether git fetching from `url`, as `git remote get-url` gives it, fetches from this
    * repository, by whichever transport: `url` written as this is; or both of the forms
    * `https://{host}{path}` with no user or port, `ssh://git@{host}[:22]{path}` or
    * `git@{host}:{path}`, at the same host whatever its case and the same path less one trailing
    * `/` or `.git`.
    */
  def fetchedBy(url: String): Boolean =
    url == written || OriginUrl.site(written).exists(OriginUrl.site(url).contains)
}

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

  /** `url` with any user and password in it dropped, so it may be shown. */
  def shown(url: String): String = url.replaceFirst("^([A-Za-z][A-Za-z0-9+.-]*://)[^/]*@", "$1")

  /** The host, lowercased, and the path, less one trailing `/` or `.git`, that `url` fetches
    * from, when it is one of the forms [[OriginUrl.fetchedBy]] normalises; `None` otherwise.
    */
  private def site(url: String): Option[(String, String)] = {
    def trimmed(path: String) =
      if (path.endsWith("/")) path.dropRight(1)
      else if (path.endsWith(".git")) path.dropRight(4)
      else path
    url match {
      case Https(host, path) => Some((host.toLowerCase, trimmed(path)))
      case Ssh(host, path) => Some((host.toLowerCase, trimmed(path)))
      case Scp(host, path) => Some((host.toLowerCase, trimmed(s"/$path")))
      case _ => None
    }
  }

  private val Https = """https://([A-Za-z0-9.-]+)(/[^?#]*)""".r
  private val Ssh = """ssh://git@([A-Za-z0-9.-]+)(?::22)?(/[^?#]*)""".r
  private val Scp = """git@([A-Za-z0-9.-]+):([^/][^?#]*)""".r

  /** An absolute path, made only of ASCII letters, digits and `/._~-`: no shell reads a word in
    * it, nor an option.
    */
  private[git] val AbsoluteShape = """/[A-Za-z0-9._~/-]+"""

  /** An `https://` address with no user or password in it. */
  private[git] val HttpsShape = """https://[A-Za-z0-9._~:/-]+"""

  private val Host = "[A-Za-z0-9][A-Za-z0-9.-]*"
  private val User = "[A-Za-z0-9._-]+"
  private val Shape = (
    HttpsShape +
      s"|ssh://(?:$User@)?$Host(?::[0-9]+)?$AbsoluteShape" +
      s"|$User@$Host:[A-Za-z0-9._~/-]+" +
      s"|$AbsoluteShape"
  ).r
}

/** An origin a run's branch is pushed to: an `https://` address with no user or password in it,
  * or an absolute path, the forms git's credential helper is asked for by address; written only
  * in ASCII letters, digits and `/._~:-`.
  */
opaque type Remote <: OriginUrl = OriginUrl

object Remote {

  /** `written` as a remote, or why not. */
  def of(written: String): Either[String, Remote] =
    if (Shape.matches(written)) OriginUrl.of(written)
    else
      Left(
        s"A repository is pushed to at an https:// address with no user in it, or an absolute " +
          s"path, written in letters, digits and /._~:- alone; not $written."
      )

  private val Shape = s"${OriginUrl.HttpsShape}|${OriginUrl.AbsoluteShape}".r
}
