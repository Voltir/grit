package grit.kit.run

import java.nio.file.Path

import grit.core.clock.Clock
import grit.core.host.{Branch, RemoteRepository}
import grit.core.place.{BranchPrefix, Place, WorkName}
import grit.core.secret.Secret
import grit.core.tool.Writing
import grit.host.checkout.Redaction
import grit.host.git.{Branches, PushTarget}
import grit.kit.deployment.RepositoryWork
import grit.kit.environment.HeldClone
import grit.tools.Versioning

/** How a repository's runs offer their branches, `branches`; `described` is the tool whose one
  * destination is the remote repository's place.
  */
final class Pushing private (
    val branches: Branches^,
    val described: Writing[Versioning.OfferArgs, Place]
) extends caps.SharedCapability {

  /** The run `work`'s branch. */
  def branch(work: WorkName): Branch^ = branches.of(work)
}

object Pushing {

  /** Branches under `branchPrefix` of the clone at `clone` pushed and offered as `target` says, the remote
    * repository named `named` at `place` ([[Versioning.hosted]]), each pushed with `secret`:
    * git run in `clone` alone, under `environment` (the process's own, never one `secret` was
    * read from with others), what it shows cleared by `redaction`. Why not, as
    * [[Versioning.hosted]] refuses.
    */
  def of(
      clone: Path,
      branchPrefix: BranchPrefix,
      target: PushTarget^,
      secret: Secret,
      environment: Map[String, String],
      redaction: Redaction,
      place: Place,
      named: String
  ): Either[String, Pushing^] =
    Versioning.hosted(place, named) match {
      case Right(described) =>
        Right(
          new Pushing(
            Branches.at(clone, branchPrefix, target, secret, environment, redaction),
            described
          )
        )
      case Left(why) => Left(why)
    }

  /** How `work`'s runs in `clone` push to `remote` and offer its pull requests, opened with the token
    * `env` holds for it (the environment file of the process the runs are served in), git run
    * in the process's own environment, what it shows cleared by `redaction`. Why not, in words
    * that follow the remote's name: its token as [[Secret.read]] refuses it ("its token, …"), or
    * as the remote's maker and [[of]] refuse; nothing asks the remote whether it accepts the
    * token until a run pushes.
    */
  def declared(
      clone: HeldClone,
      work: RepositoryWork,
      remote: RemoteRepository.Declared,
      env: Map[String, String],
      redaction: Redaction,
      clock: Clock^
  ): Either[String, Pushing^] =
    Secret.read(env, remote.token) match {
      case Left(refused) => Left(s"its token, ${refused.message}")
      case Right(secret) =>
        remote.open(secret, clock) match {
          case Left(why) => Left(why)
          case Right(repository) =>
            PushTarget.of(repository) match {
              case Left(why) => Left(why)
              case Right(target) =>
                of(
                  clone.at,
                  work.branchPrefix,
                  target,
                  secret,
                  sys.env,
                  redaction,
                  remote.place,
                  remote.named
                )
            }
        }
    }
}
