package grit.tools

import java.net.URI

import scala.collection.immutable.VectorMap

import grit.core.host.Branch
import grit.core.host.Branch.OfferAnswer.{NothingAhead, Requested}
import grit.core.host.RemoteRepository.PullRequest.{Closed, Merged, Open}
import grit.core.message.Cost
import grit.core.place.Place
import grit.core.tool.{
  Args,
  Believed,
  Field,
  Gate,
  Hosted,
  Outcome,
  Retry,
  SetRefusal,
  ToolName,
  ToolSpec,
  Toolbox,
  Writes,
  Writing
}
import grit.core.visibility.Integrity

/** The tool over a run's branch: `offer_pull_request`, the one path to the remote repository, and the
  * only one that holds its credential (a [[Branch]]'s). It writes outside grit to the remote
  * repository's place alone, so it is withheld where that place is not written to, and asks no
  * one first.
  */
object Versioning {

  type OfferArgs = (title: String, body: String)

  /** `offer_pull_request`. */
  val Name: ToolName = ToolName("offer_pull_request")

  /** `offer_pull_request` as the engine offers it, writing to `place`, the place of the remote
    * repository the model names `named` (`{owner}/{name}`): described, never run. Rerun when its
    * edge died before it answered: offering twice pushes what was committed and opens no second
    * pull request. Its
    * answers are believed at member, met with the cap at the run's repository; a failure, which may
    * quote the remote, is as an undeclared tool's. Why not: `named` is blank.
    */
  def hosted(place: Place, named: String): Either[String, Writing[OfferArgs, Place]] =
    for {
      writes <- Writes.of(
        VectorMap(named -> place),
        identity,
        s"The repository the pull request is opened in: $named."
      )
      tool <- Hosted.writing[OfferArgs, Place](
        ToolSpec[OfferArgs](
          Name,
          s"Push this run's branch to $named and open a pull request from it, with `title` and " +
            "`body`, into the repository's default branch; when its pull request is open " +
            "already, push what was committed since and answer the same address. Only " +
            "committed work is pushed: commit first with `run`'s `git commit`. A push the " +
            "repository refuses opens nothing.",
          Args.of(
            (
              title = Field.text("The pull request's title: one line."),
              body = Field.text("The pull request's description, in markdown.")
            )
          ),
          Retry.Rerun,
          Some("open a pull request")
        ),
        Gate.Free,
        a => a.title,
        writes,
        Believed.DoneAt(Integrity.Member)
      )
    } yield tool

  /** `described` run over `branch`, by a run that had spent `spent` (`None`: not known): its
    * answer the pull request's address, or why nothing was pushed, in grit's words; a failure,
    * which may quote the remote, when the push or the remote refused. A pull request it opens
    * has the run's spend after its body, when every call was priced.
    */
  def offered(
      branch: Branch^,
      described: Writing[OfferArgs, Place],
      spent: Option[Cost]
  ): Either[SetRefusal, Toolbox[caps.CapSet^{branch}]] =
    Toolbox.of(described.over { (a, _) =>
      val body = spent.flatMap(_.pricedInCents).fold(a.body) { cents =>
        val line = s"This run had spent $cents when it offered this pull request."
        if (a.body.isBlank) line else s"${a.body}\n\n$line"
      }
      branch.offer(a.title, body) match {
        case Right(Requested(Open(at))) =>
          Outcome.Done(s"The branch is pushed; its pull request is open at $at.")
        case Right(Requested(Merged(at, _))) => Outcome.Done(ended(at, "merged"))
        case Right(Requested(Closed(at, _))) => Outcome.Done(ended(at, "closed"))
        case Right(NothingAhead) =>
          Outcome.Done(
            "Nothing was pushed and no pull request was opened: this run's branch holds " +
              "nothing origin's default branch lacks. Commit your change first."
          )
        case Left(e) => Outcome.Failed(s"${e.message} No pull request was offered.")
      }
    })

  /** Why nothing was pushed: this run's pull request at `at` was `how`, merged or closed. */
  private def ended(at: URI, how: String): String =
    s"Nothing was pushed: this run's pull request at $at was $how, and grit does not open " +
      "another. Report it in your reply."
}
