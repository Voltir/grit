package grit.kit.run

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import grit.core.agent.BranchState
import grit.core.classify.ClearedClassifier
import grit.core.clock.{Clock, Fresh}
import grit.core.edge.{BranchRequest, DeskError, Route, ToolRequest}
import grit.core.host.{AbsPath, Admissions, Allowlisted, Argv, HostError, RepositoryInstructions}
import grit.core.message.Cost
import grit.core.place.{Directory, Place, Repository, WorkName}
import grit.core.store.{Acceptance, WentOn}
import grit.core.tool.{Outcome, SetRefusal, ToolSet}
import grit.core.visibility.{Classification, Clearances}
import grit.edge.desk.Run
import grit.host.checkout.{
  LocalEdits,
  LocalProcesses,
  LocalReach,
  LocalRuns,
  LocalShell,
  LocalWorkspace,
  Redaction
}
import grit.host.git.{BranchDiff, LocalStashes, LocalUncommitted, WorkingCopies}
import grit.kit.deployment.Offered
import grit.tools.{Coding, MachineGuard, Refusals, SourceTools, Versioning}

/** The coding tools this process's edge runs a request with, over the directory it was routed to,
  * or for a repository route in the working copy `copies` keeps for its run. A request routed to a
  * service, or to a repository `copies` does not keep, is `Failed`, as is one whose copy cannot be
  * opened (with why). Those `offered` hosts ([[Offered.hosted]]): an allowlisted `run` starts only
  * what its allowlist permits and its machine guard clears at the request's classification, the
  * guard asking `guarding` under `clearances`; a shell read of `sources`' files answers after the
  * line naming what reads them (`None`: no line); each commit is checked, and compiled first with
  * `compile` when given ([[Coding.allowlisted]]). Each allowlisted command first waits to be
  * admitted in `admissions` ([[LocalRuns]]), and `machine_capacity` reads that capacity as the
  * request's place sees it: its directory's, or its run's. A command sees the process's own
  * environment, not `.env`'s; what a tool shows is cleared by `redaction`. A command an
  * allowlisted `run` left going is one of its directory's runs, reached by every later request
  * routed there, whichever conversation sent it, until [[close]]. With `pushing`, a repository
  * route's `offer_pull_request` offers its run's branch ([[grit.tools.Versioning]]); at a
  * directory, that tool is no tool here. A repository route's `branch_state` request at a turn's
  * ending slot, grit's own and no model's ([[BranchRequest]]), is answered with its run's branch
  * state: what its copy left uncommitted committed to its branch first, its copy's diff, and its
  * check run as an allowlisted `run` starts one, given [[Acceptance.Longest]]. `Unrun` under an
  * offer with no allowlist.
  */
final class LocalTools(
    offered: Offered,
    redaction: Redaction,
    clock: Clock^,
    fresh: Fresh^,
    copies: Option[WorkingCopies^],
    guarding: ClearedClassifier^,
    clearances: Clearances,
    sources: Option[SourceTools],
    compile: Option[Argv],
    admissions: Admissions^,
    pushing: Option[Pushing^] = None
) extends AutoCloseable
    with caps.SharedCapability {

  /** The repository's own instruction file ([[WorkingCopies.instructionFile]]); `Right(None)`
    * when these tools serve no repository.
    */
  def instructionFile: Either[HostError, Option[RepositoryInstructions]] = copies match {
    case Some(c) => c.instructionFile()
    case None => Right(None)
  }

  /** The repository whose runs these tools serve, each in its working copy. */
  def repository: Option[Repository] = copies match {
    case Some(c) => Some(c.repository)
    case None => None
  }

  /** Each directory's runs, made by its first allowlisted request. Only ever read or changed
    * under this object's lock.
    */
  private val runs: java.util.HashMap[Path, LocalRuns^] =
    new java.util.HashMap[Path, LocalRuns^]()

  /** The tools [[run]] runs, as the engine offers them; `Left` names a tool Coding cannot offer
    * with the others.
    */
  def hosted: Either[SetRefusal, ToolSet] =
    ToolSet.of(offered.hosted.map(_.entry))

  /** The tools [[run]] runs at its repository's place: [[hosted]]'s, then `offer_pull_request`
    * when its runs push ([[Pushing]]).
    */
  def hostedInRepository: Either[SetRefusal, ToolSet] =
    pushing match {
      case Some(p) => ToolSet.of(offered.hosted.map(_.entry) :+ p.described.entry)
      case None => hosted
    }

  /** `request` run where `route` says, as [[grit.edge.desk.Tools.run]] runs one, `spent` read only
    * when it offers a pull request: what its run had spent by then, `None` when not known. A spend
    * that cannot be read is told to `said`, and the pull request offered without it.
    */
  def run(
      route: Route,
      request: ToolRequest,
      said: String => Unit,
      spent: () => Either[DeskError, Option[Cost]]
  ): Outcome =
    if (closed.get()) Outcome.Failed("These coding tools are closed; nothing ran.")
    else {
      pruned()
      routed(route, request, said, spent)
    }

  private def routed(
      route: Route,
      request: ToolRequest,
      said: String => Unit,
      spent: () => Either[DeskError, Option[Cost]]
  ): Outcome =
    route match {
      case Route.Directory(dir) => over(Path.of(Directory.value(dir)), placeOf(route), request)
      // This edge registers only directories, so a service route never reaches it.
      case Route.Service(service) =>
        Outcome.Failed(
          s"The coding tools act on a directory, not ${service.place.written}; nothing ran."
        )
      case Route.Repository(repository, work) =>
        copies match {
          case Some(kept) if kept.repository == repository =>
            // The run's driver holds its copy (WorkingCopies.held); opened gives the same one.
            kept
              .opened(work)
              .fold(
                e => Outcome.Failed(s"${e.message} Nothing ran."),
                copy =>
                  pushing match {
                    // grit's own call as a turn of the run ends, at its slot alone: no model's.
                    case _
                        if request.tool == BranchRequest.Tool &&
                          request.slot == BranchRequest.slot(request.slot.turn) =>
                      branchAt(kept, copy, work, placeOf(route), request)
                    case Some(p) if request.tool == Versioning.Name =>
                      Versioning
                        .offered(
                          p.branch(work),
                          p.described,
                          spent().fold(
                            e => {
                              said(s"its run's spend unread: ${e.why}")
                              None
                            },
                            identity
                          )
                        )
                        .fold(
                          why => Outcome.Failed(s"${why.refusing("The pull request tool")}."),
                          tools => Run.request(request, tools)
                        )
                    case _ => over(copy, placeOf(route), request)
                  }
              )
          case _ =>
            Outcome.Failed(
              s"This edge keeps no working copy of ${repository.place.written}; nothing ran."
            )
        }
    }

  /** What `work`'s branch holds in its copy `copy`, kept by `kept` ([[BranchRequest]]): what
    * the copy left uncommitted committed first ([[WorkingCopies.committed]]), its diff against
    * origin's default branch, and the check `request` names run as any allowlisted command is,
    * judged by the copy's machine guard at the request's classification. A commit that fails
    * leaves the diff read as the copy stands. The copy's builds are stopped once the answer is
    * read, whatever it is ([[WorkingCopies.stopped]]), and the answer is not changed by it.
    */
  private def branchAt(
      kept: WorkingCopies^,
      copy: Path,
      work: WorkName,
      at: Place,
      request: ToolRequest
  ): Outcome =
    try
      BranchRequest
        .checkOf(request.arguments)
        .fold(
          why => Outcome.Failed(s"The branch's check does not read: $why; nothing ran."),
          check => {
            val _ = kept.committed(work, request.slot.turn.turnSeq)
            val diff = BranchDiff.read(new LocalProcesses(copy, sys.env, redaction)).toOption
            val accepted = check.map(acceptance(copy, at, _, request.classification))
            BranchRequest.answer(BranchState(work, kept.branchPrefix, diff, accepted))
          }
        )
    finally kept.stopped(work)

  /** `check` run in `copy`, its runs' place `place`, as an allowlisted `run` starts a command:
    * only what its allowlist permits and its machine guard clears at `at`, given
    * [[Acceptance.Longest]].
    */
  private def acceptance(copy: Path, place: Place, check: Argv, at: Classification): Acceptance =
    offered match {
      case Offered.Allowlisted(allowlist) if allowlist.permits(check) =>
        guardAt(copy, allowlist).judge(check, at).why match {
          case Some(refused) => Acceptance.unrun(refused)
          case None =>
            WentOn.Command
              .of(check.written)
              .fold(
                Acceptance.unrun,
                named =>
                  Checks.accepted(runsAt(copy, place), check, named, Acceptance.Longest, clock)
              )
        }
      case Offered.Allowlisted(_) =>
        Acceptance.unrun(s"`${check.written}` is not a command this run's allowlist permits.")
      case Offered.Read | Offered.All =>
        Acceptance.unrun("This run's tools run no allowlisted command.")
    }

  private def over(root: Path, at: Place, request: ToolRequest): Outcome = {
    val ws = new LocalWorkspace(root, redaction)
    def refused(why: SetRefusal): Outcome =
      Outcome.Failed(s"${why.refusing("The coding tools")}; nothing ran.")
    offered match {
      case Offered.Read =>
        Coding.readOnly(ws).fold(refused, tools => Run.request(request, tools))
      case Offered.All =>
        Coding
          .all(ws, new LocalEdits(root, redaction), new LocalShell(root, sys.env, redaction))
          .fold(refused, tools => Run.request(request, tools))
      case Offered.Allowlisted(allowlist) =>
        Coding
          .allowlisted(
            ws,
            new LocalEdits(root, redaction),
            Allowlisted.over(runsAt(root, at), allowlist),
            guardAt(root, allowlist),
            request.classification,
            refusals,
            sources,
            new LocalUncommitted(root, sys.env, redaction),
            compile,
            clock,
            admissions,
            at
          )
          .fold(refused, tools => Run.request(request, tools))
    }
  }

  /** Kills every command an allowlisted `run` left going, and removes their files; every later
    * request is `Failed`, and nothing runs.
    */
  def close(): Unit = {
    synchronized {
      closed.set(true)
      runs.values.forEach(_.close())
      runs.clear()
    }
  }

  /** Whether [[close]] was called. */
  private val closed = new java.util.concurrent.atomic.AtomicBoolean(false)

  /** What every allowlisted `run` here has refused, by turn. */
  private val refusals: Refusals^ = Refusals.kept()

  /** The runs of each directory that is gone, a copy its sweep removed, closed and dropped. */
  private def pruned(): Unit = synchronized {
    val gone = runs.keySet.asScala.toVector.filterNot(Files.isDirectory(_))
    gone.foreach { root =>
      runs.get(root).close()
      val _ = runs.remove(root)
    }
  }

  /** The machine guard of `root`, a checkout run under `allowlist`: its links followed and its
    * stash read on this machine, `~` read from the process's `HOME`.
    */
  private def guardAt(root: Path, allowlist: grit.core.host.Allowlist): MachineGuard^ = {
    val real = scala.util.Try(root.toRealPath()).getOrElse(root.toAbsolutePath)
    new MachineGuard(
      new LocalReach(root),
      new LocalStashes(root, sys.env, redaction),
      guarding,
      clearances,
      AbsPath.of(real.toString).getOrElse(AbsPath.Root),
      sys.env.get("HOME").flatMap(AbsPath.of(_).toOption),
      allowlist.cleared
    )
  }

  /** A request's place: its directory's own, or its run's in its repository. */
  private def placeOf(route: Route): Place = route match {
    case Route.Directory(dir) => Place.of(dir)
    case Route.Repository(repository, work) => repository.run(work)
    case Route.Service(service) => service.place
  }

  /** `root`'s runs, made at `at` when it has none: the first request at a root fixes its place,
    * a directory's shared by every conversation working there, a run's copy its own.
    */
  private def runsAt(root: Path, at: Place): LocalRuns^ = synchronized {
    if (runs.containsKey(root)) runs.get(root)
    else {
      val made: LocalRuns^ = new LocalRuns(
        root,
        sys.env,
        redaction,
        clock,
        fresh,
        admissions,
        at
      )
      val _ = runs.put(root, made)
      made
    }
  }
}
