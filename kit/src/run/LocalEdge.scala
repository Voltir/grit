package grit.kit.run

import java.nio.file.Files

import scala.concurrent.duration.{DurationInt, FiniteDuration}

import grit.assembly.estimate.CharEstimate
import grit.core.classify.ClearedClassifier
import grit.core.clock.{Clock, Fresh}
import grit.core.edge.{
  Console,
  Desks,
  EdgeRefusal,
  EdgeStores,
  Route,
  ServedEdge,
  ToolRequest,
  Variable
}
import grit.core.host.{Admissions, Argv, Instructions, Processes}
import grit.core.id.{EdgeName, PrincipalId}
import grit.core.place.{Directory, Place, Repository}
import grit.core.prompt.Fragment
import grit.core.store.StoreError
import grit.core.tool.{Outcome, SetRefusal, ToolSet}
import grit.core.visibility.Clearances
import grit.edge.desk.{PlaceFragments, Server, Tools}
import grit.host.checkout.{LocalInstructions, LocalProcesses, LocalShell, Redaction}
import grit.host.git.{Branches, OwnedClones, WorkingCopies}
import grit.kit.deployment.{Deployment, Offered, RepositoryWork}
import grit.kit.environment.Secrets
import grit.kit.environment.{CloneSource, HeldClone, MachineClones}
import grit.tools.SourceTools

/** The edge a process serves for its own checkout (ADR 0017), and the edges a served deployment
  * serves its repositories through.
  */
object LocalEdge {

  /** How often the instruction files are read again: 5 s. */
  val AdvertEvery: FiniteDuration = 5.seconds

  /** The edge a process serves over its checkout `directory`, for [[Kit.console]]: registered
    * at the directory's place, it offers there what `tools` runs, with the instruction files
    * `instructions` finds around the directory (estimated by [[CharEstimate]]), and runs each
    * request routed to it with `tools`, on a virtual thread, until the console closes. The
    * files are read again every [[AdvertEvery]] until the process ends, and advertised when
    * they changed, so an edit reaches the next turn without a restart. A registration or an
    * advert that fails is logged to `log` as a warning, and turns are then served by no edge
    * here; what the server says of a run, as information. When `tools` serve a repository's runs
    * ([[LocalTools.repository]]), the edge registers that repository's place too and offers
    * there what `tools` runs at it ([[LocalTools.hostedInRepository]]), with the repository's
    * own instruction file ([[LocalTools.instructionFile]]), read again as often; one that
    * cannot be read is advertised as none, and why is logged as a warning and as information
    * when it changes. `Left` names a tool `tools` cannot offer with the others.
    */
  def over(
      directory: Directory,
      tools: LocalTools^,
      instructions: Instructions^,
      log: org.slf4j.Logger
  ): Either[SetRefusal, Console.Edge^] =
    tools.hosted.flatMap(h => tools.hostedInRepository.map((h, _))) match {
      case Left(twice) => Left(twice)
      case Right((hosted, inRepository)) =>
        val repository = tools.repository.map(r => (r, inRepository))
        val edge: Console.Edge^ = desks =>
          serve(
            desks,
            PrincipalId.Local,
            Some((Place.of(directory), hosted)),
            repository,
            instructions,
            tools,
            AdvertEvery,
            log.warn(_),
            log.info(_)
          ) match {
            case Left(refused) => log.warn(s"this edge is not served: ${refused.message}")
            case Right(_) => ()
          }
        Right(edge)
    }

  /** `use` given the edge this process serves for `directory` ([[over]]): the coding tools
    * `offered` names, run there ([[LocalTools]]), and for each run of `copies`' repository in
    * its working copy, offering its branch as `pushing` does when given, with what they show
    * cleared by `redaction`, each allowlisted `run` judged by a machine guard asking `guarding`
    * under `clearances`, and a shell read of `sources`' files answering after the line naming what reads them,
    * each commit compiled first with `compile` when given, each allowlisted command waiting to be
    * admitted in this machine's admissions ([[Launch.admitting]] of `secrets`), given to `use`
    * ([[LocalTools]]),
    * and the instruction files around the directory as this machine reads them; the tools closed
    * once `use` returns or
    * throws, which ends any command they left running, then the admissions. Why not, before `use`
    * runs: the admissions cannot be opened, as [[KitFailure.Capacities]] says, or a tool
    * `offered` names cannot be offered with the others.
    */
  def serving[A](
      directory: Directory,
      offered: Offered,
      redaction: Redaction,
      clock: Clock^,
      fresh: Fresh^,
      copies: Option[WorkingCopies^],
      pushing: Option[Pushing^],
      guarding: ClearedClassifier^,
      clearances: Clearances,
      sources: Option[SourceTools],
      compile: Option[Argv],
      secrets: Secrets
  )(use: (Console.Edge^, Admissions^) => A): Either[String, A] =
    Launch
      .admitting(secrets) { admissions =>
        val tools = new LocalTools(
          offered,
          redaction,
          clock,
          fresh,
          copies,
          guarding,
          clearances,
          sources,
          compile,
          admissions,
          pushing
        )
        val log = org.slf4j.LoggerFactory.getLogger("grit.edge")
        try
          Right(over(directory, tools, new LocalInstructions(), log) match {
            case Left(refused) => Left(refused.refusing("the coding tools"))
            case Right(coding) => Right(use(coding, admissions))
          })
        finally tools.close()
      }
      .left
      .map(_.message)
      .flatten

  /** `repository`'s clone among `clones`, ready for runs: an `Owned` one cloned when absent
    * ([[OwnedClones.ready]]), git run in the process's own environment, what it shows cleared by
    * `redaction`. Why not: `uncloned` when `clones` hold none; `unready`, saying why, when an
    * `Existing` clone is no directory or [[OwnedClones.ready]] refuses an `Owned` one.
    */
  private[kit] def ready[E](clones: MachineClones, repository: Repository, redaction: Redaction)(
      uncloned: => E,
      unready: String => E
  ): Either[E, HeldClone] =
    clones.of(repository).toRight(uncloned).flatMap { clone =>
      (clone.source match {
        case CloneSource.Existing(at) =>
          Either.cond(Files.isDirectory(at), clone, s"its clone at $at is no directory")
        case CloneSource.Owned(origin, under, key) =>
          OwnedClones
            .ready(OwnedClones.processes(under, sys.env, redaction, key), repository, origin, under)
            .map(_ => clone)
            .left
            .map(_.message)
      }).left.map(unready)
    }

  /** Git's processes in `clone`, run in the process's own environment: an `Existing` clone's
    * seeing the SSH agent's socket so a fetch reaches an SSH origin ([[LocalShell.Agent]]); an
    * `Owned` one's offering its key alone ([[OwnedClones.processes]]).
    */
  private def inClone(clone: HeldClone, redaction: Redaction): Processes^ =
    clone.source match {
      case CloneSource.Existing(_) =>
        new LocalProcesses(clone.at, sys.env, redaction, LocalShell.Agent)
      case CloneSource.Owned(_, _, key) =>
        OwnedClones.processes(clone.at, sys.env, redaction, key)
    }

  /** `clone`'s working copies for `work`'s runs, git run in the process's own environment, an
    * `Existing` clone's seeing the SSH agent's socket ([[LocalShell.Agent]]) and an `Owned` one's
    * offering its key alone ([[OwnedClones.processes]]), with what it shows cleared by
    * `redaction`, their leftovers as `leftovers` says, deleting done branches on their
    * remote with `branches` when given, saying what a sweep removes to `note`, and, when the
    * work declares one, its shutdown run in each copy through the environment's own processes
    * rooted where the copies are, and its set-up run in each copy made, the same way.
    */
  def copies(
      clone: HeldClone,
      work: RepositoryWork,
      redaction: Redaction,
      clock: Clock^,
      branches: Option[Branches^],
      note: String -> Unit,
      leftovers: WorkingCopies.Leftovers = WorkingCopies.Leftovers.Kept
  ): WorkingCopies^ =
    new WorkingCopies(
      clone.repository,
      clone.at,
      clone.copies,
      work.branchPrefix,
      inClone(clone, redaction),
      new LocalProcesses(clone.copies, sys.env, redaction),
      clock,
      branches,
      note,
      leftovers,
      work.shutdown,
      work.setUp
    )

  /** The edge that serves `hosted`'s repository at its place from `held` ([[Deployment.edgeOf]]):
    * registered for grit, it offers the coding tools `hosted.allowlist` permits, each run in the
    * working copy of the run its request is routed to (a spawned child's, by its name) on
    * `{branchPrefix}/{work}`, each `run` judged by a machine guard ([[Launch.guarding]] of
    * `deployment` and `secrets`) and admitted in `admissions`, each commit compiled first with the
    * clone's `compile` when it declares one, each shell read of its sources answering after the
    * line naming the clone's `sources` when it declares them, the repository's instruction file
    * read again every `every`, and `offer_pull_request` when every run in the clone pushes
    * ([[grit.kit.deployment.PullRequests.FromEveryRun]]), opened at open with the token its
    * environment file holds ([[Pushing.declared]]). What a run leaves uncommitted is committed to
    * its branch once its copy is abandoned ([[WorkingCopies.Leftovers.Committed]]); what its copies'
    * sweeps remove is logged, and so is an advert failing after the first. Refused at open when its
    * served runs' token is refused as [[grit.core.secret.Secret.read]] refuses it, or its place
    * cannot be registered or first advertised. Closing it stops its server, its adverts, and every
    * command its tools left running.
    */
  private[run] def served(
      hosted: Deployment.Hosted,
      held: HeldClone,
      deployment: Deployment,
      secrets: Secrets,
      admissions: Admissions^,
      every: FiniteDuration = AdvertEvery
  ): ServedEdge^{admissions} =
    new ServedEdge {
      private val work = hosted.work
      def name: EdgeName = Deployment.edgeOf(work.repository)
      def needs: Vector[Variable] = Vector.empty
      def asks: ServedEdge.Asks = ServedEdge.Asks.Never
      def open(
          stores: EdgeStores^,
          env: Map[String, String],
          clock: Clock^,
          log: String => Unit
      ): Either[EdgeRefusal, ServedEdge.Open^{stores, clock, log, caps.any}] = {
        val logged = org.slf4j.LoggerFactory.getLogger("grit.serve")
        val redaction = Redaction.of(env)
        def pushedBy(
            pushing: Option[Pushing^],
            branches: Option[Branches^]
        ): Either[EdgeRefusal, ServedEdge.Open^{stores, clock, log, caps.any}] = {
          val tools = new LocalTools(
            Offered.Allowlisted(hosted.allowlist),
            redaction,
            clock,
            Fresh.random(),
            Some(
              copies(
                held,
                work,
                redaction,
                clock,
                branches,
                line => logged.info(line),
                WorkingCopies.Leftovers.Committed
              )
            ),
            Launch.guarding(deployment, secrets),
            deployment.visibility.clearances,
            work.sources,
            work.compile,
            admissions,
            pushing
          )
          val opened = tools.hostedInRepository match {
            case Left(twice) => Left(EdgeRefusal.Failed(twice.refusing("the coding tools")))
            case Right(set) =>
              serve(
                stores.desks,
                PrincipalId.Grit,
                None,
                Some((work.repository, set)),
                new LocalInstructions(),
                tools,
                every,
                log,
                line => logged.info(line)
              )
          }
          opened match {
            case Left(refused) =>
              tools.close()
              Left(refused)
            case Right(serving) =>
              log(s"${work.repository.place.written}: serving its runs in ${held.copies}")
              Right(new ServedEdge.Open {
                def deliver(): Either[StoreError, Int] = Right(0)
                def close(): Unit = {
                  serving.close()
                  tools.close()
                }
              })
          }
        }
        work.pullRequests.forServed match {
          case None => pushedBy(None, None)
          case Some(remote) =>
            Pushing.declared(held, work, remote, env, redaction, clock) match {
              case Left(why) =>
                Left(
                  EdgeRefusal.Failed(
                    s"the clone of ${work.repository.name}: its served runs push to " +
                      s"${remote.named}, and $why"
                  )
                )
              case Right(pushing) => pushedBy(Some(pushing), Some(pushing.branches))
            }
        }
      }
    }

  /** Registers `place` (with the tools it offers) and `repository`'s place (with its) for
    * `principal` through `desks`, advertises each, and serves their requests with `tools` until
    * closed: closing stops the server, then the adverts, which run every `every`, each place
    * advertised again when what it shows changed. Refused when the places cannot be registered,
    * or a first advert is refused; a later advert that fails is told to `warn`.
    */
  private def serve(
      desks: Desks^,
      principal: PrincipalId,
      place: Option[(Place, ToolSet)],
      repository: Option[(Repository, ToolSet)],
      instructions: Instructions^,
      tools: LocalTools^,
      every: FiniteDuration,
      warn: String => Unit,
      info: String => Unit
  ): Either[EdgeRefusal, AutoCloseable^{desks, instructions, tools, warn, info}] =
    desks.register(principal, place.map(_._1).toSet ++ repository.map(_._1.place)) match {
      case Left(e) => Left(EdgeRefusal.Failed(s"this edge could not register: ${e.why}"))
      case Right(desk) =>
        // What each place was last advertised with, and why the repository's file was not read.
        var atPlace: Option[Vector[Fragment]] = None
        var atRepository: Option[Vector[Fragment]] = None
        var unread: Option[String] = None
        // The refusal of the last advert, if it was refused.
        def advertised(at: Place, set: ToolSet, now: Vector[Fragment]): Option[String] =
          desk.advertise(at, set, now) match {
            case Right(()) => None
            case Left(e) => Some(s"not advertised: ${e.why}")
          }
        // One round of adverts; why the first refused one was refused.
        def round(): Option[String] = {
          val atDirectory = place.flatMap { (p, hosted) =>
            val now =
              p.directory.fold(Vector.empty)(dir =>
                PlaceFragments.of(instructions.around(dir), CharEstimate)
              )
            if (atPlace.contains(now)) None
            else {
              val refused = advertised(p, hosted, now)
              if (refused.isEmpty) atPlace = Some(now)
              refused
            }
          }
          val atRepo = repository.flatMap { (r, inRepository) =>
            val (files, why) = tools.instructionFile match {
              case Left(e) => (Vector.empty, Some(e.message))
              case Right(file) => (file.map(PlaceFragments.repository(r, _)).toVector, None)
            }
            // Said when it changes, not each round.
            if (why != unread) {
              why.foreach { w =>
                val said = s"${r.place.written}'s instruction file is not shown to its runs: $w"
                warn(said)
                info(said)
              }
              unread = why
            }
            if (atRepository.contains(files)) None
            else {
              val refused = advertised(r.place, inRepository, files)
              if (refused.isEmpty) atRepository = Some(files)
              refused
            }
          }
          atDirectory.orElse(atRepo)
        }
        round() match {
          case Some(refused) => Left(EdgeRefusal.Failed(refused))
          case None =>
            val advertising =
              if (place.exists(_._1.directory.nonEmpty) || repository.nonEmpty) {
                val named = (place.map(_._1) ++ repository.map(_._1.place)).map(_.written)
                // A daemon platform thread, so that it is listed while it lives, and never keeps
                // the process up.
                Some(
                  Thread.ofPlatform().daemon().name(s"grit-advert ${named.mkString(" ")}").start {
                    () =>
                      try
                        while (!Thread.currentThread().isInterrupted) {
                          Thread.sleep(every.toMillis)
                          round().foreach(warn)
                        }
                      catch { case _: InterruptedException => () }
                  }
                )
              } else None
            // A pull request a run offers is told what the run had spent (Desk.spent).
            val spending = new Tools {
              def run(route: Route, request: ToolRequest, said: String => Unit): Outcome =
                tools.run(route, request, said, () => desk.spent(request))
            }
            val server = new Server(
              desk,
              spending,
              Server.readOnlyIn(place.map(_._2).toVector ++ repository.map(_._2)),
              Server.onVirtualThreads("grit-tool"),
              info
            )
            server.serve()
            Right(new AutoCloseable {
              def close(): Unit = {
                server.close()
                advertising.foreach(_.interrupt())
              }
            })
        }
    }
}
