package grit.kit.run

import java.time.{Instant, LocalDate, ZoneId}
import java.util.concurrent.{CountDownLatch, TimeUnit}

import scala.concurrent.duration.FiniteDuration
import scala.util.control.NonFatal

import grit.act.phase.Spawning
import grit.core.clock.Clock
import grit.core.edge.{
  Attesting,
  CatchUp,
  Console,
  EdgeRefusal,
  EdgeSpawns,
  EdgeStores,
  PluginCommands,
  ServedEdge
}
import grit.core.files.Intake
import grit.core.host.{Admissions, MachineName}
import grit.core.id.{
  AttesterName,
  ConversationId,
  Declarer,
  EdgeName,
  PluginName,
  ScheduleKey,
  TurnRef,
  TurnSeq
}
import grit.core.identity.{Domain, Identities, Realm}
import grit.core.job.{Declared, Ending}
import grit.core.message.Cost
import grit.core.place.{Place, Repository}
import grit.core.spend.{Budget, DailyCap}
import grit.core.store.{Entry, Linking, Origin, StoreError, Tx, UsageLedger}
import grit.core.visibility.{Label, Subject}
import grit.dbos.engine.{
  Build,
  Engine,
  EngineLock,
  Executes,
  Executor,
  ExecutorRefused,
  Link,
  NotTaken,
  StoppedBy,
  Unopened
}
import grit.dbos.sql.DbConfig
import grit.host.checkout.Redaction
import grit.host.machine.LocalMachine
import grit.job.clock.ClockEdge
import grit.kit.deployment.Deployment
import grit.kit.environment.{HeldClone, MachineClones, Secrets, SecretsRefusal}
import grit.std.either.Traversal.sequence
import grit.turn.TurnCache

/** Why [[Kit.serve]], [[Kit.serveMachine]], [[Kit.catchUp]], [[Kit.runOnce]], [[Kit.console]], [[Kit.cacheReport]], [[Kit.runReport]] or
  * [[Kit.find]] could not run, or stopped.
  */
enum KitFailure {

  /** The environment names no usable database, or a key the deployment needs. */
  case Unconfigured(refusal: SecretsRefusal)

  /** Edge `edge` would not open, or stopped partway. */
  case Edge(edge: EdgeName, refusal: EdgeRefusal)

  /** The engine would not open: the database failed, or, for all but [[Kit.console]], which
    * attaches, another grit holds the database's engine (never attached to by a served edge:
    * two processes would each post the same replies); `why` says which, for a person.
    */
  case Engine(why: String)

  /** The database could not be read or swept partway through a catch-up. */
  case Store(why: String)

  /** Runs [[Kit.runOnce]] was asked for that the deployment cannot run, and why. */
  case Unrunnable(why: String)

  /** The deployment hosts no repository on `machine`, or `machine` is its engine's: a machine's
    * executor would have nothing to run ([[Kit.serveMachine]]).
    */
  case NothingHosted(machine: MachineName)

  /** [[Kit.serve]] runs the engine, and this process is on another machine of a deployment
    * declaring several.
    */
  case NotEngineMachine(machine: MachineName, engine: MachineName)

  /** The deployment hosts `repository` on this machine, and its clones hold none of it. */
  case Uncloned(repository: Repository, machine: MachineName)

  /** A clone is not ready for runs ([[LocalEdge.ready]]): `why`. */
  case CloneUnready(repository: Repository, why: String)

  /** A machine's executor would not open ([[Kit.serveMachine]]). */
  case Refused(why: ExecutorRefused)

  /** This machine's admissions could not be opened ([[Launch.admitting]]): `why`. */
  case Capacities(why: String)

  def message: String = this match {
    case Unconfigured(refusal) => refusal.message
    case Edge(edge, refusal) => s"${EdgeName.value(edge)}: ${refusal.message}"
    case Engine(why) => why
    case Store(why) => why
    case Unrunnable(why) => why
    case NothingHosted(machine) =>
      s"the deployment hosts no repository on the machine ${MachineName.value(machine)}, " +
        "or it is the engine's own: nothing would run there"
    case NotEngineMachine(machine, engine) =>
      s"this is the machine ${MachineName.value(machine)}; the deployment's engine runs on " +
        s"${MachineName.value(engine)}: serve there, or run grit machine here"
    case Uncloned(repository, machine) =>
      s"the deployment hosts ${repository.name} on this machine, ${MachineName.value(machine)}, " +
        s"and it holds no clone of it: declare one in ${MachineClones.RepositoriesVar} or " +
        MachineClones.OwnedVar
    case CloneUnready(repository, why) => s"${repository.name}: $why"
    case Refused(why) => why.message
    case Capacities(why) => s"this machine's admissions could not be opened: $why"
  }
}

/** The kit's entry: a [[Deployment]] run beside its engine (ADR 0021). */
object Kit {

  /** How often the edges are asked to post finished turns' replies: 500 ms. */
  val DeliverEvery: scala.concurrent.duration.FiniteDuration =
    scala.concurrent.duration.DurationInt(500).millis

  /** How often [[serve]] picks heard messages for a deployment's review, between deliveries:
    * a minute.
    */
  val PickEvery: scala.concurrent.duration.FiniteDuration =
    scala.concurrent.duration.DurationInt(1).minute

  /** The logger [[serve]] and [[catchUp]] write each finished turn's line to: `grit.turn`. */
  val TurnLog: String = "grit.turn"

  /** How long the shutdown hook holds the process open for the edges and the engine to close:
    * 45 s, over the engine's own 30 s wait for running turns.
    */
  val ClosedWithin: scala.concurrent.duration.FiniteDuration =
    scala.concurrent.duration.DurationInt(45).seconds

  /** How long [[serve]] first waits before taking a lost lock again: 1 s, doubling after each
    * refusal up to [[ReopenAtMost]].
    */
  val ReopenFrom: FiniteDuration = scala.concurrent.duration.DurationInt(1).second

  /** The longest [[serve]] waits between tries to take a lost lock again: 30 s. */
  val ReopenAtMost: FiniteDuration = scala.concurrent.duration.DurationInt(30).seconds

  /** Serves `deployment`: its engine over the database `env` names, and each of its edges,
    * blocking the calling thread until the process is stopped. It installs a shutdown hook
    * that stops serving, closes each edge, then the engine (which waits up to 30 s for running
    * turns), holding the process open [[ClosedWithin]] for them. Refused before the engine
    * opens when a secret or an edge's variable is missing, or when this process is not on the
    * engine's machine of a deployment declaring several ([[KitFailure.NotEngineMachine]]), or
    * when a repository it hosts there has no clone here ready ([[cloned]]); an
    * edge refusing to open closes those already opened. Each repository it hosts on the engine's machine
    * ([[Deployment.hostedOn]]) is served at its place by an edge of its own, a coding child's run in its own working copy, pushing as its clone's pull requests say
    * ([[grit.kit.deployment.PullRequests]]). Once the engine opens, and before any edge does, what the deployment's
    * identities no longer trust is ended ([[Engine.untrust]]); its edges open before any of its
    * workflows runs ([[opened]]). Each finished turn is logged in one line at INFO under [[TurnLog]].
    * Each time the engine opens, the live workflows on a turns queue no declared machine has
    * are logged at WARN ([[Engine.stranded]]).
    * This machine's capacity is admitted to builds started outside grit while it runs
    * ([[Launch.serving]]).
    * When `deployment` declares a review, heard messages are picked for it every
    * [[PickEvery]]; a round the database fails is logged as a warning and run again next time.
    * Each edge that is an attester the deployment trusts is asked for a look once its edges
    * open and every [[Attesting.Every]] after; what it reports is logged as [[reported]] says.
    * When the engine stops by losing its lock ([[grit.dbos.engine.StoppedBy.LockLost]]) and
    * not by a stop, its edges are closed, then the engine, and the lock is tried again after
    * [[ReopenFrom]], doubling to [[ReopenAtMost]], until it is free; the engine and its edges
    * then open as at the start, each step logged under `grit.serve`. A lock another process
    * holds is waited out, never run beside. A refusal waiting cannot cure (an edge refusing, a
    * compartment dropped) ends serving with it.
    */
  def serve(deployment: Deployment, env: Map[String, String]): Either[KitFailure, Unit] =
    preflight(deployment, env, deployment.edges.toList.map(e => (e.name, e.needs))) match {
      case Left(failure) => Left(failure)
      case Right(secrets) =>
        untilShutdown((clock, stopped) => serving(deployment, secrets, env, clock, stopped))
    }

  /** Runs `deployment`'s workflows for this process's machine ([[Secrets.machine]]) on the
    * database `env` names, blocking until the process is stopped: its [[Executor]], each
    * repository it hosts on that machine served by
    * an edge of its own, then all its workflow bodies launched, unswept ([[opened]]); no other
    * edge, sweep or delivery; this machine's capacity admitted to builds started outside grit as
    * [[serve]] serves it. Stopped by its lock's loss or a new engine start, it closes and
    * opens again as [[serve]] does after a lost lock, recovering its runs. Refused before
    * anything runs: as [[serve]] is by a secret; [[KitFailure.NothingHosted]] when the
    * deployment hosts nothing on this machine, or it is its engine's; as [[serve]] is by a
    * clone; or as [[Executor.open]] refuses.
    */
  def serveMachine(deployment: Deployment, env: Map[String, String]): Either[KitFailure, Unit] =
    // A hosted repository's edge declares no variable: the token its served runs push with is
    // read at its open, which refuses it unset, since `needs` names an edge's own variables
    // and the token is its clone's.
    preflight(deployment, env, Nil)
      .flatMap(secrets => hosting(deployment, secrets.machine).map(_ => secrets))
      .flatMap(secrets =>
        untilShutdown((clock, stopped) =>
          servingMachine(deployment, secrets, secrets.machine, env, clock, stopped)
        )
      )

  /** [[KitFailure.NothingHosted]] when `deployment` hosts nothing on `machine`, or `machine` is
    * the engine's.
    */
  private def hosting(deployment: Deployment, machine: MachineName): Either[KitFailure, Unit] =
    Either.cond(
      machine != deployment.machines.engine && deployment.hostedOn(machine).nonEmpty,
      (),
      KitFailure.NothingHosted(machine)
    )

  /** `run` over this process's clock and a latch the process's stop counts down, its shutdown
    * hook holding the JVM open up to [[ClosedWithin]] until `run` returns.
    */
  private def untilShutdown(
      run: (Clock^, CountDownLatch) => Either[KitFailure, Unit]
  ): Either[KitFailure, Unit] = {
    val stopped = new CountDownLatch(1)
    val closed = new CountDownLatch(1)
    // On ctrl-c or SIGTERM: stop serving, then hold the JVM open until the edges and the
    // engine are closed.
    Runtime.getRuntime.addShutdownHook(Thread.ofPlatform().unstarted { () =>
      stopped.countDown()
      val _ = closed.await(ClosedWithin.toMillis, TimeUnit.MILLISECONDS)
    })
    // The process's own time, read here at the serving loop's root and passed down.
    val clock: Clock^ = Clock.system() // clock-check: the composition root of a serving process
    try run(clock, stopped)
    finally closed.countDown()
  }

  /** [[serve]] after its preflight and without its shutdown hook, over `secrets`, until
    * `stopped` is counted down: `Right` once stopped; refused as [[serve]] is.
    */
  private[grit] def serving(
      deployment: Deployment,
      secrets: Secrets,
      env: Map[String, String],
      clock: Clock^,
      stopped: CountDownLatch
  ): Either[KitFailure, Unit] = {
    val log = org.slf4j.LoggerFactory.getLogger("grit.serve")
    val turns = org.slf4j.LoggerFactory.getLogger(TurnLog)
    val engine = deployment.machines.engine
    if (deployment.machines.all.size > 1 && secrets.machine != engine)
      Left(KitFailure.NotEngineMachine(secrets.machine, engine))
    else
      cloned(deployment, secrets.clones, engine, Redaction.of(env)).flatMap(hosted =>
        Launch.serving(secrets, engine, env, clock, log) { admissions =>
          reopened(
            stopped,
            log,
            _ == StoppedBy.LockLost,
            _ => "engine lock lost: edges and engine closed; taking the lock again"
          ) { again =>
            life(
              deployment,
              hosted,
              secrets,
              env,
              clock,
              stopped,
              again,
              log,
              turns,
              admissions
            ) match {
              case Left(u: Unopened) =>
                Left(
                  Refusal(
                    failed(u, clock),
                    u match {
                      case Unopened.Lock(why) => Some(why.logged(clock.now()))
                      case _ => None
                    }
                  )
                )
              case Left(KitFailure.Store(why)) => Left(Refusal(KitFailure.Store(why), Some(why)))
              case Left(f: KitFailure) => Left(Refusal(f, None))
              case Right(by) => Right(by)
            }
          }
        }
      )
  }

  /** [[serveMachine]] after its checks and without its shutdown hook, over `secrets`, until
    * `stopped` is counted down, its executor opened as grit at `build`: `Right` once stopped;
    * refused as [[serveMachine]] is.
    */
  private[grit] def servingMachine(
      deployment: Deployment,
      secrets: Secrets,
      machine: MachineName,
      env: Map[String, String],
      clock: Clock^,
      stopped: CountDownLatch,
      build: Build = Build.current
  ): Either[KitFailure, Unit] = {
    val log = org.slf4j.LoggerFactory.getLogger("grit.serve")
    val turns = org.slf4j.LoggerFactory.getLogger(TurnLog)
    val named = MachineName.value(machine)
    hosting(deployment, machine)
      .flatMap(_ => cloned(deployment, secrets.clones, machine, Redaction.of(env)))
      .flatMap(hosted =>
        Launch.serving(secrets, machine, env, clock, log) { admissions =>
          reopened(
            stopped,
            log,
            by => by == StoppedBy.LockLost || by == StoppedBy.NewEngine,
            {
              case StoppedBy.NewEngine =>
                s"the engine started again: machine $named's edges and executor closed; opening again"
              case _ =>
                s"machine $named's lock lost: its edges and executor closed; taking the lock again"
            }
          ) { again =>
            machineLife(
              deployment,
              hosted,
              secrets,
              machine,
              env,
              clock,
              stopped,
              again,
              build,
              log,
              turns,
              admissions
            ) match {
              case Left(r: ExecutorRefused) =>
                Left(
                  Refusal(
                    KitFailure.Refused(r),
                    r match {
                      case ExecutorRefused.Lock(NotTaken.Held(_) | NotTaken.HeldUnnamed) =>
                        Some("held by another process")
                      case ExecutorRefused.Lock(why) => Some(why.logged(clock.now()))
                      case _ => None
                    }
                  )
                )
              case Left(f: KitFailure) => Left(Refusal(f, None))
              case Right(by) => Right(by)
            }
          }
        }
      )
  }

  /** Why one life of a serving process did not open: `failure`, as a person reads it, and
    * `waited`, the line logged while it is waited out, when waiting may cure it.
    */
  private final case class Refusal(failure: KitFailure, waited: Option[String])

  /** Lives served one after another, `lives(false)` first, then `lives(true)` after each that
    * ended with a stop `again` names while `stopped` is not counted down, that stop logged to
    * `log` as `said` says: the first refused as `lives` refuses; a later one tried after
    * [[ReopenFrom]], the wait doubling up to [[ReopenAtMost]] while it is refused in a way
    * waiting may cure or throws, each try logged, and ended by a refusal waiting cannot cure.
    * `Right` once stopped.
    */
  private def reopened(
      stopped: CountDownLatch,
      log: org.slf4j.Logger,
      again: StoppedBy => Boolean,
      said: StoppedBy => String
  )(lives: Boolean => Either[Refusal, Option[StoppedBy]]): Either[KitFailure, Unit] = {
    // Whether a life that ended with `by` is served again.
    def lost(by: Option[StoppedBy]): Boolean = {
      val reopens = by.exists(again) && stopped.getCount > 0
      if (reopens) by.foreach(b => log.warn(said(b)))
      reopens
    }
    @scala.annotation.tailrec
    def reopening(wait: FiniteDuration): Either[KitFailure, Unit] =
      if (stopped.await(wait.toMillis, TimeUnit.MILLISECONDS)) Right(())
      else {
        val next = (wait * 2).min(ReopenAtMost)
        val tried: Either[(String, Option[Throwable]), Either[KitFailure, Option[StoppedBy]]] =
          try
            lives(true) match {
              case Left(Refusal(_, Some(why))) => Left((why, None))
              case Left(Refusal(failure, None)) => Right(Left(failure))
              case Right(by) => Right(Right(by))
            }
          catch { case NonFatal(e) => Left((e.toString, Some(e))) }
        tried match {
          case Left((why, cause)) =>
            val line = s"not reopened, trying again in $next: $why"
            cause.fold(log.warn(line))(e => log.warn(line, e))
            reopening(next)
          case Right(Left(failure)) => Left(failure)
          case Right(Right(by)) => if (lost(by)) reopening(ReopenFrom) else Right(())
        }
      }
    lives(false) match {
      case Left(refusal) => Left(refusal.failure)
      case Right(by) => if (lost(by)) reopening(ReopenFrom) else Right(())
    }
  }

  /** `why` as the failure a person reads, a refused engine saying by `clock` when it was last
    * seen held.
    */
  private def failed(why: Unopened | KitFailure, clock: Clock^): KitFailure = why match {
    case u: Unopened => KitFailure.Engine(u.message(clock.now()))
    case f: KitFailure => f
  }

  /** One engine's serving: `deployment`'s engine opened, then its edges and `hosted`'s, delivering until
    * `stopped` is counted down or the engine stops; then the edges closed, then the engine.
    * What stopped the engine before this closed it; `None` when `stopped` ended it. When
    * `again`, its opening is logged as a reopening.
    */
  private def life(
      deployment: Deployment,
      hosted: Vector[(Deployment.Hosted, HeldClone)],
      secrets: Secrets,
      env: Map[String, String],
      clock: Clock^,
      stopped: CountDownLatch,
      again: Boolean,
      log: org.slf4j.Logger,
      turns: org.slf4j.Logger,
      admissions: Admissions^
  ): Either[Unopened | KitFailure, Option[StoppedBy]] =
    trusted(deployment, secrets, clock) match {
      case Left(why) => Left(why)
      case Right(engine) =>
        try {
          // Work a machine no longer declared would run waits there until it is declared again.
          engine.stranded() match {
            case Right(found) =>
              found.foreach(s =>
                log.warn(
                  s"stranded: ${s.workflows} live workflows on the queue ${s.queue}, " +
                    "which no declared machine has"
                )
              )
            case Left(e) => log.warn(s"stranded workflows not read: $e")
          }
          opened(
            engine,
            deployment,
            hosted,
            secrets,
            env,
            clock,
            said => turns.info(said),
            log,
            admissions
          ) match {
            case Left(failure) => Left(failure)
            case Right(opened) =>
              if (again) log.info("engine reopened after losing its lock: serving again")
              // Looks and pick rounds, each run between deliveries when due.
              val looking = cadence(Attesting.Every, clock)
              val picking = cadence(PickEvery, clock)
              try
                Serving.deliver(
                  opened,
                  () => stopped.getCount == 0 || engine.stoppedBy.nonEmpty,
                  () => looking().nonEmpty,
                  () => {
                    deployment.review.foreach { review =>
                      picking().foreach { now =>
                        Picking.round(
                          review,
                          engine.reviews,
                          engine.jot,
                          deployment.budget,
                          now
                        ) match {
                          case Left(e) => log.warn(s"review: nothing picked: $e")
                          case Right(0) => ()
                          case Right(n) => log.info(s"review: $n picked")
                        }
                      }
                    }
                    val _ = stopped.await(DeliverEvery.toMillis, TimeUnit.MILLISECONDS)
                  },
                  said => log.warn(said)
                )
              finally opened.close()
              Right(engine.stoppedBy)
          }
        } finally engine.close()
    }

  /** One executor's serving: `machine`'s [[Executor]] opened as grit at `build`, then
    * `hosted`'s edges and its workflows ([[opened]]), running until `stopped` is
    * counted down or the executor stops; then the edges closed, then the executor. What stopped
    * the executor before this closed it; `None` when `stopped` ended it. When `again`, its
    * opening is logged as a reopening.
    */
  private def machineLife(
      deployment: Deployment,
      hosted: Vector[(Deployment.Hosted, HeldClone)],
      secrets: Secrets,
      machine: MachineName,
      env: Map[String, String],
      clock: Clock^,
      stopped: CountDownLatch,
      again: Boolean,
      build: Build,
      log: org.slf4j.Logger,
      turns: org.slf4j.Logger,
      admissions: Admissions^
  ): Either[ExecutorRefused | KitFailure, Option[StoppedBy]] =
    Executor.open(
      secrets.database,
      machine,
      deployment.runsUnder,
      LocalMachine.identity(secrets.machine),
      deployment.budget,
      deployment.visibility,
      deployment.machines,
      clock,
      build
    ) match {
      case Left(refused) => Left(refused)
      case Right(executor) =>
        try
          opened(
            executor,
            deployment,
            hosted,
            secrets,
            env,
            clock,
            said => turns.info(said),
            log,
            admissions
          ) match {
            case Left(failure) => Left(failure)
            case Right(opened) =>
              val named = MachineName.value(machine)
              log.info(
                if (again) s"machine $named's executor reopened: running its workflows again"
                else s"machine $named's executor open: running its workflows"
              )
              try
                while (stopped.getCount > 0 && executor.stoppedBy.isEmpty) {
                  val _ = stopped.await(DeliverEvery.toMillis, TimeUnit.MILLISECONDS)
                }
              finally opened.close()
              Right(executor.stoppedBy)
          }
        finally executor.close()
    }

  /** On an [[Engine]], `deployment`'s edges opened on `engine` in order ([[Serving.open]]), then
    * one serving each of `hosted`'s repositories from its clone ([[cloned]] on the engine's
    * machine); on a machine's [[Executor]], only those (on that machine). Each is
    * over its stores and `engine`'s file area, and only then its workflows launched, each
    * finished turn's line told to `finished` ([[Launch.apply]]), and an engine swept
    * ([[Launch.swept]]): what DBOS starts at launch, a turn recovered
    * mid-round among it, finds every edge this process serves registered, so its calls to their
    * places are sent. An edge refusing to open is the failure: those opened are closed and
    * nothing is launched. Throws as [[Launch.apply]] does, having closed the edges. What the
    * spend so far is, and each edge's opening, is logged to `log` at INFO; each edge that is an
    * attester the deployment trusts reports to `log` as [[reported]] says.
    */
  private[grit] def opened(
      engine: Executes^,
      deployment: Deployment,
      hosted: Vector[(Deployment.Hosted, HeldClone)],
      secrets: Secrets,
      env: Map[String, String],
      clock: Clock^,
      finished: String => Unit,
      log: org.slf4j.Logger,
      admissions: Admissions^
  ): Either[KitFailure, Serving.Opened^] = {
    val files = Launch.fileArea(engine, deployment, secrets)
    val link: Link^{engine} = engine
    metered(link, deployment.budget, clock.now()).foreach(log.info)
    val report: Attesting.Report => Unit =
      reported(_, said => log.info(said), said => log.warn(said), said => log.error(said))
    val commands = link.commands(deployment.plugins)
    // The coding runs an edge starts, served wherever the deployment hosts their repositories.
    val spawns = link.spawns(
      deployment.subagents,
      deployment.hosted.map(_.work.repository).toSet,
      Spawning.delegated
    )
    // The edges first: DBOS runs what it recovers as soon as it launches, and a turn's call to a
    // place no live edge serves is answered as not served.
    Serving.open(
      // Its repositories' edges after its own: a hosted repository's child is served by them.
      // A repository held on another machine is served there, by that machine's process.
      (engine match {
        case _: Executor => repositoryEdges(hosted, deployment, secrets, admissions)
        case _ => deployment.edges ++ repositoryEdges(hosted, deployment, secrets, admissions)
      }).toList,
      edge =>
        stores(
          link,
          new Attesting(
            voucherOf(engine, deployment.identities, edge.attester),
            link.jot,
            report
          ),
          files,
          commands,
          spawns
        ),
      env,
      clock,
      said => log.info(said)
    ) match {
      case Left(failure) => Left(failure)
      case Right(opened) =>
        try {
          Launch.launched(
            engine,
            deployment,
            secrets,
            Launch.Run.Served,
            finished,
            files
          )
          engine match {
            case e: Engine => Launch.swept(e, deployment, files)
            case _ => ()
          }
        } catch {
          case e: Throwable =>
            opened.close()
            throw e
        }
        Right(opened)
    }
  }

  /** An edge serving each of `hosted`'s repositories from its clone ([[LocalEdge.served]]). */
  private def repositoryEdges(
      hosted: Vector[(Deployment.Hosted, HeldClone)],
      deployment: Deployment,
      secrets: Secrets,
      admissions: Admissions^
  ): Vector[ServedEdge^{admissions}] =
    hosted.map((h, c) => LocalEdge.served(h, c, deployment, secrets, admissions))

  /** Each repository `deployment` hosts on `machine` ([[Deployment.hostedOn]]), with its clone
    * among `clones`, made ready ([[LocalEdge.ready]]) with what git shows cleared by
    * `redaction`. Why not: the first of them `clones` lack ([[KitFailure.Uncloned]]), or whose
    * clone is not ready ([[KitFailure.CloneUnready]]).
    */
  private[grit] def cloned(
      deployment: Deployment,
      clones: MachineClones,
      machine: MachineName,
      redaction: Redaction
  ): Either[KitFailure, Vector[(Deployment.Hosted, HeldClone)]] =
    deployment
      .hostedOn(machine)
      .foldLeft[Either[KitFailure, Vector[(Deployment.Hosted, HeldClone)]]](Right(Vector.empty)) {
        (kept, h) =>
          kept.flatMap { made =>
            val repository = h.work.repository
            clones.of(repository) match {
              case None => Left(KitFailure.Uncloned(repository, machine))
              case Some(clone) =>
                LocalEdge
                  .ready(clone, redaction)
                  .map(c => made :+ (h, c))
                  .left
                  .map(KitFailure.CloneUnready(repository, _))
            }
          }
      }

  /** Opens `deployment`'s engine with no sweep of its own and `catchUp` over it; shows `say`
    * what it would hear from each source, estimated, with the label its conversations are
    * created at (as the engine's visibility labels the source's room), and, before asking, that a
    * label declared later does not relabel what it hears now; and that nothing caps a catch-up when
    * the estimate is more than today's cap leaves; hears it once `agree` accepts, sweeps
    * until nothing is left to close or ask, says what the day's recorded spend rose by, and
    * closes. Nothing is heard when `agree` declines or nothing is unheard. Refused as
    * [[serve]] is, before the engine opens; once it opens, what the deployment's identities no
    * longer trust is ended ([[Engine.untrust]]). Each finished turn is logged as [[serve]] logs it.
    */
  def catchUp(
      deployment: Deployment,
      catchUp: CatchUp,
      env: Map[String, String],
      agree: String => Boolean,
      say: String => Unit
  ): Either[KitFailure, Unit] =
    preflight(deployment, env, List((catchUp.name, catchUp.needs))) match {
      case Left(failure) => Left(failure)
      case Right(secrets) =>
        // The process's own time, read here at the catch-up's root and passed down.
        val clock: Clock^ = Clock.system() // clock-check: the composition root of a catch-up
        trusted(deployment, secrets, clock) match {
          case Left(why) => Left(failed(why, clock))
          case Right(engine) =>
            val turns = org.slf4j.LoggerFactory.getLogger(TurnLog)
            try {
              val files = Launch(
                engine,
                deployment,
                secrets,
                Launch.Run.Served,
                sweeping = false,
                said => turns.info(said)
              )
              val link: Link^{engine} = engine
              val log = org.slf4j.LoggerFactory.getLogger("grit.serve")
              CatchingUp.run(
                catchUp,
                stores(
                  link,
                  new Attesting(
                    voucherOf(engine, deployment.identities, catchUp.attester),
                    link.jot,
                    reported(
                      _,
                      said => log.info(said),
                      said => log.warn(said),
                      said => log.error(said)
                    )
                  ),
                  files,
                  link.commands(deployment.plugins),
                  // A catch-up hears what was missed; it starts no runs.
                  EdgeSpawns.Refusing
                ),
                env,
                deployment.budget,
                place => roomLabel(link, place),
                clock,
                () => spentToday(link, deployment.budget, clock.now()),
                () => engine.sweep(clock.now()).left.map(_.toString),
                () => engine.unfinished().left.map(_.toString),
                agree,
                say
              )
            } finally engine.close()
        }
    }

  /** What one of [[runOnce]]'s runs came to: its schedule's `key`, how it `ended` (`None` when
    * it had not ended within the wait), the last `reply` its job wrote (`None` when none), and
    * what the day's recorded spend rose by while it ran, in USD.
    */
  final case class Ran(
      key: ScheduleKey,
      ended: Option[Ending],
      reply: Option[String],
      spent: BigDecimal
  ) extends caps.Pure {

    /** `{key}: {ended} ({not ended}); {reply} ({no reply}); spent {cents}`. */
    def line: String =
      s"${ScheduleKey.value(key)}: ${ended.fold("not ended")(e => s"ended ${e.word}")}; " +
        s"${reply.getOrElse("no reply")}; spent ${Cost.cents(spent)}"
  }

  /** Opens `deployment`'s engine over the database `env` names, with no sweep and no edge,
    * says through `say` the database's endpoint (`database: host:port/name`), and once `agree`
    * accepts `what`, launches its workflows and runs `runs` one at a time, in order: each
    * declared as a schedule of `plugin` beside the deployment's own, its slot a once slot due
    * when it is reached (its own rule is not used), started by a pass of the clock edge, and
    * waited for, a pass made every [[OnceRuns.Every]], until it ends or `longest` passes (a
    * slot of the deployment's own that comes due meanwhile runs too). Says each [[Ran]]'s
    * line as it ends; a run not ended within `longest` finishes when the engine next opens.
    * Refused before the engine opens ([[KitFailure.Unrunnable]]) when `plugin` is not the
    * deployment's, a run's job is not `plugin`'s, a run's key is one the deployment declares,
    * or a run's clearance is none of `plugin`'s own schedules'; and as [[serve]] is refused.
    * Once it opens, refused while another process holds the database's engine, and when none
    * of `plugin`'s own schedules is stored there (the deployment has never been served on
    * that database). Nothing runs when `agree` declines.
    */
  def runOnce(
      deployment: Deployment,
      plugin: PluginName,
      runs: Vector[Declared[?]],
      what: String,
      longest: FiniteDuration,
      env: Map[String, String],
      agree: String => Boolean,
      say: String => Unit
  ): Either[KitFailure, Vector[Ran]] =
    OnceRuns.unrunnable(deployment, plugin, runs).map(KitFailure.Unrunnable(_)) match {
      case Some(refused) => Left(refused)
      case None =>
        preflight(deployment, env, Nil) match {
          case Left(failure) => Left(failure)
          case Right(secrets) =>
            // The process's own time, read here at the run's root and passed down.
            val clock: Clock^ = Clock.system() // clock-check: the composition root of once runs
            trusted(deployment, secrets, clock) match {
              case Left(why) => Left(failed(why, clock))
              case Right(engine) =>
                try {
                  OnceRuns.served(engine, deployment, plugin) match {
                    case Left(e) => Left(KitFailure.Store(s"the schedules are unread: $e"))
                    case Right(false) =>
                      Left(
                        KitFailure.Unrunnable(
                          s"the plugin ${PluginName.value(plugin)} has never been served on " +
                            s"${secrets.database.endpoint}: run grit serve on it first"
                        )
                      )
                    case Right(true) =>
                      say(s"database: ${secrets.database.endpoint}")
                      if (!agree(what)) Right(Vector.empty)
                      else {
                        val turns = org.slf4j.LoggerFactory.getLogger(TurnLog)
                        Launch(
                          engine,
                          deployment,
                          secrets,
                          Launch.Run.Served,
                          sweeping = false,
                          said => turns.info(said)
                        )
                        val edge = new ClockEdge(
                          engine.inbox,
                          engine.schedules,
                          engine.db,
                          engine.clock,
                          deployment.allJobs
                        )
                        runs.foldLeft[Either[KitFailure, Vector[Ran]]](Right(Vector.empty)) {
                          (acc, run) =>
                            acc.flatMap { done =>
                              val at = clock.now()
                              val dated = OnceRuns.dated(run, at)
                              val declared = deployment.declared :+ (Declarer.Plugin(plugin), dated)
                              (for {
                                before <- spentToday(engine, deployment.budget, at)
                                _ <- engine.jot
                                  .write(Subject.Public)(engine.schedules.declare(declared, at))
                                  .left
                                  .map(e => s"the run could not be declared: $e")
                                ended = OnceRuns.waited(
                                  engine,
                                  plugin,
                                  run.key,
                                  clock,
                                  at.plusMillis(longest.toMillis),
                                  () => { val _ = edge.tick() }
                                )
                                after <- spentToday(engine, deployment.budget, at)
                              } yield {
                                val ran = Ran(
                                  run.key,
                                  ended,
                                  OnceRuns.replied(engine, plugin, run.key, run.job.name, at),
                                  after - before
                                )
                                say(ran.line)
                                done :+ ran
                              }).left.map(KitFailure.Store(_))
                            }
                        }
                      }
                  }
                } finally engine.close()
            }
        }
    }

  /** A round asked for between deliveries, by `clock`: the time now when one is due (the first
    * at once, then each once `every` has passed since the last), `None` otherwise.
    */
  private[run] def cadence(every: FiniteDuration, clock: Clock^): () => Option[Instant] = {
    var next = Instant.EPOCH
    () => {
      val now = clock.now()
      Option.when(!now.isBefore(next)) {
        next = now.plusMillis(every.toMillis)
        now
      }
    }
  }

  /** Ends what `deployment`'s identities no longer support ([[Engine.untrust]]), logging each
    * change at info in the `grit.serve` log; and warns there when realms are trusted and no email
    * domain is claimed, so no account is linked to another by email. `Store` when the database
    * fails. Called through [[trusted]] by [[serve]] and [[catchUp]] alone, both built from the whole
    * deployment and every attester it trusts; a chat start ([[launch]]) never withdraws trust,
    * since a chat may be declared with fewer edges, and so trust fewer realms.
    */
  private def trusting(engine: Engine^, deployment: Deployment): Either[KitFailure, Unit] = {
    val log = org.slf4j.LoggerFactory.getLogger("grit.serve")
    trusted(engine.untrust, deployment.identities, said => log.info(said), said => log.warn(said))
  }

  /** [[trusting]] over `untrust`, saying its changes to `info` and its warning to `warn`. */
  private[run] def trusted(
      untrust: Identities => Either[StoreError, Vector[Linking]],
      identities: Identities,
      info: String => Unit,
      warn: String => Unit
  ): Either[KitFailure, Unit] = {
    if (identities.realms.nonEmpty && identities.domains.isEmpty) {
      val realms = identities.realms.toVector.map(r => s"${r.namespace}:${r.within}/").sorted
      warn(
        s"identity: realms are trusted (${realms.mkString(", ")}) but no email domain is " +
          "claimed, so no account is linked to another by email; each is its own person, and " +
          "membership still counts. Claim the deployment's domains (GRIT_CLAIMED_DOMAINS in " +
          "the reference deployment) to link them."
      )
    }
    untrust(identities) match {
      case Left(e) =>
        Left(KitFailure.Store(s"identity: what the deployment no longer trusts was not ended: $e"))
      case Right(changes) => Right(changes.foreach(l => info(s"identity: ${l.message}")))
    }
  }

  /** `engine` with `deployment`'s workflows launched, for a process that runs its own edge
    * (the chat), sweeping as `deployment` says, its finished turns not logged: a line on the
    * terminal would draw over the chat. It ends no attestation: a process that serves no
    * attester leaves what each attested standing ([[serve]] and [[catchUp]] end what the
    * deployment no longer trusts). Throws as [[Launch.apply]] does.
    */
  private[grit] def launch(
      engine: Engine^,
      deployment: Deployment,
      secrets: Secrets,
      run: Launch.Run
  ): Engine^{engine} = {
    val _ = Launch(engine, deployment, secrets, run, sweeping = true, _ => ())
    engine
  }

  /** The way to `deployment`'s engine over the database `secrets` names, for a process that
    * runs its own edge and screen. The engine's lock is taken now. Taken here, the opener
    * starts the engine, has `serving` serve through it, then launches the deployment's
    * workflows as [[launch]] does, the stub model waiting `stubDelay` before it answers, and each
    * model call printed as it goes and once answered when `announced` ([[Launch.Run]]); held by
    * another process, the opener attaches to that engine and has `serving` serve through it.
    * `serving` serves before any recovered turn runs, so a call to a place it registers is
    * served. A lock taken
    * here is held until the console opened closes, or until the process ends if `open` is never
    * called. It ends no attestation. [[KitFailure.Engine]] when the database cannot be reached.
    */
  def console(
      deployment: Deployment,
      secrets: Secrets,
      stubDelay: FiniteDuration,
      clock: Clock^,
      serving: Console.Edge^,
      announced: Boolean = false
  ): Either[KitFailure, Console.Opener^] = {
    val database = secrets.database
    val identity = LocalMachine.identity(secrets.machine)
    EngineLock.take(database) match {
      case Right(lock) =>
        Right(new Console.Opener {
          def runner: Console.Runner = Console.Runner.Here
          def open(): Either[String, Console^] =
            Engine.start(
              database,
              lock,
              deployment.runsUnder,
              identity,
              deployment.budget,
              deployment.visibility,
              deployment.machines,
              clock
            ) match {
              case Left(refused) => Left(refused.message(clock.now()))
              case Right(started) =>
                try {
                  // Its edge first: DBOS runs what it recovers as soon as it launches, and a
                  // turn's call to a place no live edge serves is answered as not served.
                  serving.serve(started)
                  Right(
                    launch(started, deployment, secrets, Launch.Run(announced, stubDelay.toMillis))
                  )
                } catch {
                  case e: Throwable =>
                    // DBOS's threads are non-daemon: an engine that is not handed on is closed.
                    started.close()
                    throw e
                }
            }
        })
      case Left(held @ (NotTaken.Held(_) | NotTaken.HeldUnnamed)) =>
        Right(new Console.Opener {
          def runner: Console.Runner = Console.Runner.Elsewhere(held.named)
          def open(): Either[String, Console^] = {
            val link =
              Link.attach(
                database,
                deployment.runsUnder,
                identity,
                deployment.budget,
                deployment.visibility,
                deployment.machines,
                clock
              )
            try {
              serving.serve(link)
              Right(link)
            } catch {
              case e: Throwable =>
                link.close()
                throw e
            }
          }
        })
      case Left(refused) => Left(KitFailure.Engine(refused.message(clock.now())))
    }
  }

  /** The cache report ([[CacheReport.lines]]) of `conversation` on the database `secrets`
    * names, read as `deployment`'s screen reads it, whether or not an engine runs there; it
    * never starts one. A turn whose steps cannot be read shows no carry and no times.
    * [[KitFailure.Engine]] when the database cannot be reached, or no engine has migrated it;
    * [[KitFailure.Store]] when a read fails, or a turn's steps do not read as this build's.
    */
  def cacheReport(
      deployment: Deployment,
      secrets: Secrets,
      conversation: ConversationId,
      clock: Clock^
  ): Either[KitFailure, Vector[String]] =
    attached(deployment, secrets, clock)(link =>
      readTurns(link, conversation).map(_.map(_._2)).map(CacheReport.lines(conversation, _))
    )

  /** The run report ([[RunReport.lines]]) of `conversation`, read as [[cacheReport]] reads it, with
    * its failures: a turn's rounds start when the step that asked each model call did, and a
    * `run` round whose next model call's start was not recorded shows `run wait: unknown`.
    * [[KitFailure.Engine]] when the database cannot be reached, or no engine has migrated it;
    * [[KitFailure.Store]] when a read fails, or a turn's steps do not read as this build's.
    */
  def runReport(
      deployment: Deployment,
      secrets: Secrets,
      conversation: ConversationId,
      clock: Clock^
  ): Either[KitFailure, Vector[String]] =
    attached(deployment, secrets, clock)(link =>
      readTurns(link, conversation)
        .map(
          _.map((entries: Vector[Entry], cache: TurnCache) =>
            RunReport.Turn.of(cache.turn.turnSeq, entries, cache.own)
          )
        )
        .map(RunReport.lines(conversation, _))
    )

  /** Each turn of `conversation`, oldest first, with the entries it recorded and its calls as the
    * provider's cache saw them; [[KitFailure.Engine]] when the database cannot be reached, or no
    * engine has migrated it, and [[KitFailure.Store]] when a read fails, or a turn's steps do not
    * read as this build's.
    */
  private def readTurns(
      link: Link^,
      conversation: ConversationId
  ): Either[KitFailure, Vector[(Vector[Entry], TurnCache)]] = {
    val subject = Subject.Conversation(conversation)
    link.db
      .read(subject)(paidTurns(link, conversation))
      .left
      .map(e => KitFailure.Store(s"the conversation is unread: $e"))
      .flatMap((read: PaidTurns) =>
        sequence(
          read.paid.map((turn: TurnRef, rows: Vector[UsageLedger.Row]) =>
            TurnCache
              .of(turn, link.steps(turn).map(_.record), rows)
              .map(cache => (read.entries.filter(_.turnSeq == turn.turnSeq), cache))
          )
        ).left.map(why => KitFailure.Store(s"a turn's steps are unread: $why"))
      )
  }

  /** Every turn `conversation` recorded, oldest first, with the entries each recorded and its
    * workflow's rows of the ledger.
    */
  private def paidTurns(link: Link^, conversation: ConversationId)(using
      Tx^
  ): Either[StoreError, PaidTurns] =
    for {
      entries <- link.entries.list(conversation)
      turns = entries
        .map(_.turnSeq)
        .distinct
        .sortBy(TurnSeq.value)
        .map(TurnRef(conversation, _))
      rows <- sequence(turns.map(t => link.ledger.of(t.workflowId)))
    } yield PaidTurns(entries, turns.zip(rows))

  /** A conversation's entries, and the rows of the ledger each of its turns paid. */
  private final case class PaidTurns(
      entries: Vector[Entry],
      paid: Vector[(TurnRef, Vector[UsageLedger.Row])]
  )

  /** The conversation `origin` names on the database `secrets` names, read as `deployment`'s
    * screen reads it, whether or not an engine runs there; `None` when it was never created. It
    * never starts an engine, and never creates the conversation. [[KitFailure.Engine]] when the
    * database cannot be reached, or no engine has migrated it; [[KitFailure.Store]] when the read
    * fails.
    */
  def find(
      deployment: Deployment,
      secrets: Secrets,
      origin: Origin,
      clock: Clock^
  ): Either[KitFailure, Option[ConversationId]] =
    attached(deployment, secrets, clock)(
      _.find(origin).left.map(e => KitFailure.Store(s"the conversation is unread: $e"))
    )

  /** `read` over a link attached to `deployment`'s database as its screen attaches, closed when
    * `read` returns; [[KitFailure.Engine]] when the link cannot be made.
    */
  private def attached[A](deployment: Deployment, secrets: Secrets, clock: Clock^)(
      read: Link^ => Either[KitFailure, A]
  ): Either[KitFailure, A] = {
    val made =
      try
        Right(
          Link.attach(
            secrets.database,
            deployment.runsUnder,
            LocalMachine.identity(secrets.machine),
            deployment.budget,
            deployment.visibility,
            deployment.machines,
            clock
          )
        )
      catch { case NonFatal(e) => Left(KitFailure.Engine(s"the database cannot be read: $e")) }
    made.flatMap { link =>
      try read(link)
      finally link.close()
    }
  }

  /** `deployment`'s secrets in `env`, once every variable each of `needs` names is set. */
  private[run] def preflight(
      deployment: Deployment,
      env: Map[String, String],
      needs: List[(EdgeName, Vector[grit.core.edge.Variable])]
  ): Either[KitFailure, Secrets] = {
    @scala.annotation.tailrec
    def unset(left: List[(EdgeName, Vector[grit.core.edge.Variable])]): Option[KitFailure] =
      left match {
        case Nil => None
        case (name, vars) :: rest =>
          EdgeRefusal.missing(vars, env) match {
            case Some(refusal) => Some(KitFailure.Edge(name, refusal))
            case None => unset(rest)
          }
      }
    Secrets
      .of(env, deployment, LocalMachine.hostName())
      .left
      .map(KitFailure.Unconfigured(_))
      .flatMap { secrets =>
        unset(needs).toLeft(secrets)
      }
  }

  /** `deployment`'s engine over `database`, held by this process on `machine` and opened with
    * `clock`, under the deployment's version, budget and visibility; it ends nothing. Refused
    * as [[Engine.open]] refuses: [[grit.dbos.engine.Unopened.Lock]] while another process holds
    * the database's engine.
    */
  private[grit] def open(
      database: DbConfig,
      deployment: Deployment,
      machine: MachineName,
      clock: Clock^
  ): Either[Unopened, Engine^] =
    Engine.open(
      database,
      deployment.runsUnder,
      LocalMachine.identity(machine),
      deployment.budget,
      deployment.visibility,
      deployment.machines,
      clock
    )

  /** [[open]] over `secrets`' database, with what `deployment`'s identities no longer trust
    * ended; refused as [[open]] is, or as [[trusting]] fails.
    */
  private def trusted(
      deployment: Deployment,
      secrets: Secrets,
      clock: Clock^
  ): Either[Unopened | KitFailure, Engine^] =
    open(secrets.database, deployment, secrets.machine, clock) match {
      case Left(refused) => Left(refused)
      case Right(engine) =>
        trusting(engine, deployment) match {
          case Left(failure) =>
            engine.close()
            Left(failure)
          case Right(()) => Right(engine)
        }
    }

  private def stores(
      link: Link^,
      attesting: Attesting^,
      files: Intake^,
      commands: PluginCommands^,
      spawns: EdgeSpawns^
  ): EdgeStores^{link, attesting, files, commands, spawns} =
    EdgeStores(
      link.inbox,
      link.administration,
      link.joins,
      link.principals,
      link.deliveries,
      link.spending,
      link.acknowledgements,
      link.reviews,
      link.origins,
      link.documentReviewsOf,
      link.jot,
      link,
      attesting,
      files,
      commands,
      link.sessions,
      link.watch,
      spawns
    )

  /** The voucher an edge attesting as `attester` records through: of [[trustOf]]'s realms and
    * domains.
    */
  private def voucherOf(
      engine: Executes^,
      identities: Identities,
      attester: Option[AttesterName]
  ): grit.core.store.Voucher = {
    val (realms, domains) = trustOf(identities, attester)
    engine.voucher(realms, domains)
  }

  /** What an edge attesting as `attester` records for: the realms `identities` trusts that
    * attester for, none when the edge attests nothing, and every domain `identities` claims.
    */
  private[run] def trustOf(
      identities: Identities,
      attester: Option[AttesterName]
  ): (Set[Realm], Set[Domain]) =
    (attester.fold(Set.empty[Realm])(identities.realmsOf), identities.domains)

  /** Tells the log what an edge's check or look reported: a change at `info`, a source that
    * could not be reached at `warn`, and an alarm at `error`, each line beginning `identity: `.
    */
  private[run] def reported(
      report: Attesting.Report,
      info: String => Unit,
      warn: String => Unit,
      error: String => Unit
  ): Unit = report match {
    case Attesting.Report.Changed(_) => info(s"identity: ${report.message}")
    case Attesting.Report.Unreached(_, _, _) => warn(s"identity: ${report.message}")
    case Attesting.Report.Overdue(_, _, _) => error(s"identity: ${report.message}")
  }

  /** What the log says of `budget` as `link`'s ledger stands at `now`: the cap, and, when
    * some of today's calls were not priced, that the cap counts them as nothing (a provider
    * that prices none is never capped). None with no cap.
    */
  private def metered(link: Link^, budget: Budget, now: Instant): Option[String] =
    budget.cap.map { cap =>
      val today = budget.today(now)
      val unpriced = link.db.read(Subject.Public)(link.spending.on(today)) match {
        case Right(spent) =>
          spent.cost match {
            case Cost.AtLeast(_) =>
              s"; today's recorded spend, ${spent.cost.written}, includes calls no provider priced, which the cap counts as nothing"
            case Cost.Exact(_) => ""
          }
        case Left(e) => s"; today's spend could not be read: $e"
      }
      meteredLine(cap, budget.zone, unpriced)
    }

  /** The line the log carries of a daily cap `cap` in `zone`, followed by `unpriced`: the cap
    * written in cents, and the midnight its days run from.
    */
  private[run] def meteredLine(cap: DailyCap, zone: ZoneId, unpriced: String): String =
    s"daily cap ${Cost.cents(cap.usd)}, days from midnight $zone$unpriced"

  /** The dollars `link`'s ledger recorded on the day `now` falls on in `budget`'s zone, a call
    * no provider priced counted as nothing.
    */
  /** The label in force for `room` ([[Tx.roomLabel]]), read in a transaction of its own. */
  private def roomLabel(link: Link^, room: Place): Either[String, Label] =
    link.db.read(Subject.Public)(Right(Tx.roomLabel(room))).left.map(_.toString)

  private def spentToday(link: Link^, budget: Budget, now: Instant): Either[String, BigDecimal] =
    link.db
      .read(Subject.Public)(link.spending.on(budget.today(now)))
      .left
      .map(e => s"today's spend could not be read: $e")
      .map(_.cost match {
        case Cost.Exact(usd) => usd
        case Cost.AtLeast(usd) => usd
      })

  /** The first day `since` falls on in `budget`'s zone. */
  private[run] def dayOf(since: Instant, budget: Budget): LocalDate =
    LocalDate.ofInstant(since, budget.zone)
}
