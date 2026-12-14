package grit.host.checkout

import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path, StandardOpenOption}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong, AtomicReference}
import java.util.concurrent.{CountDownLatch, TimeUnit}

import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*

import grit.core.clock.{Clock, Fresh}
import grit.core.host.{
  Admissions,
  Argv,
  CapacityHolder,
  CapacityStanding,
  HostError,
  NotAdmitted,
  RanOnce,
  RelPath,
  ResourceRequest,
  RunId,
  RunOutput,
  RunStatus,
  Runs,
  Workspace
}
import grit.core.place.Place
import grit.host.checkout.Checkout.attempt

/** [[Runs]] under `root` on this machine, each command started as [[LocalProcesses]] starts one
  * (the passed environment, `redaction` over what it shows), its output and errors in a file
  * under `.grit/runs` in the checkout, which git ignores, removed when the run is forgotten or
  * this is closed. A run [[once]] makes writes its output under `scratch` instead, outside the
  * checkout, removed before `once` returns. Its first start in the checkout kills, with what it
  * started, each run a process that ended without [[close]] left going, and removes its files.
  *
  * Each command first waits at most [[Admissions.Within]] to be admitted for its request
  * ([[LocalResourceRequests.at]]), as `CapacityHolder.of(<argv, redacted>, at)`, and holds it until it
  * ends. All see `GRIT_ADMITTED=1`; an admitted one also `GRIT_ADMITTED_CPUS`,
  * [[Admission.cores]].
  */
final class LocalRuns private[checkout] (
    root: Path,
    environment: Map[String, String],
    redaction: Redaction,
    clock: Clock^,
    fresh: Fresh^,
    admissions: Admissions^,
    at: Place,
    within: FiniteDuration,
    scratch: Path
) extends Runs
    with AutoCloseable {
  import LocalRuns.*

  def this(
      root: Path,
      environment: Map[String, String],
      redaction: Redaction,
      clock: Clock^,
      fresh: Fresh^,
      admissions: Admissions^,
      at: Place
  ) = this(
    root,
    environment,
    redaction,
    clock,
    fresh,
    admissions,
    at,
    Admissions.Within,
    LocalRuns.Scratch
  )

  private val processes = new LocalProcesses(root, environment, redaction)
  private val runs = root.resolve(Dir)

  /** This process's [[LocalTree.ownPrefix]] then a fresh id: what its directory and lock under
    * [[Dir]] are named.
    */
  private val stem = s"${LocalTree.ownPrefix}${RunId.of(fresh.nonce()).written}"
  private val own = runs.resolve(stem)
  private val lock = runs.resolve(s"$stem.lock")
  private val away = awayOf(scratch, stem)

  /** Its runs by id, the one started first first. Only ever read or changed under this
    * object's lock.
    */
  private val kept = new java.util.LinkedHashMap[RunId, Entry]()

  /** The lock file's channel, holding its lock, once the first start has opened it. */
  private val held = new AtomicReference[Option[FileChannel]](None)

  def start(
      argv: Argv,
      timeout: FiniteDuration,
      wait: FiniteDuration
  ): Either[HostError, (id: RunId, status: RunStatus)] =
    LocalResourceRequests
      .at(root)
      .flatMap(requests => begun(argv, timeout.min(Runs.Longest), requests.requestOf(argv), own))
      .flatMap { (id, entry) =>
        val _ = waited(entry, wait)
        val status = statusOf(id, entry)
        forgetting()
        status.map(s => (id = id, status = s))
      }

  def once(argv: Argv, timeout: FiniteDuration, wait: FiniteDuration): Either[HostError, RanOnce] =
    LocalResourceRequests
      .at(root)
      .flatMap(requests => begun(argv, timeout.min(Runs.Longest), requests.requestOf(argv), away))
      .flatMap { (id, entry) =>
        if (!waited(entry, wait)) {
          ended(entry)
          val _ = waited(entry, Closing)
        }
        val ran = ranOnce(entry)
        forget(id, entry)
        ran
      }

  def tail(id: RunId, wait: FiniteDuration): Either[HostError, (argv: Argv, status: RunStatus)] =
    found(id).flatMap { entry =>
      val _ = waited(entry, wait)
      statusOf(id, entry).map(s => (argv = entry.argv, status = s))
    }

  def stop(id: RunId): Either[HostError, (argv: Argv, status: RunStatus)] =
    found(id).flatMap { entry =>
      ended(entry)
      statusOf(id, entry).map(s => (argv = entry.argv, status = s))
    }

  /** Kills every run still going and drops every one waiting, its hold closed, removes every
    * run's files, and lets go of the lock.
    */
  def close(): Unit = {
    val entries = synchronized {
      val all = kept.values.asScala.toVector
      kept.clear()
      all
    }
    entries.foreach(ended)
    entries.foreach(e => { val _ = e.done.await(Closing.toMillis, TimeUnit.MILLISECONDS) })
    held.getAndSet(None).foreach { channel =>
      val _ = LocalTree.removed(own)
      val _ = LocalTree.removed(away)
      channel.close()
      val _ = attempt(Files.deleteIfExists(lock))
    }
  }

  /** `argv` kept under a fresh id, its output written in `dir`: started at once, its watcher
    * started, with no `request`; else waiting to be admitted on a thread of its own, which starts
    * it once admitted. `Busy` when [[Runs.Most]] are going or waiting; `Unadmitted` when the
    * admissions cannot be read.
    */
  private def begun(
      argv: Argv,
      timeout: FiniteDuration,
      request: Option[ResourceRequest],
      dir: Path
  ): Either[HostError, (RunId, Entry)] = {
    val queued = request.fold(Right(None))(r =>
      admissions.standing match {
        case Left(why) => Left(HostError.Unadmitted(NotAdmitted.Unavailable(why)))
        case Right(standing) => Right(Some((standing.allocatable.cut(r), standing.totals)))
      }
    )
    queued.flatMap { queued =>
      synchronized {
        opened(dir).flatMap { _ =>
          if (kept.values.asScala.count(_.live) >= Runs.Most) Left(HostError.Busy(Runs.Most))
          else {
            val id = unused()
            val out = dir.resolve(s"${id.written}.out")
            val pid = own.resolve(s"${id.written}.pid")
            queued match {
              case None =>
                launched(argv, out, pid, Admitted).map { started =>
                  val entry = new Entry(argv, clock.millis(), timeout, out, pid, started)
                  val _ = kept.put(id, entry)
                  watch(entry)
                  (id, entry)
                }
              case Some((r, totals)) =>
                attempt(Files.writeString(out, "")).map { _ =>
                  val holder = CapacityHolder.of(redaction(argv.written), at)
                  val entry =
                    new Entry(argv, clock.millis(), timeout, out, pid, Stage.Queued(r, totals))
                  // Its use of `admissions` and this ends as the thread does: when the process
                  // it starts ends, or once it is refused or dropped, which `close` brings about
                  // and waits for.
                  val admitting = Thread.ofVirtual().unstarted { () =>
                    admissions.admitted(r, holder, within) { admission =>
                      val cores = admission.cores.toString
                      admittedRun(entry, Admitted + ("GRIT_ADMITTED_CPUS" -> cores))
                    } match {
                      case Left(why) => refused(entry, why)
                      case Right(_) => ()
                    }
                    entry.done.countDown()
                  }
                  entry.admitting.set(Some(admitting))
                  val _ = kept.put(id, entry)
                  admitting.start()
                  (id, entry)
                }
            }
          }
        }
      }
    }
  }

  /** `entry`, admitted, started and watched until it ends; nothing when it was dropped first. */
  private def admittedRun(entry: Entry, added: Map[String, String]): Unit = {
    val started = synchronized {
      entry.stage.get match {
        case Stage.Queued(_, _) =>
          launched(entry.argv, entry.out, entry.pid, added) match {
            case Right(s) =>
              entry.stage.set(s)
              Some(s.process)
            case Left(e) =>
              entry.stage.set(Stage.Refused(e))
              None
          }
        case _ => None
      }
    }
    started.foreach(watched(entry, _))
  }

  /** `entry`, still waiting, refused admission as `why`. */
  private def refused(entry: Entry, why: NotAdmitted): Unit = synchronized {
    entry.stage.get match {
      case Stage.Queued(_, _) => entry.stage.set(Stage.Refused(HostError.Unadmitted(why)))
      case _ => ()
    }
  }

  /** `entry` ended: dropped, its thread interrupted, while waiting; killed, as stopped, while
    * going.
    */
  private def ended(entry: Entry): Unit = {
    val going = synchronized {
      entry.stage.get match {
        case Stage.Queued(_, _) =>
          entry.stage.set(Stage.Dropped)
          entry.admitting.get.foreach(_.interrupt())
          None
        case Stage.Started(process, from) if process.isAlive =>
          val _ = entry.stopped.compareAndSet(-1L, clock.millis() - from)
          Some(process)
        case _ => None
      }
    }
    going.foreach(LocalProcesses.kill)
  }

  /** `argv` started with `added` in its environment, its pid recorded in `pid`. */
  private def launched(
      argv: Argv,
      out: Path,
      pid: Path,
      added: Map[String, String]
  ): Either[HostError, Stage.Started] =
    processes.writing(argv, RelPath.Root, out, added).flatMap { process =>
      attempt(Files.writeString(pid, recorded(process.toHandle))) match {
        case Left(failed) =>
          LocalProcesses.kill(process)
          Left(failed)
        case Right(_) => Right(Stage.Started(process, clock.millis()))
      }
    }

  /** The lock taken, when this has none yet: `.grit/runs` made, with a `.gitignore` of `*`,
    * what earlier processes left swept, and this one's directory made; and `dir`, where a run's
    * output goes, made, readable by this user alone, when it is not this one's directory.
    */
  private def opened(dir: Path): Either[HostError, Unit] =
    locked().flatMap(_ =>
      if (dir == own || Files.isDirectory(dir)) Right(())
      else
        attempt {
          val _ = Files.createDirectories(
            dir,
            PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwx------"))
          )
        }
    )

  /** The lock taken, when this has none yet, as [[opened]] says. */
  private def locked(): Either[HostError, Unit] =
    if (held.get.nonEmpty) Right(())
    else
      attempt {
        Files.createDirectories(runs)
        val ignore = runs.resolve(".gitignore")
        if (!Files.exists(ignore)) { val _ = Files.writeString(ignore, "*\n") }
        swept()
        val channel = FileChannel.open(lock, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
        Option(channel.tryLock()) match {
          case None =>
            channel.close()
            throw new java.io.IOException(s"$lock is held by another process")
          case Some(_) =>
            Files.createDirectories(own)
            held.set(Some(channel))
        }
      }

  /** Every other process's lock under [[Dir]] that no process holds, freed, the runs it recorded
    * killed first; and every directory without a lock but this process's own, removed.
    */
  private def swept(): Unit = {
    val mine = LocalTree.ownPrefix
    val entries = {
      val listing = Files.list(runs)
      try listing.iterator.asScala.toVector
      finally listing.close()
    }
    val others = entries.filterNot(_.getFileName.toString.startsWith(mine))
    // A process's runs made once may have left their output under `scratch` as it ended.
    def gone(dir: Path): Unit = {
      val _ = LocalTree.removed(awayOf(scratch, dir.getFileName.toString))
    }
    others
      .filter(_.getFileName.toString.endsWith(".lock"))
      .foreach(l => { val _ = LocalTree.free(l)(d => { killedRecorded(d); gone(d) }) })
    others
      .filter(d =>
        Files.isDirectory(d) && !Files.exists(d.resolveSibling(s"${d.getFileName}.lock"))
      )
      .foreach(d => { val _ = LocalTree.removed(d); gone(d) })
  }

  /** The run `id`, or `Gone`. */
  private def found(id: RunId): Either[HostError, Entry] =
    synchronized(Option(kept.get(id))).toRight(HostError.Gone(id))

  /** How the run `entry`, kept as `id`, stands; `TooLarge`, and it forgotten, when its output
    * passed [[Workspace.MaxFileBytes]].
    */
  private def statusOf(id: RunId, entry: Entry): Either[HostError, RunStatus] =
    entry.stage.get match {
      case Stage.Queued(request, totals) =>
        val now = admissions.standing.map(_.totals).getOrElse(totals)
        Right(RunStatus.Queued(request, (clock.millis() - entry.requested).millis, now))
      case Stage.Refused(error) =>
        forget(id, entry)
        Left(error)
      case Stage.Dropped => output(entry).map(RunStatus.Stopped(Duration.Zero, _))
      case Stage.Started(process, from) =>
        attempt(Files.size(entry.out)).flatMap { bytes =>
          if (entry.overflowed.get || bytes > Workspace.MaxFileBytes) {
            forget(id, entry)
            written(entry.out).flatMap(at =>
              Left(HostError.TooLarge(at, bytes, Workspace.MaxFileBytes))
            )
          } else
            output(entry).map { out =>
              val stoppedAfter = entry.stopped.get
              if (process.isAlive)
                RunStatus.Going((clock.millis() - from).millis, entry.timeout, out)
              else if (stoppedAfter >= 0) RunStatus.Stopped(stoppedAfter.millis, out)
              else if (entry.timedOut.get) RunStatus.TimedOut(entry.timeout, out)
              else RunStatus.Ended(process.exitValue(), out)
            }
        }
    }

  /** `entry`'s output so far, cleared by `redaction`, which keeps its lines. */
  private def output(entry: Entry): Either[HostError, RunOutput] =
    written(entry.out).flatMap(at =>
      attempt(LocalProcesses.tail(entry.out)).map(text => RunOutput(redaction(text), at))
    )

  /** How `entry`, made [[once]] and no longer going or waiting, came out. */
  private def ranOnce(entry: Entry): Either[HostError, RanOnce] =
    entry.stage.get match {
      case Stage.Queued(_, _) | Stage.Dropped => Right(RanOnce.Unstarted)
      case Stage.Refused(error) => Left(error)
      case Stage.Started(process, _) =>
        attempt(Files.size(entry.out)).flatMap { bytes =>
          if (entry.overflowed.get || bytes > Workspace.MaxFileBytes) Left(Runs.Overflowed)
          else
            attempt(LocalProcesses.tail(entry.out)).map { raw =>
              val text = redaction(raw)
              if (entry.stopped.get >= 0) RanOnce.Stopped(text)
              else if (entry.timedOut.get) RanOnce.TimedOut(entry.timeout, text)
              else RanOnce.Ended(process.exitValue(), text)
            }
        }
    }

  /** `file` as a path in the checkout. */
  private def written(file: Path): Either[HostError, RelPath] =
    RelPath.of(root.relativize(file).toString).left.map(e => HostError.Failed(e.message))

  /** The ended runs past [[Runs.MostEnded]] forgotten, the one started first first. */
  private def forgetting(): Unit = {
    val past = synchronized {
      val over = kept.asScala.toVector.filterNot((_, e) => e.live)
      over.take((over.size - Runs.MostEnded).max(0))
    }
    past.foreach((id, e) => forget(id, e))
  }

  /** `entry` no longer kept as `id`: killed when it is going, dropped when it is waiting, its
    * files removed.
    */
  private def forget(id: RunId, entry: Entry): Unit = {
    val _ = synchronized(kept.remove(id))
    ended(entry)
    val _ = attempt(Files.deleteIfExists(entry.out))
    val _ = attempt(Files.deleteIfExists(entry.pid))
  }

  @tailrec private def unused(): RunId = {
    val id = RunId.of(fresh.nonce())
    if (kept.containsKey(id)) unused() else id
  }
}

object LocalRuns {

  /** `.grit/runs`: where a checkout's runs keep their files. */
  val Dir: String = ".grit/runs"

  /** The system's temporary directory: what [[LocalRuns]] takes as its `scratch`. */
  private[checkout] def Scratch: Path = Path.of(System.getProperty("java.io.tmpdir"))

  /** Where the runs of the process whose directory under [[Dir]] is `stem` keep, under
    * `scratch`, the output of a run made once.
    */
  private def awayOf(scratch: Path, stem: String): Path = scratch.resolve(s"grit-runs-$stem")

  /** 250 ms: how often a run's watcher looks at the size of its output. */
  val Poll: FiniteDuration = 250.millis

  /** A run kept: what it runs, when it was asked for by the runs' clock, its timeout, its files,
    * its stage, and how it was killed: by [[LocalRuns.stop]] (after how many milliseconds, -1
    * until then), at its timeout, or for its output's size.
    */
  private final class Entry(
      val argv: Argv,
      val requested: Long,
      val timeout: FiniteDuration,
      val out: Path,
      val pid: Path,
      first: Stage
  ) {
    val stage = new AtomicReference[Stage](first)

    /** The thread waiting to be admitted, when it has one. */
    val admitting = new AtomicReference[Option[Thread]](None)

    /** Counted down once it has ended, been refused, or been dropped, its hold closed. */
    val done = new CountDownLatch(1)
    val stopped = new AtomicLong(-1L)
    val timedOut = new AtomicBoolean(false)
    val overflowed = new AtomicBoolean(false)

    /** Whether it waits to be admitted or its process runs: what counts towards [[Runs.Most]]. */
    def live: Boolean = stage.get match {
      case Stage.Queued(_, _) => true
      case Stage.Started(process, _) => process.isAlive
      case _ => false
    }
  }

  /** Where a run is: waiting to be admitted, started (when, by the runs' clock), refused before it
    * started, or dropped while it waited.
    */
  private enum Stage {
    case Queued(request: ResourceRequest, totals: CapacityStanding.Totals)
    case Started(process: Process, from: Long)
    case Refused(error: HostError)
    case Dropped
  }

  /** What every command sees in its environment. */
  private val Admitted: Map[String, String] = Map("GRIT_ADMITTED" -> "1")

  /** 5 seconds: how long [[LocalRuns.close]] waits for each run's hold to close once it is
    * killed or dropped.
    */
  private val Closing: FiniteDuration = 5.seconds

  /** Waits up to `wait` for `entry` to end; whether it has. */
  private def waited(entry: Entry, wait: FiniteDuration): Boolean =
    try entry.done.await(wait.toMillis, TimeUnit.MILLISECONDS)
    catch { case _: InterruptedException => false }

  /** A thread [[watched]] `entry`, started at once, then marking it done. */
  private def watch(entry: Entry): Unit = entry.stage.get match {
    case Stage.Started(process, _) =>
      val _ = Thread.ofVirtual().start { () =>
        watched(entry, process)
        entry.done.countDown()
      }
    case _ => entry.done.countDown()
  }

  /** `entry`'s `process` waited on until it ends, killed, with what it started, at its timeout or
    * once its output passes [[Workspace.MaxFileBytes]], marking which.
    */
  private def watched(entry: Entry, process: Process): Unit = {
    {
      var left = entry.timeout.toMillis
      var done = false
      while (!done) {
        val slice = Poll.toMillis.min(left).max(0L)
        done =
          try process.waitFor(slice, TimeUnit.MILLISECONDS)
          catch { case _: InterruptedException => true }
        if (!done) {
          left -= slice
          val bytes = attempt(Files.size(entry.out)).getOrElse(0L)
          if (bytes > Workspace.MaxFileBytes) {
            entry.overflowed.set(true)
            LocalProcesses.kill(process)
            done = true
          } else if (left <= 0) {
            entry.timedOut.set(true)
            LocalProcesses.kill(process)
            done = true
          }
        }
      }
    }
  }

  /** What a run's `.pid` file holds: its pid and its start in epoch milliseconds, `-` when the
    * system does not say.
    */
  private def recorded(process: ProcessHandle): String =
    s"${process.pid()} ${process.info().startInstant().toScala.fold("-")(_.toEpochMilli.toString)}"

  /** Each run a `.pid` file in `dir` records killed with what it started, when a process of that
    * pid still runs and started when it says; one whose start is not recorded is left.
    */
  private def killedRecorded(dir: Path): Unit =
    attempt {
      val listing = Files.list(dir)
      try listing.iterator.asScala.toVector.filter(_.getFileName.toString.endsWith(".pid"))
      finally listing.close()
    }.getOrElse(Vector.empty).foreach { file =>
      attempt(Files.readString(file, StandardCharsets.UTF_8).trim.split(" ").toList)
        .getOrElse(Nil) match {
        case pid :: start :: Nil =>
          for {
            p <- pid.toLongOption
            s <- start.toLongOption
            h <- ProcessHandle.of(p).toScala
            if h.info().startInstant().toScala.exists(_.toEpochMilli == s)
          } LocalProcesses.killTree(h)
        case _ => ()
      }
    }
}
