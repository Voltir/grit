package grit.core.host

import java.time.Instant

import scala.concurrent.duration.*

import grit.core.clock.Clock

/** [[Runs]] for tests, keeping [[RunsContract]] in time of its own: nothing runs, and a wait
  * moves its clock on at once, up to the moment the run waited on ends. Each command is what
  * `scripts` says of it, and a command it says nothing of cannot start.
  */
final class ScriptedRuns(scripts: Map[Argv, ScriptedRuns.Script]) extends Runs {
  import ScriptedRuns.*

  /** Its runs by id, in the order started, and its clock. */
  // Only ever replaced by new immutable values, under this object's lock.
  @caps.unsafe.untrackedCaptures
  private var kept = Vector.empty[(RunId, Run)]

  // Its clock, as `kept`.
  @caps.unsafe.untrackedCaptures
  private var now: FiniteDuration = Duration.Zero

  // When `release` ended the hold queued commands wait behind, as `kept`.
  @caps.unsafe.untrackedCaptures
  private var released: Option[FiniteDuration] = None

  // How many it has started, as `kept`: each id is made from the next.
  @caps.unsafe.untrackedCaptures
  private var started = 0

  def start(
      argv: Argv,
      timeout: FiniteDuration,
      wait: FiniteDuration
  ): Either[HostError, (id: RunId, status: RunStatus)] = synchronized {
    begun(argv, timeout, wait).flatMap { id =>
      val status = statusOf(id)
      kept = forgetting(kept)
      status.map(st => (id = id, status = st))
    }
  }

  def once(
      argv: Argv,
      timeout: FiniteDuration,
      wait: FiniteDuration
  ): Either[HostError, RanOnce] = synchronized {
    begun(argv, timeout, wait).flatMap { id =>
      val ran = statusOf(id).map {
        case RunStatus.Queued(_, _, _) => RanOnce.Unstarted
        case RunStatus.Going(_, _, out) => RanOnce.Stopped(out.text)
        case RunStatus.Stopped(_, out) => RanOnce.Stopped(out.text)
        case RunStatus.Ended(exit, out) => RanOnce.Ended(exit, out.text)
        case RunStatus.TimedOut(after, out) => RanOnce.TimedOut(after, out.text)
      }
      kept = kept.filterNot(_._1 == id)
      ran.left.map {
        case HostError.TooLarge(_, _, _) => Runs.Overflowed
        case other => other
      }
    }
  }

  /** `argv` kept under the next id, its clock moved on by `wait` or to when it ends. */
  private def begun(
      argv: Argv,
      timeout: FiniteDuration,
      wait: FiniteDuration
  ): Either[HostError, RunId] =
    scripts.get(argv) match {
      case None => Left(HostError.Failed(s"${argv.program}: not found"))
      case Some(_) if kept.count((_, r) => going(r)) >= Runs.Most => Left(HostError.Busy(Runs.Most))
      case Some(s) =>
        started += 1
        val id = RunId.of(s"scripted-$started")
        val run = Run(argv, s, now, timeout.min(Runs.Longest), None)
        kept = kept :+ (id -> run)
        waited(run, wait)
        Right(id)
    }

  def tail(id: RunId, wait: FiniteDuration): Either[HostError, (argv: Argv, status: RunStatus)] =
    synchronized {
      find(id) match {
        case None => Left(HostError.Gone(id))
        case Some(run) =>
          waited(run, wait)
          statusOf(id).map(st => (argv = run.argv, status = st))
      }
    }

  def stop(id: RunId): Either[HostError, (argv: Argv, status: RunStatus)] = synchronized {
    find(id) match {
      case None => Left(HostError.Gone(id))
      case Some(run) =>
        if (going(run))
          kept = kept.map((k, r) => if (k == id) (k, r.copy(stopped = Some(now))) else (k, r))
        statusOf(id).map(st => (argv = run.argv, status = st))
    }
  }

  /** Its time as a clock, from the epoch: a sleep moves it on. */
  val clock: Clock^{this} = new Clock {
    def now(): Instant = Instant.EPOCH.plusMillis(millis())
    def millis(): Long = ScriptedRuns.this.synchronized(time).toMillis
    def sleep(duration: FiniteDuration): Unit =
      if (duration > Duration.Zero) ScriptedRuns.this.synchronized { time = time + duration }
  }

  /** Its clock's reading, as `now`. */
  private def time: FiniteDuration = now
  private def time_=(at: FiniteDuration): Unit = now = at

  private def find(id: RunId): Option[Run] = kept.collectFirst { case (k, r) if k == id => r }

  /** When `run` ends by itself or is killed at its timeout, the sooner. */
  private def ends(run: Run): FiniteDuration =
    begins(run).fold(run.from + Admissions.Within) { begun =>
      val killed = begun + run.timeout
      run.script.lasts.fold(killed)(l => (begun + l).min(killed))
    }

  /** When `run` is admitted and starts: at once, or for a queued one `after` it was started or
    * once [[release]] ends the hold before it, the sooner; `None` when never within
    * [[Admissions.Within]].
    */
  private def begins(run: Run): Option[FiniteDuration] =
    run.script.queued.fold(Some(run.from)) { r =>
      val freed = released.filter(at => run.stopped.forall(at < _)).map(_.max(run.from))
      (r.after.map(run.from + _) ++ freed).minOption.filter(_ < run.from + Admissions.Within)
    }

  /** Ends the hold every queued command waits behind: one waiting is admitted now, and one
    * started after, at once.
    */
  def release(): Unit = synchronized {
    if (released.isEmpty) released = Some(now)
  }

  /** Whether `run` started before it was stopped, or by now. */
  private def started(run: Run): Boolean =
    begins(run).exists(_ <= run.stopped.getOrElse(now))

  private def going(run: Run): Boolean = run.stopped.isEmpty && now < ends(run)

  /** The clock moved on by `wait`, or to when `run` ends, the sooner. */
  private def waited(run: Run, wait: FiniteDuration): Unit =
    if (going(run)) now = (now + wait).min(ends(run))

  private def statusOf(id: RunId): Either[HostError, RunStatus] =
    find(id).fold(Left(HostError.Gone(id))) { run =>
      val s = run.script
      val output = RunOutput(writtenBy(run), fileOf(id))
      if (s.flood) {
        kept = kept.filterNot(_._1 == id)
        Left(HostError.TooLarge(RelPath.Root, Workspace.MaxFileBytes + 1, Workspace.MaxFileBytes))
      } else
        (run.stopped, run.script.queued) match {
          case (Some(at), _) =>
            Right(
              RunStatus.Stopped(begins(run).filter(_ <= at).fold(Duration.Zero)(at - _), output)
            )
          case (None, Some(queued)) if !started(run) && going(run) =>
            Right(RunStatus.Queued(queued.request, now - run.from, queued.totals))
          case (None, Some(queued)) if !started(run) =>
            kept = kept.filterNot(_._1 == id)
            Left(
              HostError.Unadmitted(
                NotAdmitted.ResourceLimit(queued.request, Admissions.Within, queued.totals)
              )
            )
          case (None, _) if going(run) =>
            Right(RunStatus.Going(now - begins(run).getOrElse(run.from), run.timeout, output))
          case (None, _) if s.lasts.exists(_ <= run.timeout) =>
            Right(RunStatus.Ended(s.exit, output))
          case (None, _) => Right(RunStatus.TimedOut(run.timeout, output))
        }
    }

  /** What the file `file` holds: the output of the run kept there, so far. */
  def written(file: RelPath): Option[String] = synchronized {
    kept.collectFirst { case (k, r) if fileOf(k) == file => writtenBy(r) }
  }

  /** What `run` has written: `early`, and `late` once it ended by itself. */
  private def writtenBy(run: Run): String =
    if (!started(run)) ""
    else if (run.stopped.isEmpty && !going(run) && run.script.lasts.exists(_ <= run.timeout))
      run.script.early + run.script.late
    else run.script.early

  /** Where the run `id` keeps its output: `.grit/runs/{id}.out`. */
  private def fileOf(id: RunId): RelPath =
    RelPath.of(s".grit/runs/${id.written}.out").getOrElse(RelPath.Root)

  /** `runs` with the ended ones past [[Runs.MostEnded]] forgotten, the one started first first. */
  private def forgetting(runs: Vector[(RunId, Run)]): Vector[(RunId, Run)] = {
    val ended = runs.filterNot((_, r) => going(r)).map(_._1)
    val forgotten = ended.take((ended.size - Runs.MostEnded).max(0)).toSet
    runs.filterNot((k, _) => forgotten.contains(k))
  }
}

object ScriptedRuns {

  /** What a command does: writes `early` at once, and `late` as it ends, `lasts` after it
    * starts (never, when `None`), with `exit`; `flood` writes past [[Workspace.MaxFileBytes]];
    * with `queued`, it starts only once admitted.
    */
  final case class Script(
      early: String,
      late: String,
      lasts: Option[FiniteDuration],
      exit: Int,
      flood: Boolean = false,
      queued: Option[Queued] = None
  )

  /** A command waiting to be admitted for `request` beside `totals`, admitted `after` it is started
    * (never, when `None`); one not admitted within [[Admissions.Within]] is `Unadmitted` and
    * forgotten.
    */
  final case class Queued(
      request: ResourceRequest,
      totals: CapacityStanding.Totals,
      after: Option[FiniteDuration]
  )

  private final case class Run(
      argv: Argv,
      script: Script,
      from: FiniteDuration,
      timeout: FiniteDuration,
      stopped: Option[FiniteDuration]
  )
}
