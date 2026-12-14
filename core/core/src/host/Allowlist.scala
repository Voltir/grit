package grit.core.host

import scala.concurrent.duration.FiniteDuration

import grit.core.visibility.Integrity

/** The commands a coding tool's `run` may start, and for how long: a value a deployment declares
  * (ADR 0021). It names what `run` starts, not what a started program does: a listed build runs
  * the checkout's code, with the network, and a file `write` changes may be what a listed command
  * runs next (ADR 0055).
  */
final case class Allowlist private (
    rules: Vector[Allowlist.Rule],
    longest: FiniteDuration,
    cleared: Vector[Allowlist.Rule],
    outside: Vector[Allowlist.Rule]
) extends caps.Pure {

  /** Whether a rule lets `argv` run. */
  def permits(argv: Argv): Boolean = rules.exists(_.permits(argv))

  /** What `argv`'s output is believed at: untrusted when an outside rule permits it, else
    * member, as for an `argv` no rule permits, which never runs.
    */
  def believed(argv: Argv): Integrity =
    if (outside.exists(_.permits(argv))) Integrity.Untrusted else Integrity.Member

  /** What must follow `argv` for a rule to let it run, when `argv` is a following rule's
    * command with nothing after it; `None` otherwise.
    */
  def wanting(argv: Argv): Option[String] =
    rules.collectFirst { case Allowlist.Rule.Following(command, what) if command == argv => what }
}

object Allowlist {

  /** One command shape an allowlist permits. Its program is matched exactly as written:
    * `/usr/bin/git` is not `git`.
    */
  enum Rule extends caps.Pure {

    /** `argv` alone, its arguments neither more nor fewer. */
    case Exactly(argv: Argv)

    /** `argv`'s program and arguments, followed by any more or none. */
    case Leading(argv: Argv)

    /** `argv`'s program and arguments, followed by at least one more: `what` says what they are,
      * as the model reads it (`the suites or modules to check`).
      */
    case Following(argv: Argv, what: String)

    /** Whether this rule lets `candidate` run. */
    def permits(candidate: Argv): Boolean = this match {
      case Exactly(argv) => candidate == argv
      case Leading(argv) =>
        candidate.program == argv.program && candidate.args.startsWith(argv.args)
      case Following(argv, _) =>
        candidate.program == argv.program && candidate.args.startsWith(argv.args) &&
        candidate.args.size > argv.args.size
    }

    /** As the model is told of it: `git status`, or `git diff …` for a rule that takes more. */
    def written: String = this match {
      case Exactly(argv) => argv.written
      case Leading(argv) => s"${argv.written} …"
      case Following(argv, _) => s"${argv.written} …"
    }

    /** Its line in the run tool's list: [[written]] in backticks, and for a following rule, what
      * must follow it, as "`scripts/check …` (at least one argument: the suites or modules to
      * check)".
      */
    def listed: String = this match {
      case Following(_, what) => s"`$written` (at least one argument: $what)"
      case _ => s"`$written`"
    }
  }

  /** `rules`, each command they permit run for at most `longest`, `cleared` and `outside` among
    * them, or why not, refused at the deployment's start: no rules, `longest` under a second or
    * over [[Runs.Longest]], or a cleared or outside rule that is not one of `rules`. A cleared
    * rule's commands are started without asking the machine guard's classifier when every
    * argument leads inside the checkout: a build's, whose effects its words do not show (ADR
    * 0069). An outside rule's commands print text from outside grit, such as a page a program
    * fetched ([[believed]]). A program run through a wrapper (`wrapper program …`) is not also
    * listed bare, and a wrapper's rule names the program it runs, since one of the wrapper alone
    * admits any (`wrapper sh -c …`).
    */
  def of(
      rules: Vector[Rule],
      longest: FiniteDuration,
      cleared: Vector[Rule] = Vector.empty,
      outside: Vector[Rule] = Vector.empty
  ): Either[String, Allowlist] = {
    // Why `chosen`, the rules an allowlist `does`, is refused: some of them are not `rules`.
    def listed(chosen: Vector[Rule], does: String): Either[String, Unit] =
      chosen.filterNot(rules.contains) match {
        case Vector() => Right(())
        case missing =>
          Left(
            s"an allowlist $does only rules it lists, not ${missing.map(_.written).mkString(", ")}"
          )
      }
    for {
      _ <- Either.cond(rules.nonEmpty, (), "an allowlist names no command")
      _ <- listed(cleared, "clears")
      _ <- listed(outside, "reads as outside")
      _ <- Either.cond(
        longest >= FiniteDuration(1, java.util.concurrent.TimeUnit.SECONDS) &&
          longest <= Runs.Longest,
        (),
        s"an allowlist's longest run must be at least a second and at most ${Runs.Longest}, not $longest"
      )
    } yield new Allowlist(rules, longest, cleared, outside)
  }
}

/** Running at the checkout's root only what one [[Allowlist]] permits: the narrowed view of
  * [[Runs]] an allowlisted coding tool is given.
  */
sealed trait Allowlisted extends caps.SharedCapability {

  /** What it permits. */
  def allowlist: Allowlist

  /** `argv` run for `timeout` but never past `allowlist.longest`: kept, as [[Runs.start]] starts
    * it, when `allowlist` believes its output at member, else run [[Runs.once]], since what is
    * kept is read at member. When `allowlist` does not permit it, nothing starts:
    * `Left(HostError.Unfinished)` when it is a following rule's command with nothing after it,
    * else `Left(HostError.Unlisted)`. Otherwise `Left` as the run it would have been.
    */
  def start(
      argv: Argv,
      timeout: FiniteDuration,
      wait: FiniteDuration
  ): Either[HostError, Allowlisted.Started]

  /** As [[Runs.tail]]. */
  def tail(id: RunId, wait: FiniteDuration): Either[HostError, (argv: Argv, status: RunStatus)]

  /** As [[Runs.stop]]. */
  def stop(id: RunId): Either[HostError, (argv: Argv, status: RunStatus)]
}

object Allowlisted {

  /** How every refusal of the machine guard a coding tool's `run` asks begins (ADR 0069): what a
    * bench's readout counts it by.
    */
  val GuardLead: String = "Nothing ran: the check that guards this machine"

  /** How every refusal of a coding tool's `git commit` begins, before what it would leave out
    * or what failed: what a bench's readout counts it by.
    */
  val CommitLead: String = "The commit was refused, and nothing was committed:"

  /** A command [[Allowlisted.start]] ran: kept as `id`, or run once and kept nowhere. */
  enum Started extends caps.Pure {
    case Kept(id: RunId, status: RunStatus)
    case Once(ran: RanOnce)
  }

  /** `runs` narrowed to what `allowlist` permits. */
  def over(runs: Runs^, allowlist: Allowlist): Allowlisted^ = {
    val permitted = allowlist
    new Allowlisted {
      def allowlist: Allowlist = permitted
      def start(
          argv: Argv,
          timeout: FiniteDuration,
          wait: FiniteDuration
      ): Either[HostError, Started] = {
        val most = timeout.min(permitted.longest)
        if (!permitted.permits(argv))
          Left(
            permitted.wanting(argv).fold(HostError.Unlisted(argv))(HostError.Unfinished(argv, _))
          )
        else if (permitted.believed(argv).dominates(Integrity.Member))
          runs.start(argv, most, wait).map(s => Started.Kept(s.id, s.status))
        else runs.once(argv, most, wait).map(Started.Once(_))
      }
      def tail(
          id: RunId,
          wait: FiniteDuration
      ): Either[HostError, (argv: Argv, status: RunStatus)] =
        runs.tail(id, wait)
      def stop(id: RunId): Either[HostError, (argv: Argv, status: RunStatus)] = runs.stop(id)
    }
  }
}
