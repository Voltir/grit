package grit.kit.work

import java.net.URI
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.annotation.tailrec
import scala.concurrent.duration.FiniteDuration

import grit.core.clock.{Clock, Fresh}
import grit.core.edge.{Console, Reply, TurnStatus}
import grit.core.host.Branch.Stands.{Pushed, Requested, Unpushed}
import grit.core.host.RemoteRepository.PullRequest.{Closed, Merged, Open}
import grit.core.host.{
  Admissions,
  Argv,
  Branch,
  Clipped,
  HostError,
  MachineName,
  Processes,
  RemoteRepository,
  Runs
}
import grit.core.id.{Sha256, SourceId, TurnRef, WorkflowId}
import grit.core.identity.Account
import grit.core.inbox.{InboxError, TurnEnding}
import grit.core.message.Message
import grit.core.place.{Directory, Repository, WorkName}
import grit.core.store.{Acceptance, CheckoutState, Entry, Origin, Payload, WentOn}
import grit.core.visibility.Subject
import grit.dbos.sql.DbConfig
import grit.host.checkout.{LocalProcesses, LocalRuns, LocalShell, Redaction}
import grit.host.git.{BranchDiff, Branches, WorkingCopies}
import grit.kit.deployment.{Deployment, Offered}
import grit.kit.environment.{MachineClones, Secrets}
import grit.kit.rehearse.{RehearsalRunner, Rehearse, Rehearsed, Situation, StandIns}
import grit.kit.run.{Checks, Kit, Launch, LocalEdge, Pushing}
import grit.tools.{FailedRuns, SourceTools}
import grit.turn.{TurnRecord, TurnStream}

/** `work`: one text said to a deployment in a directory's session and its turns awaited, or
  * the turn's first model call shown dry, over the console of the deployment's engine; `grit
  * work` is grit's, and a deployment outside grit runs the same under its own program's name.
  */
object Work {

  /** What `grit work` was asked: the file holding its text, whether it is dry, the acceptance
    * command `--check` names, when it names one, and the run of work `--in` asks for.
    */
  final case class Asked(
      file: Path,
      dry: Boolean,
      check: Option[WentOn.Command],
      in: Option[InRepository]
  )

  /** The run of work `--in` asks for: in `repository`, as the run `--run` names, or, when it
    * names none, as [[WorkName.named]] names the text's.
    */
  final case class InRepository(repository: Repository, run: Option[WorkName])

  /** Why `<program> work`'s arguments are refused: its form, as `program` (`grit`) is run. */
  def usage(program: String): String =
    s"$program work takes one file: $program work [--in <repository> [--run <name>]] " +
      s"[--check '<command>'] <file>, or $program work [--in <repository>] --dry <file>"

  /** Why `<program> work --dry` is refused while a model key is set. */
  def keyed(program: String): String =
    s"$program work --dry calls no model, so it runs only with no model key set: " +
      "unset ANTHROPIC_API_KEY and OPENROUTER_API_KEY"

  /** What a dry run prints above the rehearsal: what it does not show. */
  val Unshaped: String =
    "Shown as grit builds the request. The provider shapes it for its wire on sending, and " +
      "that is not shown: where it marks the prompt cache (after the system prompt, and on the " +
      "last message the next call repeats) and how it encodes each tool."

  /** `rest`, the arguments after `work` of `program`, as asked: a file after `--check` and a
    * command, or after `--dry`, but not both; either after `--in` and a repository's name, and
    * that after `--run` and a run's name; [[usage]] otherwise, and why a command, a repository's
    * name or a run's is not one ([[WentOn.Command.of]], [[Repository.of]], [[WorkName.of]]).
    */
  def asked(program: String, rest: Vector[String]): Either[String, Asked] = {
    def flag(s: String) = s.startsWith("--")
    @tailrec
    def read(
        left: List[String],
        dry: Boolean,
        check: Option[String],
        in: Option[String],
        run: Option[String]
    ): Either[String, Asked] = left match {
      case "--dry" :: more if !dry => read(more, true, check, in, run)
      case "--check" :: c :: more if check.isEmpty => read(more, dry, Some(c), in, run)
      case "--in" :: r :: more if in.isEmpty && !flag(r) => read(more, dry, check, Some(r), run)
      case "--run" :: n :: more if run.isEmpty && !flag(n) => read(more, dry, check, in, Some(n))
      case file :: Nil if !flag(file) && !(dry && check.nonEmpty) && (run.isEmpty || in.nonEmpty) =>
        for {
          command <- check.fold[Either[String, Option[WentOn.Command]]](Right(None))(c =>
            WentOn.Command.of(c).map(Some(_))
          )
          repository <- in.fold[Either[String, Option[Repository]]](Right(None))(r =>
            Repository.of(r).map(Some(_)).left.map(why => s"--in: $why")
          )
          named <- run.fold[Either[String, Option[WorkName]]](Right(None))(n =>
            WorkName.of(n).map(Some(_)).left.map(why => s"--run: $why")
          )
          at <- scala.util.Try(Path.of(file)).toOption.toRight(usage(program))
        } yield Asked(at, dry, command, repository.map(InRepository(_, named)))
      case _ => Left(usage(program))
    }
    read(rest.toList, false, None, None, None)
  }

  /** The source a text is said under: `work:` and the lower-case hex of its UTF-8 SHA-256, so
    * the same text said again in the same session names the turn it started.
    */
  def source(text: String): SourceId = SourceId("work:" + Sha256.text(text).hex)

  /** The source turn `turn` of the task `text` began is said under: [[source]] for its first,
    * then that and `:turn`.
    */
  def source(text: String, turn: Int): SourceId =
    if (turn <= 1) source(text) else SourceId(s"${SourceId.value(source(text))}:$turn")

  /** The run `run`, which one of this run's turns delegated to, its branch standing as `stands`
    * says.
    */
  final case class DelegatedBranch(run: WorkName, stands: Either[HostError, Branch.Stands])
      extends caps.Pure

  /** How a run's branch stood once its turn answered (`own`), or why that could not be read; and
    * how the branch of each run its turns delegated to stood in its clone (`delegated`), a branch
    * the clone lacks a `Left`.
    */
  final case class Stood(own: Either[HostError, Branch.Stands], delegated: Vector[DelegatedBranch])
      extends caps.Pure

  /** The pull request a task ended offering, open or merged at `at`. */
  enum Offering extends caps.Pure {
    def at: URI

    /** The run's own. */
    case Own(at: URI)

    /** The first named of those the runs it delegated to opened, its own branch offering none:
      * its own commits may be unpushed.
      */
    case Delegates(at: URI)
  }

  /** What a turn that answered came to: its task's acceptance command run, or, with none, how
    * its run's branch stands.
    */
  enum Verdict extends caps.Pure {

    /** It exited 0, its run's branch then standing as `stands` says when the run pushes. */
    case Passed(stands: Option[Stood])

    /** There is no check, and its run's branch stands as `stands` says. */
    case Unchecked(stands: Stood)

    /** It failed, as `failed` says. */
    case Failed(failed: WentOn.CheckFailed)

    /** It could not run, for `why`: it could not start, or its run was refused. */
    case Unrun(why: String)
  }

  /** What `grit work` does after the turn `turn` of a task, its workflow named `named`, ended
    * as `ended`, given at most `cap` turns.
    */
  enum After {

    /** Go on with turn `turn`, as `reason` says, after printing `line`. */
    case GoOn(turn: Int, reason: WentOn, line: String)

    /** Stop, after printing `line` when there is one: the task is done or cannot go on. */
    case Stop(line: Option[String])

    /** Stop and fail: `grit work` ends with `why`, its status 1. */
    case Fail(why: String)

    /** Stop, after printing `line`, one line or several: a pull request is open or merged, as
      * `offering` says.
      */
    case Offered(offering: Offering, line: String)
  }

  /** [[After]] the turn `turn`, named `named`, ended as `ended`, of at most `cap`; `verdict`
    * what it came to when it answered, and `last` why the task went on after the turn before,
    * when it did. A turn that answered goes on only below `cap`, for a reason other than
    * `last`'s: when its check failed, or when its check passed with its branch unpushed or no
    * pull request opened. With its pull request open or merged, it stops with that address;
    * closed, or how its branch stands unread, it fails. Its own branch unpushed or with no pull
    * request, a pull request open or merged from a run it delegated to stops it as its own
    * would, each such pull request named; one closed, or a delegate's branch unread, offers
    * nothing. With no check, it never goes on: its branch not offered, it fails.
    */
  def after(
      named: String,
      ended: TurnEnding,
      turn: Int,
      cap: Int,
      verdict: Option[Verdict],
      last: Option[WentOn]
  ): After = (ended, verdict) match {
    case (TurnEnding.Otherwise | TurnEnding.Failed(_), _) | (TurnEnding.Answered, None) =>
      After.Stop(None)
    case (TurnEnding.Answered, Some(Verdict.Passed(None))) =>
      After.Stop(Some(s"[main] $named: the check passed; the task is done"))
    case (TurnEnding.Answered, Some(Verdict.Passed(Some(stood)))) =>
      offered(named, "the check passed", "the check passed in its own copy", stood, turn, cap, last)
    case (TurnEnding.Answered, Some(Verdict.Unchecked(stood))) =>
      offered(named, "it answered", "it answered", stood, turn, cap, last) match {
        case After.GoOn(_, reason, _) =>
          val how =
            if (reason == WentOn.Unpushed) "its branch is not pushed"
            else "no pull request is open for its branch"
          After.Fail(s"$named: it answered, but $how; the run ends with nothing offered")
        case other => other
      }
    case (TurnEnding.Answered, Some(Verdict.Unrun(why))) =>
      After.Fail(s"the check could not run: $why")
    case (TurnEnding.Answered, Some(Verdict.Failed(failed))) if last.contains(failed) =>
      After.Fail(
        s"$named: the check failed with the same output as last time; stopping, since another " +
          "turn is unlikely to change it"
      )
    case (TurnEnding.Answered, Some(Verdict.Failed(_))) if turn >= cap =>
      After.Fail(
        s"$named: the check still fails at turn $turn, the most $TurnsVar allows; fix it or " +
          s"raise $TurnsVar and rerun"
      )
    case (TurnEnding.Answered, Some(Verdict.Failed(failed))) =>
      After.GoOn(turn + 1, failed, wentOn(named, failed, turn + 1, cap))
    case (TurnEnding.AtLimit, _) if turn >= cap =>
      After.Stop(
        Some(
          s"[main] $named reached its limit at turn $turn, the most $TurnsVar allows; " +
            s"raise $TurnsVar and rerun"
        )
      )
    case (TurnEnding.AtLimit, _) =>
      After.GoOn(
        turn + 1,
        WentOn.AtLimit,
        s"[main] $named reached its limit; going on in a fresh turn (turn ${turn + 1} of at most $cap)"
      )
  }

  /** [[after]] a turn that answered, `so` what it came to (`besides` when a delegate's pull
    * request is offered in place of its own), given its branch and its delegates' `stood`.
    */
  private def offered(
      named: String,
      so: String,
      besides: String,
      stood: Stood,
      turn: Int,
      cap: Int,
      last: Option[WentOn]
  ): After = {
    val delegates = stood.delegated.flatMap {
      case DelegatedBranch(run, Right(Requested(pull))) =>
        val (at, words) = pulled(pull)
        words.map(w => (run, (at, w)))
      case _ => None
    }
    def offering(first: String): String =
      (first +: delegates.map { case (run, (_, words)) =>
        s"[main] $named: the run ${WorkName.value(run)} it delegated to: $words"
      }).mkString("\n")
    stood.own match {
      case Right(Requested(pull)) =>
        pulled(pull) match {
          case (at, Some(words)) =>
            After.Offered(Offering.Own(at), offering(s"[main] $named: $so; $words"))
          case (at, None) =>
            After.Fail(
              s"$named: $so, but its pull request $at was closed; grit does not open another. " +
                "Run the task under a new --run name to offer the change again."
            )
        }
      case Right(stands @ (Unpushed | Pushed)) =>
        val (reason, how, own) =
          if (stands == Unpushed)
            (WentOn.Unpushed, "its branch is not pushed", "its own branch is not pushed")
          else
            (
              WentOn.Unopened,
              "no pull request is open for its branch",
              "no pull request is open for its own branch"
            )
        delegates.headOption match {
          case Some((_, (first, _))) =>
            After.Offered(
              Offering.Delegates(first),
              offering(s"[main] $named: $besides; $own, but work it delegated is offered")
            )
          case None if last.contains(reason) =>
            After.Fail(
              s"$named: $so, but $how again after grit went on to ask for it; stopping, since " +
                "another turn is unlikely to change it"
            )
          case None if turn >= cap =>
            After.Fail(s"$named: $so, but $how at turn $turn, the most $TurnsVar allows")
          case None => After.GoOn(turn + 1, reason, unoffered(named, so, how, turn + 1, cap))
        }
      case Left(why) =>
        After.Fail(s"$named: $so, but how its branch stands cannot be read: ${why.message}")
    }
  }

  /** Where `pull` is, and how `grit work` words it as offered; `None` when it was closed. */
  private def pulled(pull: RemoteRepository.PullRequest): (URI, Option[String]) = pull match {
    case Open(at) => (at, Some(s"its pull request is open: $at"))
    case Merged(at, _) => (at, Some(s"its pull request was merged: $at"))
    case Closed(at, _) => (at, None)
  }

  /** What `grit work` prints when the turn named `named` came to `so` with its branch not
    * offered, as `how` says, and the task goes on in turn `next` of at most `cap`.
    */
  private def unoffered(named: String, so: String, how: String, next: Int, cap: Int): String =
    s"[main] $named: $so, but $how; going on in a fresh turn (turn $next of at most $cap)"

  /** `check` run with `sh -c` as one of `work`'s runs, at its root, and waited for until it
    * ends, killed with what it started at `within`: exit 0 passes; any other exit, or running
    * past `within`, fails, keeping the end of its output; [[Verdict.Unrun]] when it cannot
    * start, or as `work` refuses it (its output past [[grit.core.host.Workspace.MaxFileBytes]]).
    * A check a `grit work` killed by a signal left going is ended by `work`'s next start, as
    * any run is.
    */
  def checked(
      work: Runs^,
      check: WentOn.Command,
      clock: Clock^,
      within: FiniteDuration = WentOn.CheckLongest
  ): Verdict =
    LocalShell.command(check.text) match {
      case Left(why) => Verdict.Unrun(why)
      case Right(argv) =>
        Checks.accepted(work, argv, check, within, clock) match {
          case Acceptance.Passed => Verdict.Passed(None)
          case Acceptance.Failed(failed) => Verdict.Failed(failed)
          case Acceptance.Unrun(why) => Verdict.Unrun(why)
        }
    }

  /** The most lines of a failed check's output `grit work` prints. */
  val PrintedLines: Int = 20

  /** What `grit work` prints when the turn named `named` failed its check `failed`, run up to
    * [[WentOn.CheckLongest]], and the task goes on in turn `next` of at most `cap`: the failure,
    * then the last [[PrintedLines]] lines of its output, each indented under a bar.
    */
  def wentOn(named: String, failed: WentOn.CheckFailed, next: Int, cap: Int): String = {
    val how =
      failed.exit.fold(WentOn.CheckFailed.ranPast(WentOn.CheckLongest))(code => s"exit $code")
    val lines = Clipped.lines(failed.tail).takeRight(PrintedLines).map(l => s"\n  | $l")
    s"[main] $named: the check failed ($how); going on in a fresh turn (turn $next of at most $cap)" +
      lines.mkString
  }

  /** The most turns `grit work` gives one task: a stop for a loop that cannot end, not a spend
    * cap (`GRIT_DAILY_USD` is one).
    */
  val TurnsVar: String = "GRIT_WORK_TURNS"

  /** [[TurnsVar]] when unset. */
  val DefaultTurns: Int = 8

  /** [[TurnsVar]] from `env`, a whole number of at least 1; [[DefaultTurns]] when unset. */
  def turns(env: Map[String, String]): Either[String, Int] =
    env.get(TurnsVar).map(_.trim) match {
      case None => Right(DefaultTurns)
      case Some(raw) =>
        raw.toIntOption
          .filter(_ >= 1)
          .toRight(s"$TurnsVar is a whole number of at least 1, not $raw")
    }

  /** The text of `file`, read as UTF-8; why not, naming `program`'s `work`: it cannot be read,
    * or holds only whitespace.
    */
  def text(program: String, file: Path): Either[String, String] =
    scala.util
      .Try(Files.readString(file, StandardCharsets.UTF_8))
      .toEither
      .left
      .map(e => s"$program work cannot read $file: ${e.getMessage}")
      .filterOrElse(_.trim.nonEmpty, s"$program work was given $file, which is empty")

  /** `step` run on the console `opener` opens, which is closed after it returns or throws; why
    * not, when it cannot be opened.
    */
  def opened[A](opener: Console.Opener^)(step: Console^ => A): Either[String, A] =
    opener.open() match {
      case Left(why) => Left(why)
      case Right(console) =>
        try Right(step(console))
        finally console.close()
    }

  /** Why a work run ended short of a task that ended well, for a person in [[message]]. */
  enum Stopped extends caps.Pure {

    /** Refused before its text was said: nothing was said. */
    case Refused(why: String)

    /** Its text was said, and the task did not end well. */
    case Failed(why: String)

    def message: String = this match {
      case Refused(why) => why
      case Failed(why) => why
    }
  }

  /** Where a work run's text is said and its check runs. */
  private[kit] enum Where {

    /** At `origin`, its check in the directory `root`. */
    case At(origin: Origin, root: Path)

    /** As the run `work` of `copies`' repository ([[Origin.Work]]), its check in that run's
      * working copy, held for the run ([[WorkingCopies.held]]), its branch offered as `pushing`
      * does; `None`: the run offers no branch.
      */
    case Copy(copies: WorkingCopies^, work: WorkName, pushing: Option[Pushing^])

    /** The origin its text is said at. */
    def saidAt: Origin = this match {
      case At(origin, _) => origin
      case Copy(copies, work, _) => Origin.Work(copies.repository, work)
    }

    /** How the run's branch, and the branch in its clone of each of the runs `delegated`, stand,
      * read when called; `None` when the run offers no branch, as one at a directory, or in a
      * working copy that does not push.
      */
    private def stands(delegated: Vector[WorkName]): Option[Stood] = this match {
      case Copy(_, work, Some(pushing)) =>
        Some(
          Stood(
            pushing.branch(work).stands,
            delegated.map(run => DelegatedBranch(run, pushing.branch(run).stands))
          )
        )
      case _ => None
    }

    /** `body` given the directory the check runs in, `root` or the run's working copy, held
      * while `body` runs, and how the run's branch, and the branch in its clone of each run it is
      * given, stand, read when called (`None` when the run offers no branch: at a directory, or in
      * a copy that does not push); why not when the copy cannot be held.
      */
    def within[A](body: (Path, Vector[WorkName] => Option[Stood]) => A): Either[HostError, A] =
      this match {
        case At(_, root) => Right(body(root, stands(_)))
        case Copy(copies, work, _) => copies.held(work)(body(_, stands(_)))
      }
  }

  /** What a deployment supplies a work run: its program's name `program` (`grit`), the
    * `deployment` over the database `secrets` names, the environment `env` (a remote's token is
    * read from it; a check sees only what [[grit.host.checkout.LocalShell.passed]] keeps of it),
    * what runs show cleared by `redaction`, how long the stub model waits before it answers when
    * `secrets` holds no key (`stubDelay`), and `admit`, whether a run, dry or not, may go on given
    * who runs the database's engine (`Left`: why not).
    */
  final case class Under(
      program: String,
      deployment: Deployment,
      secrets: Secrets,
      env: Map[String, String],
      redaction: Redaction,
      stubDelay: FiniteDuration,
      admit: Console.Runner -> Either[String, Unit]
  ) extends caps.Pure

  /** Where a deployment runs `work` from: the directory `directory`, the text said in its session
    * `session`; the coding tools `offered`; and, for a run in the directory,
    * each commit compiled first with `compile` when given, and a shell read of `sources`' files
    * answering after the line naming what reads them. A run `--in` takes both from its clone.
    */
  final case class Here(
      directory: Directory,
      session: String,
      offered: Offered,
      compile: Option[Argv],
      sources: Option[SourceTools]
  ) extends caps.Pure

  /** What a run's place adds to its tools and its admission: its commits compiled first with
    * `compile` when given, a shell read of `sources`' files named as it says, and `admit`.
    */
  private[kit] final case class Placed(
      compile: Option[Argv],
      sources: Option[SourceTools],
      admit: Console.Runner -> Either[String, Unit]
  )

  /** `asked` run as `under` supplies it and `here` serves it, through the console of the
    * deployment's engine ([[Kit.console]]), the coding tools served with `beside` when given, each
    * model call printed through `print` as it goes and once answered, the task given at most `cap`
    * turns. Dry: the first model call is shown ([[shown]]) and nothing is said. Otherwise the text
    * is said and its turns awaited ([[said]]), `asked.check` run after each turn that answers. The
    * run goes on in `here`'s directory, or with `asked.in` in that repository's clone on this
    * machine (`under.secrets.clones`), as `under.deployment.repositories` declares, in its own
    * working copy, held while it runs and removed once its pull request is open or merged; its
    * branch pushed and offered as the repository's pull requests say
    * ([[grit.kit.deployment.PullRequests]]). [[Stopped.Refused]]: the file unread or blank
    * ([[text]]); dry while a model key is set ([[keyed]]); the repository
    * undeclared, held on a machine other than the engine's, with no clone here or one that is not
    * ready, or its remote's token unset or refused; a tool `here` offers that cannot be served;
    * the database unreachable; `under.admit` refuses, or, for a run `--in`, another process runs
    * the engine (a lock taken here is held until the process ends); the copy cannot be held; or,
    * dry, as [[shown]] refuses. [[Stopped.Failed]]: as [[said]] fails.
    */
  def run(
      asked: Asked,
      cap: Int,
      under: Under,
      here: Here,
      beside: Option[Console.Edge^],
      clock: Clock^,
      fresh: Fresh^,
      print: String -> Unit
  ): Either[Stopped, Unit] =
    for {
      _ <- Either.cond(
        !(asked.dry && under.secrets.keys.nonEmpty),
        (),
        Stopped.Refused(keyed(under.program))
      )
      text <- text(under.program, asked.file).left.map(Stopped.Refused(_))
      ran <- placed(asked.in, text, under, here, clock, print) { (where, copies, pushing, at) =>
        LocalEdge
          .serving(
            here.directory,
            here.offered,
            under.redaction,
            clock,
            fresh,
            copies,
            pushing,
            Launch.guarding(under.deployment, under.secrets),
            under.deployment.visibility.clearances,
            at.sources,
            at.compile,
            under.secrets
          ) { (coding, admissions) =>
            served(
              asked,
              text,
              cap,
              under,
              where,
              at.admit,
              Console.Edge.joined(coding, beside),
              admissions,
              clock,
              fresh,
              print
            )
          }
          .left
          .map(Stopped.Refused(_))
          .flatten
      }.left.map(Stopped.Refused(_)).flatten
    } yield ran

  /** `use` given where a run of `text` goes on, as `in` asks, and what that place adds to it: at
    * `here`'s directory in its session, with `here`'s compile and sources and `under.admit`; or as
    * the run `in` names (or [[WorkName.named]] names `text`'s) of its repository's clone, in its
    * own working copy, pushed as its pull requests say, with its compile and sources,
    * admitted only as `under.admit` and [[startedHere]] both allow. Why not, before `use` runs:
    * as [[run]] says of the repository.
    */
  private[kit] def placed[A](
      in: Option[InRepository],
      text: String,
      under: Under,
      here: Here,
      clock: Clock^,
      print: String -> Unit
  )(
      use: (Where^, Option[WorkingCopies^], Option[Pushing^], Placed) => A
  ): Either[String, A] =
    in match {
      case None =>
        Right(
          use(
            Where.At(
              Origin.Tui(here.directory, here.session),
              Path.of(Directory.value(here.directory))
            ),
            None,
            None,
            Placed(here.compile, here.sources, under.admit)
          )
        )
      case Some(InRepository(repository, run)) =>
        val asked = s"${under.program} work --in ${repository.name}"
        val machines = under.deployment.machines
        under.deployment.repositories.find(_.repository == repository) match {
          case None =>
            val declared = under.deployment.repositories.map(_.repository.name).sorted
            Left(
              s"$asked: the deployment declares no work in ${repository.name}, " +
                (if (declared.isEmpty) "nor in any repository"
                 else s"only in ${declared.mkString(", ")}")
            )
          case Some(_) if machines.of(repository.place) != machines.engine =>
            Left(
              s"$asked: its clone is on the machine " +
                s"${MachineName.value(machines.of(repository.place))}, and work --in runs only " +
                s"in a clone on the engine's machine, ${MachineName.value(machines.engine)}"
            )
          case Some(work) =>
            LocalEdge
              .ready(under.secrets.clones, repository, under.redaction)(
                s"$asked: this machine holds no clone of ${repository.name}: declare one in " +
                  s"${MachineClones.RepositoriesVar} or ${MachineClones.OwnedVar}",
                why => s"$asked: $why"
              )
              .flatMap { clone =>
                def pushedBy(pushing: Option[Pushing^], branches: Option[Branches^]): A = {
                  val copies: WorkingCopies^ =
                    LocalEdge.copies(clone, work, under.redaction, clock, branches, print)
                  use(
                    Where.Copy(copies, run.getOrElse(WorkName.named(text)), pushing),
                    Some(copies),
                    pushing,
                    Placed(
                      work.compile,
                      work.sources,
                      r => under.admit(r).flatMap(_ => startedHere(under.program)(r))
                    )
                  )
                }
                work.pullRequests.forWorkCommand match {
                  case None => Right(pushedBy(None, None))
                  case Some(remote) =>
                    Pushing.declared(
                      clone,
                      work,
                      remote,
                      under.env,
                      under.redaction,
                      clock
                    ) match {
                      case Left(why) => Left(s"$asked: ${remote.named}: $why")
                      case Right(pushing) =>
                        Right(pushedBy(Some(pushing), Some(pushing.branches)))
                    }
                }
              }
        }
    }

  /** Whether a run of work in a working copy may go on under `runner`, run as `program`: only on
    * an engine this process runs, whose deployment believes the repository's files as this one
    * declares them.
    */
  private[kit] def startedHere(program: String)(runner: Console.Runner): Either[String, Unit] =
    runner match {
      case Console.Runner.Here => Right(())
      case Console.Runner.Elsewhere(_) =>
        Left(
          s"$program work --in runs only on an engine it starts, and another process runs this " +
            "database's engine, which may not believe the repository's files as this one does: " +
            "stop it, or run without --in"
        )
    }

  /** `asked` run as `under` supplies it, through the console of the deployment's engine
    * ([[Kit.console]]), with `here` served first and each model call printed through `print` as it
    * goes and once answered, once `admit` allows who runs the engine. Dry: `text`'s first model
    * call is shown ([[shown]]) and nothing said; otherwise `text` said and its turns awaited, up to
    * `cap` ([[said]]), `asked.check` run where `where` says ([[checked]]); a run in a working copy
    * holds it while it runs. [[Stopped.Refused]]: the database cannot be reached, `admit` refuses
    * (the console is never opened, and an engine lock taken here is held until the process ends),
    * the copy cannot be held ([[HostError.message]], [[HostError.NoCopyFree]] among them), or, dry,
    * as [[shown]] refuses. [[Stopped.Failed]]: as [[said]] fails.
    */
  private def served(
      asked: Asked,
      text: String,
      cap: Int,
      under: Under,
      where: Where^,
      admit: Console.Runner -> Either[String, Unit],
      here: Console.Edge^,
      admissions: Admissions^,
      clock: Clock^,
      fresh: Fresh^,
      print: String -> Unit
  ): Either[Stopped, Unit] = {
    // The same composition either way: only the last step differs.
    val origin = where.saidAt
    def saidIn(
        console: Console^,
        root: Path,
        stands: Vector[WorkName] => Option[Stood]
    ): Either[String, Option[Offering]] = {
      val checks: LocalRuns^ = new LocalRuns(
        root,
        under.env,
        under.redaction,
        clock,
        fresh,
        admissions,
        origin.place
      )
      val git: Processes^ = new LocalProcesses(root, under.env, under.redaction)
      try said(console, origin, text, cap, asked.check, checks, git, clock, stands, print)
      finally checks.close()
    }
    val step: Console^ ->{where, clock, fresh, admissions} Either[Stopped, Unit] = console =>
      if (asked.dry)
        shown(under.secrets.database, under.deployment, origin, text, clock, print).left
          .map(Stopped.Refused(_))
      else
        where
          .within(saidIn(console, _, _).left.map(Stopped.Failed(_)))
          .left
          .map(held => Stopped.Refused(held.message))
          .flatten
          .map { offered =>
            // Its own pull request open or merged, the run's copy is done with; its branch stays.
            // A delegate's alone leaves it, since the run's own commits may be unpushed.
            (where, offered) match {
              case (Where.Copy(copies, work, _), Some(Offering.Own(_))) =>
                copies.removed(work) match {
                  case WorkingCopies.Removed.Gone => ()
                  case WorkingCopies.Removed.Uncommitted(at) =>
                    print(
                      s"[main] its working copy holds changes never committed, so it is kept: $at"
                    )
                  case WorkingCopies.Removed.Held(at) =>
                    print(s"[main] another process holds its working copy, so it is kept: $at")
                }
              case _ => ()
            }
          }
    Kit.console(
      under.deployment,
      under.secrets,
      under.stubDelay,
      clock,
      here,
      announced = true
    ) match {
      case Left(refused) => Left(Stopped.Refused(refused.message))
      case Right(opener) =>
        admit(opener.runner)
          .flatMap(_ => opened(opener)(step))
          .left
          .map(Stopped.Refused(_))
          .flatten
    }
  }

  /** `text` said once through `console` at `origin` as the local person, its turn started (or,
    * said before, the turn it started found) and waited for until its workflow ends; then the
    * turn's workflow id, what the workflow returned and its reply printed through `print` as one
    * line, as a run with arguments prints a message's. While a turn ends at its limit, or
    * answers and its task's acceptance command `check` then fails ([[checked]] over `work`),
    * the task goes on in a new turn rooted on grit's continuation note
    * ([[grit.core.inbox.Inbox.continued]]), carrying what [[checkout]] reads of the checkout
    * through `git`, as [[after]] says, up to `cap` turns, each said
    * under [[source]] of its number, so a rerun walks the chain to where it stopped: a turn
    * that answered and was followed by a recorded turn is not checked again, its failure
    * printed as recorded. A turn that answered, once its check passes or with no check, reads
    * how the run's branch, and the branches of the runs the task's turns delegated to
    * ([[TurnRecord.delegatedBranches]]), stand from `stands` (`None` when it offers no branch);
    * `stands` captures the run's push capability, the remote repository and its secret, and is
    * called only while `said` runs, never kept. The answer is the pull request the task ended
    * offering open or merged, `None` when it ended with none. Why not: the inbox refused the
    * text or a continuation, a turn left no reply, or as [[After.Fail]] says.
    */
  def said(
      console: Console^,
      origin: Origin,
      text: String,
      cap: Int,
      check: Option[WentOn.Command],
      work: Runs^,
      git: Processes^,
      clock: Clock^,
      stands: Vector[WorkName] => Option[Stood],
      print: String -> Unit
  ): Either[String, Option[Offering]] =
    console.inbox
      .ingest(origin, source(text), Message.User(text), Account.Local, None)
      .flatMap(turn => console.inbox.startTurn(turn).map(_ => turn)) match {
      case Left(error) => Left(InboxError.told(error))
      case Right(task) =>
        def started(next: Either[grit.core.inbox.InboxError, TurnRef]) =
          next.flatMap(t => console.inbox.startTurn(t).map(_ => t)).left.map(InboxError.told)
        def go(
            turn: TurnRef,
            n: Int,
            last: Option[WentOn],
            before: Vector[WorkName]
        ): Either[String, Option[Offering]] =
          awaited(console, turn, print).flatMap { outcome =>
            val named = WorkflowId.value(turn.workflowId)
            val ended = TurnEnding.of(outcome)
            val delegated = (before ++ delegatedBy(console, turn, named, ended, print)).distinct
            val answered = ended == TurnEnding.Answered && check.nonEmpty
            val recorded =
              if (answered) checkedBefore(console, origin, source(text, n + 1))
              else Right(None)
            recorded.flatMap {
              case Some((next, reason)) =>
                print(wentOnAgain(named, reason, n + 1, cap))
                started(Right(next)).flatMap(go(_, n + 1, Some(reason), delegated))
              case None =>
                val verdict =
                  if (ended != TurnEnding.Answered) None
                  else
                    check match {
                      case Some(c) =>
                        print(s"[main] $named ended its turn; checking: ${c.text}")
                        checked(work, c, clock) match {
                          case Verdict.Passed(_) => Some(Verdict.Passed(stands(delegated)))
                          case other => Some(other)
                        }
                      case None => stands(delegated).map(Verdict.Unchecked(_))
                    }
                after(named, ended, n, cap, verdict, last) match {
                  case After.Stop(line) =>
                    line.foreach(print)
                    Right(None)
                  case After.Offered(offering, line) =>
                    print(line)
                    Right(Some(offering))
                  case After.Fail(why) => Left(why)
                  case After.GoOn(next, reason, line) =>
                    print(line)
                    val failed = reason match {
                      case WentOn.AtLimit => None
                      case other => Some(other)
                    }
                    entriesOf(console, turn)
                      .flatMap(entries =>
                        started(
                          console.inbox.continued(
                            origin,
                            source(text, next),
                            task.turnSeq,
                            next,
                            reason,
                            checkout(named, reason, check, entries, git, print),
                            Account.Local
                          )
                        )
                      )
                      .flatMap(go(_, next, failed, delegated))
                }
            }
          }
        go(task, 1, None, Vector.empty)
    }

  /** What `grit work` prints for a task that went on in turn `next` of at most `cap` for
    * `reason`, read back as recorded: as when it first went on.
    */
  private def wentOnAgain(named: String, reason: WentOn, next: Int, cap: Int): String =
    reason match {
      case failed: WentOn.CheckFailed => wentOn(named, failed, next, cap)
      case _: WentOn.Findings =>
        s"[main] $named: a reviewer sent findings; going on in a fresh turn (turn $next of at most $cap)"
      case WentOn.Unpushed =>
        unoffered(named, "the check passed", "its branch is not pushed", next, cap)
      case WentOn.Unopened =>
        unoffered(named, "the check passed", "no pull request is open for its branch", next, cap)
      case WentOn.AtLimit =>
        s"[main] $named reached its limit; going on in a fresh turn (turn $next of at most $cap)"
    }

  /** The turn recorded at `origin` under `source` and why the task went on to it after a turn
    * that answered (a failed check, or a branch not offered), when
    * one is: a check a rerun need not run again. Why not: the store cannot be read.
    */
  private def checkedBefore(
      console: Console^,
      origin: Origin,
      source: SourceId
  ): Either[String, Option[(TurnRef, WentOn)]] =
    console.inbox.ingested(origin, source).left.map(InboxError.told).flatMap {
      case None => Right(None)
      case Some(next) =>
        entriesOf(console, next).map(_.map(_.payload).collectFirst {
          case Payload.Continuation(_, _, r, _, _) if r != WentOn.AtLimit => (next, r)
        })
    }

  /** The entries `turn` recorded. Why not: the store cannot be read. */
  private def entriesOf(console: Console^, turn: TurnRef): Either[String, Vector[Entry]] =
    console.db
      .read(Subject.Turn(turn))(console.entries.ofTurn(turn))
      .left
      .map(e => s"unreadable: $e")

  /** What the turn named `named` left in the task's checkout, read once it ended, for the note
    * its task goes on with for `reason` (ADR 0058): the checkout's diff, read by git through
    * `git` ([[BranchDiff.read]]), and, after a turn at its limit or a failed check, its last
    * failed run among `entries`, the turn's, the task's check `check` passed over
    * ([[FailedRuns.last]]). A diff that cannot be read is left out, and why printed through
    * `print`.
    */
  def checkout(
      named: String,
      reason: WentOn,
      check: Option[WentOn.Command],
      entries: Vector[Entry],
      git: Processes^,
      print: String -> Unit
  ): CheckoutState = {
    val diff = BranchDiff.read(git) match {
      case Right(d) => Some(d)
      case Left(why) =>
        print(s"[main] $named: its branch's diff is not shown to the next turn: ${why.message}")
        None
    }
    val failed = reason match {
      case WentOn.AtLimit | _: WentOn.CheckFailed => FailedRuns.last(entries, check)
      case WentOn.Unpushed | WentOn.Unopened | _: WentOn.Findings => None
    }
    CheckoutState(diff, failed)
  }

  /** The runs `turn`, named `named`, delegated to and read a branch of
    * ([[TurnRecord.delegatedBranches]]), in the order it recorded them; none, its reason printed
    * through `print`, when its steps do not read, or when it `ended` answered and `console`
    * shows none of its steps.
    */
  private def delegatedBy(
      console: Console^,
      turn: TurnRef,
      named: String,
      ended: TurnEnding,
      print: String -> Unit
  ): Vector[WorkName] = {
    val steps = console.steps(turn).map(_.record)
    val read =
      if (steps.isEmpty && ended == TurnEnding.Answered) Left("no step it recorded can be read")
      else TurnRecord.delegatedBranches(steps)
    read match {
      case Right(branches) => branches.map(_.run).distinct
      case Left(why) =>
        print(s"[main] $named: the branches of the runs it delegated to cannot be read: $why")
        Vector.empty
    }
  }

  /** `turn` waited for until its workflow ends, then its workflow id, what the workflow
    * returned and its reply printed through `print` as one line; what it returned, or why not:
    * the turn left no reply.
    */
  private def awaited(
      console: Console^,
      turn: TurnRef,
      print: String -> Unit
  ): Either[String, String] = {
    // The stream's pieces end when the turn's workflow does: read through, it is the wait.
    console.stream(turn, TurnStream.Key).foreach(_ => ())
    val outcome = console.status(turn) match {
      case TurnStatus.Finished(output) => output
      case other => other.toString
    }
    val named = WorkflowId.value(turn.workflowId)
    Reply.of(console, turn) match {
      case Left(why) => Left(why)
      case Right(None) => Left(s"the turn $named left no reply: $outcome")
      case Right(Some(reply)) =>
        print(s"[main] $named -> $outcome: $reply")
        Right(outcome)
    }
  }

  /** [[Unshaped]], then what `text` said at `origin` would send first ([[rehearsed]]) whole
    * ([[Rehearsed.written]]), printed through `print`; the refusals are [[rehearsed]]'s, and,
    * after it is printed, a rehearsal that never [[reached]] the turn's first call.
    */
  def shown(
      config: DbConfig,
      deployment: Deployment,
      origin: Origin,
      text: String,
      clock: Clock^,
      print: String -> Unit
  ): Either[String, Unit] =
    rehearsed(config, deployment, origin, text, clock).flatMap { r =>
      print(Unshaped)
      print(r.written)
      reached(r)
    }

  /** Whether the rehearsal `r` reached a turn's own first call, which a dry run shows: some
    * workflow of it stopped there ([[RehearsalRunner.Came.Stopped]]). Why not otherwise, naming
    * each workflow and how it ended instead: it threw (a step that could not write among them),
    * or returned before making it.
    */
  def reached(r: Rehearsed): Either[String, Unit] =
    Either.cond(
      r.workflows.exists(_.came match {
        case RehearsalRunner.Came.Stopped(_) => true
        case _ => false
      }),
      (),
      "the dry run showed no first call: " + r.workflows
        .map { w =>
          val ended = w.came match {
            case RehearsalRunner.Came.Threw(why) => s"threw $why"
            case RehearsalRunner.Came.Returned(_) => "returned before making it"
            case RehearsalRunner.Came.Stopped(step) => s"stopped at $step"
          }
          s"${WorkflowId.value(w.workflow)} $ended"
        }
        .mkString("; ")
    )

  /** What `text` said at `origin` would start, rehearsed dry over the database `config` names as
    * it stands, up to the turn's own first call, shown and never sent ([[Rehearse.dry]]); every
    * call answered by the stand-ins, nothing recorded. Its refusals are [[Rehearse.dry]]'s.
    */
  def rehearsed(
      config: DbConfig,
      deployment: Deployment,
      origin: Origin,
      text: String,
      clock: Clock^
  ): Either[String, Rehearsed] =
    Rehearse.dry(
      config,
      deployment,
      Situation.Said(origin, Account.Local, text),
      StandIns.Stubbed,
      clock
    )
}
