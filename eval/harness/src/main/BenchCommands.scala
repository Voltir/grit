package grit.eval.harness.main

import java.io.ByteArrayInputStream
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.util.Try

import grit.core.clock.Clock
import grit.core.host.{RelPath, Variables}
import grit.core.id.{ConversationId, TurnRef, WorkflowId}
import grit.core.message.Tokens
import grit.core.model.CatalogJson
import grit.core.secret.Secret
import grit.core.store.Tx
import grit.core.visibility.{Label, Subject}
import grit.dbos.internal.TrialRows
import grit.dbos.sql.DbConfig
import grit.eval.harness.bench.{
  Arm,
  Bench,
  BenchTask,
  Caps,
  CoderTurns,
  GritTurn,
  MemoryCap,
  PerPass,
  RanUnder,
  Rig,
  Standing,
  Tried
}
import grit.eval.harness.evidence.{Proposal, Shown}
import grit.eval.harness.sent.{ConversationSent, Cut, SentMarkdown}
import grit.host.blobs.LocalBlobs
import grit.host.checkout.{LocalHanding, LocalMemory, LocalProcesses, Redaction}
import grit.kit.environment.DotEnv
import grit.models.AnthropicProvider
import grit.turn.{TurnFailure, TurnRecord}

import Cli.*
import Engines.*

/** The coder bench's runs: `bench`. */
private[main] object BenchCommands {

  /** `bench --tasks <dir> --task <name> --repository <path> --work <dir>`, then either `--known
    * true`, or `--model <id> [--upstream <slug>] --max-budget-usd <usd> --max-rounds <n> --scout
    * <program> [--effort <effort>]` ([[caps]], `<n>` a turn's rounds; the effort a word
    * [[CatalogJson.readEffort]] reads, asked by either harness) and a
    * harness: `--harness claude-code` (the default) with `--claude <program> --agent <file>`, or
    * `--harness grit` with `--grit <launcher> --java-home <dir> --standing <file> --coder-url
    * <jdbc> --max-tokens <n> [--max-memory-gb <n>] [--window-tokens <n>] [--work-turns <n>]
    * [--replay all|none|latest]` ([[MemoryCap.of]], [[MemoryCap.Default]] when
    * not given; the last three, with the effort, grit's [[Arm.Settings]], the replay one
    * [[Arm.Settings.readReplay]] reads; a standing file
    * [[Standing.read]] refuses is refused before anything runs): the task
    * `<name>` of `<dir>` ([[BenchTask.read]], its `task.json`, `brief.md` and `held/`), in a checkout under `<work>` named for it and `clock`'s now, of the repository
    * at `<path>`. With `--known`, its own commits through its checks ([[Rig.known]]). With `--dry
    * true` and grit, what grit's first call would send ([[Rig.dry]]), printed whole, nothing
    * kept, no key read. Otherwise a coder run under the caps, the key [[Caps.key]] names from
    * the environment ([[DotEnv.loadDefault]]): Claude Code's ([[Rig.trial]], the agent's prompt
    * the file `<file>`), or grit's ([[Rig.gritTrial]]: its standing text the file `<file>`, its turn kept in the database at `<jdbc>` and read back from there), kept with its
    * transcript and its diff in the database at `--url <jdbc>` and the blobs at `--blobs <dir>`
    * ([[Bench.keep]]), its log at `<work>/<checkout>.log`. Before any run, `<work>` is cleared
    * ([[Rig.cleared]]: every checkout a killed run left, and every log but the newest
    * [[TrialRows.MostTrials]]). Prints what [[Tried.lines]] gives, or each check; never the key.
    */
  private[main] def bench(f: Map[String, String], clock: Clock^): Either[String, Unit] =
    if (f.get("summary").contains("true")) summary(f)
    else if (f.get("regrade").contains("true")) regrade(f, clock)
    else run(f, clock)

  /** `bench --regrade true --tasks <dir> --task <name> --repository <path> --work <dir> --url
    * <jdbc> --blobs <dir> [--sessions <id>,…]`: each trial of the task the database at `<jdbc>`
    * keeps (those whose session's local id `--sessions` names, when given), oldest first, its
    * diff from the blobs at `<dir>` graded afresh in a checkout under `<work>` ([[Rig.regraded]]),
    * with no coder and no model call. Each prints its lines, then `regrade: <session> passed:
    * <old> → <grade>` (or `→ unappliable`, `→ clipped`, a diff cut when kept, or `→ no diff`).
    * Read through a read-only [[Reader]], the login from `GRIT_DATABASE_USER` and `_PASSWORD`;
    * nothing is written but the checkout, removed after.
    */
  private def regrade(f: Map[String, String], clock: Clock^): Either[String, Unit] =
    for {
      name <- need(f, "task")
      task <- need(f, "tasks").map(Path.of(_).resolve(name)).flatMap(BenchTask.read)
      repository <- need(f, "repository")
      root <- need(f, "work").map(Path.of(_))
      _ <- mkdirs(root)
      url <- need(f, "url")
      config <- DbConfig.fromEnv(sys.env.updated(DbConfig.UrlVar, url)).left.map(_.message)
      blobsAt <- need(f, "blobs").map(Path.of(_))
      sessions = f.get("sessions").map(_.split(',').map(_.trim).filter(_.nonEmpty).toSet)
      work = new LocalProcesses(root, sys.env, Redaction.of(sys.env))
      _ <- LocalBlobs.open(blobsAt) match {
        case Left(e) => Left(s"the bench's blobs did not open: $e")
        case Right(blobs) =>
          opened(config) { reader =>
            for {
              all <- Bench.trials(reader)(Subject.Public)
              chosen = all.filter(t =>
                t.task == task.name && sessions.forall(_.contains(t.session.local))
              )
              _ <- chosen.foldLeft[Either[String, Unit]](Right(())) { (so, t) =>
                so.flatMap { _ =>
                  val head = s"regrade: ${t.session.local} passed: ${t.passed} →"
                  Bench.diff(reader, blobs)(Subject.Public, t.session).flatMap {
                    case None => Right(println(s"$head no diff"))
                    case Some(kept) if kept.clipped => Right(println(s"$head clipped"))
                    case Some(kept) =>
                      for {
                        dir <- RelPath
                          .of(s"regrade-$name-${clock.now().getEpochSecond}")
                          .left
                          .map(_.toString)
                        graded <- Rig.regraded(work)(repository, task, kept.text, dir)
                      } yield {
                        graded.lines.foreach(println)
                        println(graded match {
                          case Rig.Regraded.Graded(_, _, _, grade) => s"$head $grade"
                          case Rig.Regraded.Unappliable(_) => s"$head unappliable"
                        })
                      }
                  }
                }
              }
            } yield ()
          }
      }
    } yield ()

  /** `bench --summary true --url <jdbc>`: cents per passing trial over every trial the
    * database at `<jdbc>` keeps ([[PerPass.lines]]), read through a read-only [[Reader]], the
    * login from `GRIT_DATABASE_USER` and `_PASSWORD`.
    */
  private def summary(f: Map[String, String]): Either[String, Unit] =
    for {
      url <- need(f, "url")
      config <- DbConfig.fromEnv(sys.env.updated(DbConfig.UrlVar, url)).left.map(_.message)
      trials <- opened(config)(Bench.trials(_)(Subject.Public))
    } yield PerPass.lines(trials).foreach(println)

  /** The caps `--model`, `--upstream` (optional), `--max-budget-usd` and `--max-rounds` give
    * ([[Caps.of]]); a required one missing is refused naming it, and `--max-turns`, the old name
    * of `--max-rounds`, is refused naming that.
    */
  private[main] def caps(f: Map[String, String]): Either[String, Caps] =
    for {
      _ <- Either.cond(
        !f.contains("max-turns"),
        (),
        "--max-turns is now --max-rounds, the rounds of a turn"
      )
      model <- need(f, "model")
      budget <- need(f, "max-budget-usd")
      rounds <- need(f, "max-rounds")
      cap <- Caps.of(model, f.get("upstream"), budget, rounds)
    } yield cap

  private def run(f: Map[String, String], clock: Clock^): Either[String, Unit] =
    for {
      name <- need(f, "task")
      at <- need(f, "tasks").map(Path.of(_).resolve(name))
      task <- BenchTask.read(at)
      repository <- need(f, "repository")
      root <- need(f, "work").map(Path.of(_))
      _ <- Try(Files.createDirectories(root)).toEither.left.map(e => s"no work directory: $e")
      cleared <- Rig.cleared(root)(TrialRows.MostTrials)
      _ = if (cleared > 0)
        System.err.println(s"[bench] removed $cleared old runs' entries from $root")
      env <- DotEnv.loadDefault(sys.env)
      redaction = Redaction.of(env)
      _ = System.err.println(s"[bench] ${redaction.described}")
      work = new LocalProcesses(root, sys.env, redaction)
      handing = new LocalHanding(root, sys.env, redaction)
      dir <- RelPath.of(s"$name-${clock.now().getEpochSecond}").left.map(_.toString)
      _ <-
        if (f.get("known").contains("true"))
          Rig.known(work)(repository, task, dir).map(_.lines.foreach(println))
        else
          for {
            cap <- caps(f)
            scout <- need(f, "scout")
            effort <- f.get("effort") match {
              case None => Right(None)
              case Some(e) =>
                CatalogJson
                  .readEffort(ujson.Str(e))
                  .map(Some(_))
                  .left
                  .map(why => s"--effort $e: $why")
            }
            output = root.resolve(s"${RelPath.value(dir)}.log")
            _ <- f.getOrElse("harness", "claude-code") match {
              case "claude-code" =>
                for {
                  claude <- need(f, "claude")
                  agent <- need(f, "agent").flatMap(a => read(Path.of(a)))
                  key <- Secret.read(env, AnthropicProvider.KeyVar).left.map(_.message)
                  _ = println(s"the run's log: $output")
                  _ <- kept(f, env, clock)(() =>
                    Rig.trial(work, handing, clock)(
                      repository,
                      task,
                      Arm.ClaudeCode(claude, scout, agent, effort),
                      cap,
                      key,
                      dir,
                      Rig.Quiet,
                      output
                    )
                  )
                } yield ()
              case "grit" =>
                for {
                  launcher <- need(f, "grit")
                  javaHome <- need(f, "java-home")
                  standing <- need(f, "standing")
                    .flatMap(s => Standing.read(Path.of(s)))
                    .flatMap(s =>
                      Shown
                        .scanned(s)
                        .left
                        .map(Proposal.graded(s"--standing ${f.getOrElse("standing", "")}", _))
                    )
                  url <- need(f, "coder-url")
                  maxTokens <- need(f, "max-tokens").flatMap(positive("max-tokens"))
                  memoryCap <- f.get("max-memory-gb").fold(Right(MemoryCap.Default))(MemoryCap.of)
                  window <- f.get("window-tokens") match {
                    case None => Right(None)
                    case Some(_) =>
                      need(f, "window-tokens")
                        .flatMap(positive("window-tokens"))
                        .map(n => Some(Tokens(n.toLong)))
                  }
                  workTurns <- f.get("work-turns") match {
                    case None => Right(None)
                    case Some(_) =>
                      need(f, "work-turns").flatMap(positive("work-turns")).map(Some(_))
                  }
                  replay <- f.get("replay") match {
                    case None => Right(None)
                    case Some(r) =>
                      Arm.Settings.readReplay(r).map(Some(_)).left.map(why => s"--replay $r $why")
                  }
                  passed <- Variables.of(
                    Map(
                      "PATH" -> sys.env.getOrElse("PATH", "/usr/bin:/bin"),
                      "HOME" -> sys.env.getOrElse("HOME", "/"),
                      "JAVA_HOME" -> javaHome
                    )
                  )
                  arm <- Arm.Grit.of(
                    launcher,
                    scout,
                    standing,
                    url,
                    maxTokens,
                    passed,
                    Arm.Settings(window, workTurns, effort, replay)
                  )
                  _ <-
                    if (f.get("dry").contains("true"))
                      Rig.dry(work)(repository, task, arm, cap, dir).map(println)
                    else
                      for {
                        key <- Secret.read(env, cap.key).left.map(_.message)
                        jev <- Rig.guardKey(env)
                        coderDb <- DbConfig.fromEnv(Map(DbConfig.UrlVar -> url)).left.map(_.message)
                        _ = println(s"the run's log: $output")
                        _ <- kept(f, env, clock)(() =>
                          Rig.gritTrial(
                            work,
                            handing,
                            clock,
                            coderTurns(coderDb, clock),
                            new LocalMemory(root)
                          )(
                            repository,
                            task,
                            arm,
                            cap,
                            memoryCap,
                            key,
                            jev,
                            dir,
                            Rig.Quiet,
                            output
                          )
                        )
                      } yield ()
                } yield ()
              case other => Left(s"--harness $other: not claude-code or grit")
            }
          } yield ()
    } yield ()

  /** The trial `run` makes, printed ([[Tried.lines]]) and kept with its transcript and diff in the
    * database at `--url` and the blobs at `--blobs` ([[Bench.keep]]), through an engine opened on
    * that database for the purpose; the database's login from `env`.
    */
  private def kept(f: Map[String, String], env: Map[String, String], clock: Clock^)(
      run: () => Either[String, Tried]
  ): Either[String, Unit] =
    for {
      url <- need(f, "url")
      config <- DbConfig.fromEnv(env.updated(DbConfig.UrlVar, url)).left.map(_.message)
      blobsAt <- need(f, "blobs").map(Path.of(_))
      _ <- LocalBlobs.open(blobsAt) match {
        case Left(e) => Left(s"the bench's blobs did not open: $e")
        case Right(blobs) =>
          withEngine(config, clock, "eval-bench", "the trial was not kept") { engine =>
            for {
              tried <- run()
              _ = tried.lines.foreach(println)
              kept <- Bench.keep(engine.jot, blobs, clock)(
                Subject.Public,
                tried.trial,
                Standing.ofArm(tried.arm).map(_.text),
                new ByteArrayInputStream(
                  tried.transcript.mkString("", "\n", "\n").getBytes(StandardCharsets.UTF_8)
                ),
                new ByteArrayInputStream(tried.diff.getBytes(StandardCharsets.UTF_8)),
                Label.Public
              )
            } yield println(s"kept: ${kept._1}; pruned: ${kept._2}")
          }
      }
      trials <- opened(config)(Bench.trials(_)(Subject.Public))
    } yield PerPass.lines(trials).foreach(println)

  /** The grit coder's turns in the database `config` names, logged in as `docker-compose.yml`'s
    * user: the conversation of the newest created before `clock`'s now, every turn of it
    * ([[ConversationSent.read]]) rendered whole ([[SentMarkdown.render]]), with every turn's own
    * messages ([[ConversationSent.own]]); or, when its turns cannot be read back, a turn failed for
    * why ([[GritTurn.unread]]).
    */
  private def coderTurns(config: DbConfig, clock: Clock^): CoderTurns^ = new CoderTurns {
    def task(): Either[String, GritTurn] =
      opened(config) { reader =>
        val now = clock.now()
        for {
          turns <- reader
            .turns(now)
            .left
            .map(e => s"the grit coder's turns could not be read: ${e.described}")
          newest <- turns
            .flatMap((id, _) => TurnRef.fromWorkflowId(id))
            .lastOption
            .toRight("the grit coder's database records no turn")
          status <- reader
            .workflow(newest.workflowId)
            .toRight(s"DBOS does not know ${WorkflowId.value(newest.workflowId)}")
          session = ConversationId.value(newest.conversationId)
          read =
            for {
              task <- ConversationSent.read(reader, newest.conversationId, now)
              last <- task.turns.lastOption.toRight("the grit coder's database records no turn")
              steps <- reader
                .steps(last.workflow)
                .left
                .map(e => s"the grit coder's turn's steps could not be read: ${e.kind}")
            } yield GritTurn(
              session,
              task.own,
              status.status,
              task.turns
                .map(SentMarkdown.render(_, config.endpoint.toString, Cut.Whole))
                .mkString("\n"),
              if (last.answer.isDefined) None
              else
                TurnRecord.failure(steps).map((step, f) => s"$step: ${TurnFailure.reason(f)}"),
              RanUnder(
                reader.all
                  .read((tx: Tx^) ?=> Right(TurnRecord.pinned(steps, reader.profiles)))
                  .left
                  .map(e => s"the profile could not be read: ${e.described}")
                  .flatten,
                TurnRecord.limits(steps).map(_.flatMap(_.budget.limit)),
                TurnRecord.endedBy(steps)
              )
            )
        } yield read.fold(GritTurn.unread(session, status.status, _), identity)
      }
  }
}
