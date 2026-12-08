package grit.app.main

import scala.concurrent.duration.DurationLong

import grit.app.config.{PrefsEnv, RepositoriesEnv}
import grit.assembly.estimate.CharEstimate
import grit.chat.run.Chat
import grit.chat.settings.Prefs
import grit.core.admin.PlaceNames
import grit.core.clock.{Clock, Fresh}
import grit.core.edge.{Console, Reply, ServedEdge, Variable}
import grit.core.host.MachineName
import grit.core.id.{SourceId, TurnRef}
import grit.core.identity.Account
import grit.core.inbox.InboxError
import grit.core.message.Message
import grit.core.model.ModelId
import grit.core.place.{Directory, WorkName}
import grit.core.recipe.TurnRecipe
import grit.core.store.Origin
import grit.dbos.engine.{Engine, Link, NotTaken, Unopened}
import grit.host.checkout.Redaction
import grit.host.git.{PushTarget, WorkingCopies}
import grit.host.machine.LocalMachine
import grit.kit.deployment.{Assembly, Deployment, Offered}
import grit.kit.environment.{DotEnv, Exit, Secrets}
import grit.kit.run.{Kit, Launch, LocalEdge, Pushing}
import grit.kit.work.Work
import grit.mcp.client.KeyFiles
import grit.models.{OpenRouterConfig, StubProvider}
import grit.slack.edge.{Backfill, SlackEdge}

import RunChoices.*
import Clearances.*
import ServedEdges.*
import Backfills.*

// doc-length: the program's manual, naming every variable and mode it reads
/** grit, against the Postgres named by `GRIT_DATABASE_*` (see [[DbConfig]]). The model is
  * called when `OPENROUTER_API_KEY` or `ANTHROPIC_API_KEY` is set, through OpenRouter, or
  * through Anthropic's own API for a pair at `api.anthropic.com` ([[grit.models.Keys]]; a pair whose
  * gateway's key is unset refuses the start): each role's model, budget and upstream as
  * the seed catalog's policy ([[Seed]]) says, overridden for the run by the role's variables
  * ([[ModelRole]], [[OpenRouterConfig.policy]]) and the turn's reasoning replay by `GRIT_REPLAY`
  * ([[OpenRouterConfig.ReplayVar]]), its route laying an effort over its pin's unless
  * `GRIT_EFFORT_ROUTING` is `held` (`routed`, the default; [[grit.core.allot.EffortRouting]]),
  * and its tool schemas strict when the turn's
  * pair is known to enforce them. The stub otherwise, answering turns after `GRIT_STUB_DELAY_MS`
  * (default 0). Each turn's window fits in `GRIT_WINDOW_TOKENS`
  * estimated tokens (default [[LinearAssembler.DefaultBudget]]) and is chosen by
  * `GRIT_ASSEMBLER`: `retrieval` (the default), the recent turns that fit in
  * `GRIT_TAIL_TOKENS` (default [[RetrievalAssembler.DefaultTail]]) plus the earlier turns a
  * written query finds ([[RetrievalAssembler]]); or `linear`, the recent turns that fit. Every variable
  * may come from a `.env` file instead ([[DotEnv]]). Each message is placed on the
  * conversation's agenda by Jev when `JEV_API_KEY` is set ([[JevConfig]]); without it, by
  * the stub classifier when `GRIT_STUB_TOPICS=1` (for the gate), and otherwise by none,
  * which leaves each message in the item it is in. The TUI starts in the theme
  * `GRIT_THEME` names, or else the one last chosen with `/theme` ([[Prefs]]). Each turn's
  * model is offered the tools `GRIT_TOOLS` names ([[Offered]]: `read`, `all`, or `allowlist`,
  * whose `write`, `edit` and `run` ask no one and whose `run` starts only what
  * [[Offered.ReferenceAllowlist]] lists, ADR 0055) in at most
  * `GRIT_TOOL_ROUNDS` model calls (default [[DefaultToolRounds]], at least 2), the last with
  * tools off, each request's input within [[RunChoices.InputLimit]]. The coding tools are hosted (ADR 0017): offered only when an edge serves the
  * conversation's directory, and run by that edge. The TUI is the edge for the directory it
  * runs in, with its instruction files; a command it runs sees only the environment
  * `LocalShell` passes. With `GRIT_SCOUT` set to the absolute path of a scout binary, the TUI
  * also starts it (`<path> mcp`) and serves its tools at `service:scout`, reached from every
  * directory's conversations, each call answered about the asking conversation's own directory,
  * its results believed at member ([[ChatEdges]]); a relative path, or a binary that cannot be
  * started or lists no tool, refuses the start. Each turn's model is offered `file_read`, more of a file an edge kept
  * in the file area (ADR 0045), whose bytes are kept in `GRIT_FILES_DIR` (default a directory
  * of the machine's temporary directory named for the database), each for `GRIT_FILES_EXPIRY`
  * (default 24 hours, at least a minute), read as [[Defaults]] reads PDFs, Word and Excel
  * files. The engine sweeps every `GRIT_SWEEP` (default
  * [[DefaultSweep]]), asking the same classifier as the placer whether anyone is waiting on
  * each quiet period ([[Settle]]), closing each period whose deadline has come ([[Close]]), its
  * closing written by the summary role and gated by that classifier, and posting each closed
  * period to the plugins `GRIT_PLUGINS` turns on ([[pluginChoice]], [[Posting]]; with
  * Digest on, each turn's model is offered `recent_activity`; with the reminders on,
  * `remind_me`, `reminders` and `cancel_reminder`; with knowledge on, a card of each Markdown
  * file, and of each directory holding one, of the GitHub repository `GRIT_GITHUB_OWNER`/`GRIT_GITHUB_REPO` at
  * `GRIT_GITHUB_REF`, and of each Doc, Sheet and text file of Drive's shared drives at each
  * label `GRIT_DRIVE_CARD_LABELS` lists, synced daily, [[knowledge]]; with standing on, one
  * document of each close's person- and tool-established Standing lines but reminders'). When a period is asked about
  * and closes, what its balance holds, and how a window weights its own conversation against
  * what it draws on elsewhere, are data in the database: on every start the engine writes them
  * from `GRIT_IDLE`, `GRIT_SETTLE`, `GRIT_RESOLVE_AT`, `GRIT_ASKS`, `GRIT_RETENTION`,
  * `GRIT_LEDGER`, `GRIT_BALANCE` and `GRIT_WEIGHT` ([[LifecycleEnv.of]]), and logs them; `/set`
  * (or SQL) changes them from the next sweep and turn on, until the next start. The email
  * domains `GRIT_CLAIMED_DOMAINS` lists ([[Claimed]]) are the deployment's own; serving
  * Slack, it trusts Slack to say who the people of the workspace its bot token is installed in
  * are ([[SlackEdge.installedIn]]), and no one otherwise; `grit serve` and `grit backfill` end
  * what its identities no longer trust as they start, and the chat and a run with arguments
  * end nothing ([[ownEngine]]).
  *
  * One grit runs the engine of a database (ADR 0015): a second, in either mode, attaches to
  * it: its TUI serves its own directory and shows its conversations, the header saying
  * `attached`, and the status line `engine gone` while no engine runs; its messages are
  * then kept, and their turns run when one does.
  *
  *   - **No arguments: the chat TUI**, over the conversation `GRIT_SESSION` names
  *     (default `default`) in the directory grit runs in: the same name in another
  *     directory is another conversation. Logs go to `GRIT_LOG` (default `grit-tui.log` in the temp
  *     directory), never to the screen.
  *   - **`serve` alone: `grit serve`**, the engine of the database and the Slack edge in its
  *     process ([[Kit.serve]], [[SlackEdge.serving]]; ADR 0060), over Socket Mode with `SLACK_BOT_TOKEN` and
  *     `SLACK_APP_TOKEN`, until stopped. It hears every channel, public or private, its bot is
  *     invited to, what is not said to it included, until the bot is removed. When the bot joins a
  *     channel it hears what was said there before, never answering it: the newest
  *     `GRIT_BACKFILL_MESSAGES` (default 100) of the `GRIT_BACKFILL_DAYS` (default 2) before
  *     the join, for at most `GRIT_BACKFILL_JOINS_PER_DAY` (default 10) joins a day, and none
  *     while the day's spend is over `GRIT_DAILY_USD` ([[backfill]], [[Backfill]]). It answers the slash command
  *     `GRIT_SLACK_COMMAND` names (default `/grit`, as registered for the Slack app) to its
  *     asker alone ([[SlackEdge.command]]), and notes under a reply answered above standard what
  *     `GRIT_SLACK_REPLY_NOTE` says ([[replyNote]]: `off`, `strength` by default, or
  *     `strength-cost`), and records a channel's messages as `GRIT_SLACK_CONVERSATIONS` says
  *     ([[slackConversations]]: `threads` by default, or `rooms`, ADR 0060), as `grit backfill`
  *     does; the Slack users `GRIT_ADMINS` names (ids,
  *     comma-separated) administer ([[visibility]]), and with none it says at start that no one
  *     can lower a room's label, label a public channel or set a room's baseline. Its tools are `read`'s, as in a run with arguments:
  *     nothing in Slack answers a gated call yet, so `GRIT_TOOLS=all` is refused. With
  *     `GRIT_TOOLS=allowlist`, anyone who can address it, in a conversation working in a
  *     directory an edge serves, drives `write`, `edit` and the listed commands on this
  *     machine with no prompt (ADR 0055). It never
  *     attaches: another grit holding the database's engine stops it. Give it a database of
  *     its own (`GRIT_DATABASE_URL`): everyone in the workspace sees what that database holds.
  *     With `GITHUB_MCP_TOKEN` set it also serves GitHub's read-only tools at
  *     `service:github`, and every Slack conversation works there ([[github]]): from the MCP
  *     server at `GRIT_GITHUB_MCP_URL` (default [[GithubUrl]]), the tools `GRIT_GITHUB_TOOLS`
  *     names (comma-separated; default [[GithubTools]]). It refuses to start when that server
  *     cannot be reached, refuses the token, or offers none of those tools. With
  *     `GRIT_DRIVE_SA_KEY` set, the path of a service account's key file, it also serves
  *     Drive's files at `service:drive` ([[drive]]), offered to every Slack conversation's
  *     turns addressed to grit, its folders named in the slash command by their links; it
  *     refuses to start when the key's file cannot be read or Drive refuses the key. With
  *     `GRIT_CONSOLE_SITE` set, a Search Console property as Google names it
  *     (`sc-domain:example.com` or `https://www.example.com/`), it also serves that property's
  *     search traffic at `service:search_console` ([[console]]), offered as Drive's is and read
  *     with `GRIT_DRIVE_SA_KEY`'s service account, which an owner adds to the property as a
  *     Restricted user; it refuses to start when that key is unset or cannot be read, or the
  *     account cannot read the property. With `GRIT_ANALYTICS_PROPERTIES` set, comma-separated
  *     `name=id:what it holds` (`shop=123456789:the shop's visits`), it also serves those GA4
  *     properties' reports at `service:analytics` ([[analytics]]), offered and read as Search
  *     Console's are, the account a Viewer on each property; it refuses to start when an item
  *     is malformed, that key is unset or cannot be read, or a property cannot be read.
  *   - **`backfill` alone, or with `--yes`: `grit backfill`**, run before `grit serve` on its
  *     database ([[Kit.catchUp]], [[SlackEdge.backfill]]; ADR 0020): what each channel its bot is in said over
  *     the last `GRIT_BACKFILL_DAYS` (default 2) that grit has not recorded, heard at the time
  *     it was said, and closed as it would have closed. It prints each channel's estimate and the
  *     label it is heard at, and asks before hearing anything (`--yes` does not ask); nothing caps what it spends. It
  *     takes serve's tokens and variables, and, like serve, never attaches. Threads still
  *     inside idle are left for serve.
  *   - **`backfill topics --days N [--per-run n] [--yes]`: `grit backfill topics`**, the
  *     topics plugin's job run for each of the N days before today (1 to
  *     [[TopicDocuments.BackfillMost]]), oldest first, at
  *     each of its labels, one run at a time, on serve's database ([[Kit.runOnce]],
  *     [[TopicDocuments.backfill]]), at most `n` topics a run ([[TopicDocuments.PerRun]] when
  *     absent): how a topic data version's reset completes. It prints the database and asks
  *     before running, with the most it may cost ([[TopicDocuments.backfillQuestion]]; `--yes` does not ask),
  *     then each run's line and the spend (`nothing ran` when declined). A day run again
  *     writes only what changed. Refused while serve runs, and on a database serve never ran
  *     this deployment on. A nightly run that comes due meanwhile runs too; a topic both write
  *     is left to the next run.
  *   - **`cache-report [conversation-id]`: `grit cache-report`**, how the conversation's turns
  *     used the provider's prompt cache ([[Kit.cacheReport]]), printed: each turn's carry or
  *     why it drew afresh, its share of input read from the cache and the gap since the turn
  *     before, and each call's tokens and cost. With no id, the conversation the chat holds in
  *     the working directory under `GRIT_SESSION` ([[Kit.find]]); refused when no chat was held
  *     there. It only reads, beside a running grit or none, never starts the engine, and never
  *     creates the conversation.
  *   - **`machine <name>`: `grit machine`**, the workflows of the machine `<name>` on the
  *     database another process is the engine of ([[Kit.serveMachine]]; ADR 0070): the runs of
  *     each repository the deployment declares on that machine, each served by an edge of its
  *     own, until stopped, reopening after a lost lock or the engine's restart. Refused when
  *     `<name>` is no machine's name, when the deployment hosts nothing there or it is the
  *     engine's, and when the engine last started under another build, version or compartments.
  *   - **`work [--in <repository> [--run <name>]] [--check '<command>'] <file>` or `work --dry <file>`: `grit work`**, the file's text said once to grit
  *     in the directory grit runs in, under `GRIT_SESSION`, with that directory's edge served
  *     as the chat serves it ([[ChatEdges.serving]]): the tools `GRIT_TOOLS` names, as in a run
  *     with arguments, its instruction files, and scout's tools when `GRIT_SCOUT` is set; its
  *     turn briefed for one task ([[grit.core.recipe.TurnRecipe.Tasked]]). Each
  *     model call is printed as it is sent and again once answered, with its input, cache reads
  *     and writes, output and cost ([[grit.core.provider.CallLine.answered]]); then its turn and reply, as for a
  *     message. While a turn ends at its window's limit, the task goes on in a new turn rooted
  *     on grit's continuation note, up to `GRIT_WORK_TURNS` turns (default
  *     [[Work.DefaultTurns]]). With `--check`, a turn that ends with a reply and no request to
  *     go on is followed by the command, run with `sh -c` in that directory for at most
  *     [[grit.core.store.WentOn.CheckLongest]], seeing only the variables a coding tool's
  *     command sees ([[grit.host.checkout.LocalShell.passed]]): exit 0 ends the task; a failure
  *     goes on in a new turn shown the end of its output, under the same cap, and stops when it
  *     fails with the same output twice running. The same text said again in the same directory and session
  *     awaits the turns it started, so a `grit work` restarted mid-turn resumes where it stopped,
  *     running no check a later turn already followed. It exits 0 when the task ended with a
  *     reply (and its check passed), 1 when a turn left no reply or its check failed for good or
  *     could not run, 2 when the file cannot be read. A command the turn left
  *     running, or a check, ends with it; a signal leaves either to the next start's sweep in
  *     the directory. With `--dry`, nothing is said and no model is called: it prints the turn's
  *     first model call as a dry rehearsal shows it ([[Work.shown]]), every part whole, over the
  *     same composition; it is refused while a model key is set, so it cannot spend. With
  *     `--in <repository>`, the text is said as a run of work in that repository
  *     ([[grit.core.store.Origin.Work]]): `--run <name>` names the run, else [[WorkName.named]] of
  *     the text, so the same text said again resumes it. The repository is one
  *     `GRIT_REPOSITORIES` declares (`name=path`, its clone on this machine; [[RepositoriesEnv]]),
  *     and the run works in its own working copy of the clone, on the branch `grit/<run>` under
  *     `GRIT_COPIES`, held while it runs; its check runs there. Its tools default to `allowlist`,
  *     not `read`: the run is there to change its copy and commit, and nobody can approve a
  *     call. It runs only on an engine this process starts, whose deployment believes the
  *     repository's files at member ([[Clearances.caps]]). A repository not declared, or a
  *     clone that is no directory, is refused before anything runs. When
  *     `GRIT_REMOTE_REPOSITORIES` names a GitHub repository for it (`name=owner/repo`), the run
  *     may offer its branch there as a pull request, pushed and opened with the token
  *     `GRIT_REMOTE_REPOSITORY_TOKEN` holds, and a new branch is cut only when the clone's
  *     origin is that repository ([[RemoteRepositories]]).
  *   - **Other arguments: each is a message**, answered by one turn and printed. Repeat a
  *     message to watch a redelivery come back as the same turn; run again to watch
  *     finished turns replay without calling the model. Nothing here answers a gated call,
  *     so `GRIT_TOOLS=all` is refused; `allowlist`, which asks no one, is not.
  */
object Main {

  /** The argument runs share one conversation, apart from any TUI session. */
  private[main] val RunOrigin: Origin = Origin.Task("m0", "main")

  /** The program `grit work`'s refusals name: `grit`. */
  private val Program: String = "grit"

  def main(args: Array[String]): Unit = {
    // A refusal before anything runs ends with status 2; a failure once it runs, with 1.
    val exitOnLeft = Exit.process("[main]", 2)
    val failed = Exit.process("[main]", 1)
    val tui = args.isEmpty
    // `grit serve` alone: the engine and the Slack edge (a lone message "serve" is this).
    val serving = args.sameElements(Array("serve"))
    // `grit backfill`, and `--yes` to hear without asking.
    val backfilling =
      args.sameElements(Array("backfill")) || args.sameElements(Array("backfill", "--yes"))
    val slack = serving || backfilling
    // `grit backfill topics --days N [--per-run n] [--yes]`: the topics job for past days.
    val topicsBackfill: Option[BackfillTopics] =
      if (args.take(2).sameElements(Array("backfill", "topics")))
        Some(exitOnLeft(backfillTopics(args.drop(2).toVector)))
      else None
    val reported = cacheReported(args.toVector)
    // `grit machine <name>`: that machine's workflows, beside the engine another process runs.
    val machine: Option[MachineName] =
      if (args.headOption.contains("machine"))
        Some(exitOnLeft(args.toVector match {
          case Vector(_, name) => MachineName.of(name)
          case _ => Left("usage: grit machine <name>")
        }))
      else None
    // `grit work <file>` or `grit work --dry <file>`: one text said in this directory, or with
    // `--in`, in a run of work in a declared repository's working copy.
    val working: Option[Work.Asked] =
      if (args.headOption.contains("work"))
        Some(exitOnLeft(Work.asked(Program, args.toVector.drop(1))))
      else None
    val env = exitOnLeft(DotEnv.loadDefault(sys.env))
    val log = env.getOrElse(
      "GRIT_LOG",
      Launch.temp.resolve("grit-tui.log").toString
    )
    // Before anything loads slf4j (DBOS does): a log line on stderr would paint over the
    // screen, or interleave with the cache report's lines.
    if (tui || reported.nonEmpty) {
      val _ = System.setProperty("org.slf4j.simpleLogger.logFile", log)
    }
    // The Slack SDK logs request bodies at debug: never below info.
    if (slack) { val _ = System.setProperty("org.slf4j.simpleLogger.log.com.slack.api", "info") }
    // The deployment's one redaction, over every secret `.env` and the environment hold.
    val redaction = Redaction.of(env)
    org.slf4j.LoggerFactory.getLogger("grit.main").info(redaction.described)

    val offered = exitOnLeft(
      toolChoice(
        env,
        if (tui) ToolsFor.Chat
        else if (working.exists(_.in.nonEmpty)) ToolsFor.Copy
        else ToolsFor.Run
      )
    )
    // What each allowlisted commit must pass first, when GRIT_COMPILE names it.
    val compile = exitOnLeft(compileChoice(env, offered))
    // The chat and `grit work` also serve scout's tools when GRIT_SCOUT names its binary.
    val scoutServer = if (tui || working.nonEmpty) exitOnLeft(ChatEdges.scout(env)) else None
    // `grit serve` also serves GitHub's tools when GITHUB_MCP_TOKEN is set, Slack's
    // conversations working there.
    val githubEdge = if (serving) exitOnLeft(github(env)) else None
    // And Drive's, when GRIT_DRIVE_SA_KEY is set, its folders named in Slack's commands.
    val driveEdge = if (serving) exitOnLeft(drive(env, KeyFiles.Local)) else None
    // And Search Console's, when GRIT_CONSOLE_SITE names a property.
    val consoleEdge = if (serving) exitOnLeft(console(env, KeyFiles.Local)) else None
    // And Analytics', when GRIT_ANALYTICS_PROPERTIES lists its properties.
    val analyticsEdge = if (serving) exitOnLeft(analytics(env, KeyFiles.Local)) else None
    val beside: Vector[Beside] = driveEdge.toVector ++ consoleEdge ++ analyticsEdge
    val edges: Vector[ServedEdge] =
      // Slack's slash command, GRIT_SLACK_COMMAND, as registered for its app.
      (if (slack)
         Vector(
           SlackEdge.serving(
             exitOnLeft(slackCommand(env)).naming(
               PlaceNames.of(driveEdge.map(_.names).toVector)
             ),
             exitOnLeft(Backfill.read(env)),
             exitOnLeft(replyNote(env)),
             exitOnLeft(slackConversations(env))
           )
         )
       else Vector.empty) ++ githubEdge.map(_.edge) ++ beside.map(_.edge)
    // Days begin at this machine's midnight (OpenRouter's own daily figure is UTC's).
    // Serving Slack, the workspace its bot token is installed in is trusted to say who its
    // people are.
    val slackIn =
      if (slack) Some(exitOnLeft(SlackEdge.installedIn(env).left.map(_.message))) else None
    val (worksIn, reaches) = links(githubEdge, beside)
    // The clones `grit work --in` runs in, each compiled and read as a run here is; nothing else
    // this deployment runs works in a clone, so nothing else reads them.
    val repositories =
      if (working.exists(_.in.nonEmpty))
        exitOnLeft(
          Deploying.clones(env, compile, scoutServer.map(_ => Offered.ReferenceSources))
        )
      else Vector.empty
    val deployment =
      exitOnLeft(
        Deploying.deployment(
          env,
          offered,
          edges,
          worksIn,
          java.time.ZoneId.systemDefault(),
          slackIn,
          reaches,
          // `grit work` says one task, with no conversation to recall or person to explain grit
          // to: its turn is briefed for it (ADR 0056).
          if (working.nonEmpty) TurnRecipe.Tasked else TurnRecipe.Shipped,
          repositories
        )
      )
    val secrets = exitOnLeft(Secrets.of(env, deployment).left.map(_.message))
    val config = secrets.database
    val budget = deployment.assembly match {
      case Assembly.Retrieval(window, _) => window
      case Assembly.Linear(window) => window
    }
    // The checkout the turn's tools read is the one grit runs in, its links resolved, so a
    // directory is one place however it was reached.
    val root = exitOnLeft(
      scala.util
        .Try(java.nio.file.Path.of("").toAbsolutePath.toRealPath())
        .toEither
        .left
        .map(e => s"the working directory cannot be read: $e")
    )
    val directory = exitOnLeft(Directory.of(root.toString))
    val session = env.getOrElse("GRIT_SESSION", "default")
    val origin = if (tui || working.nonEmpty) Origin.Tui(directory, session) else RunOrigin
    val prefsFile = PrefsEnv.path(env)
    val startTheme = exitOnLeft(theme(env, prefsFile.fold(Prefs.empty)(Prefs.load)))
    // The stub answers the turn after GRIT_STUB_DELAY_MS, a slow model to watch for free.
    val stubDelay = exitOnLeft(whole(env, StubDelayVar, 0L))
    val modelName = secrets.keys.fold(StubProvider.Model)(_ =>
      ModelId.value(deployment.policy.turn.first.assignment.ref.model)
    )
    // A run with arguments prints each model call, so a replayed turn is visibly one that
    // did not call.
    val run = Launch.Run(announced = !tui, stubDelay)

    // This process, as the engine's row and this edge's registration name it.
    val identity = LocalMachine.identity()
    // The process's own time and fresh values, read here at its root and passed down.
    val clock: Clock^ = Clock.system() // clock-check: the reference deployment's composition root
    val fresh: Fresh^ = Fresh.random()
    // The machine guard's classifier, asked at each call's classification.
    val guarding: grit.core.classify.ClearedClassifier^ = Launch.guarding(deployment, secrets)
    val failure: Option[String] =
      if (serving) {
        // Who may lower a label or label a public channel, said before serving starts.
        unadministered(exitOnLeft(admins(env))).foreach(line =>
          System.err.println(exitOnLeft.line(line))
        )
        // Which roles a labelled room cannot call, said before serving starts.
        if (env.contains(Variable.value(OpenRouterConfig.KeyVar)))
          uncleared(deployment.policy).foreach(line => System.err.println(exitOnLeft.line(line)))
        Kit.serve(deployment, env).left.map(_.message).swap.toOption
      } else if (machine.nonEmpty)
        machine.flatMap(m => Kit.serveMachine(deployment, m, env).left.map(_.message).swap.toOption)
      else if (topicsBackfill.nonEmpty)
        topicsBackfill.flatMap(b =>
          topicsBackfilled(
            deployment,
            env,
            b,
            java.time.LocalDate.ofInstant(clock.now(), java.time.ZoneId.systemDefault()),
            clock.now()
          ).swap.toOption
        )
      else if (reported.nonEmpty)
        reported.flatMap { named =>
          // With no id, the conversation the chat holds here, never created by asking.
          named
            .fold(Kit.find(deployment, secrets, Origin.Tui(directory, session), clock))(id =>
              Right(Some(id))
            )
            .left
            .map(_.message)
            .flatMap(
              _.toRight(
                s"no chat has been held in ${Directory.value(directory)} yet (session $session)"
              )
            )
            .flatMap(id =>
              Kit
                .cacheReport(deployment, secrets, id, clock)
                .map(_.foreach(println))
                .left
                .map(_.message)
            )
            .swap
            .toOption
        }
      else if (backfilling)
        Backfill
          .days(env)
          .flatMap(days => slackConversations(env).map(days -> _))
          .flatMap { (days, conversations) =>
            Kit
              .catchUp(
                deployment,
                SlackEdge.backfill(days, conversations),
                env,
                agreed(args.contains("--yes")),
                println
              )
              .left
              .map(_.message)
          }
          .swap
          .toOption
      else if (working.nonEmpty)
        working.flatMap { asked =>
          if (asked.dry && secrets.keys.nonEmpty) exitOnLeft(Left(Work.keyed(Program)))
          val text = exitOnLeft(Work.text(Program, asked.file))
          val cap = exitOnLeft(Work.turns(env))
          // A command the turn left going, or a check, ends with the run; a signal leaves it to
          // the next start's sweep in this directory, or in the run's working copy.
          asked.in match {
            case None =>
              // grit work runs on whichever engine holds the database, this process's or
              // another's.
              val under =
                Work.Under(
                  deployment,
                  secrets,
                  Work.Where.At(origin, root),
                  sys.env,
                  redaction,
                  stubDelay.millis,
                  _ => Right(())
                )
              exitOnLeft(
                ChatEdges
                  .serving(
                    directory,
                    root,
                    offered,
                    scoutServer,
                    redaction,
                    clock,
                    fresh,
                    guarding,
                    deployment.visibility.clearances,
                    compile,
                    None
                  ) { here =>
                    Work.run(asked, text, cap, under, here, clock, fresh, println)
                  }
              ).swap.toOption
            case Some(in) =>
              val declared = exitOnLeft(RepositoriesEnv.declared(env))
              val cloned = exitOnLeft(RepositoriesEnv.clone(env, declared, in.repository))
              val remote = exitOnLeft(RepositoriesEnv.remotes(env, declared)).get(in.repository)
              val target: Option[PushTarget^] = remote match {
                case Some(full) => Some(exitOnLeft(RemoteRepositories.target(env, full, clock)))
                case None => None
              }
              val pushing: Option[Pushing^] = (remote, target) match {
                case (Some(full), Some(t)) =>
                  Some(
                    exitOnLeft(
                      RemoteRepositories.pushing(env, sys.env, full, cloned.at, t, redaction)
                    )
                  )
                case _ => None
              }
              val copies: WorkingCopies^ = LocalEdge.copies(
                cloned,
                redaction,
                clock,
                pushing match {
                  case Some(p) => Some(p.branches)
                  case None => None
                },
                line => println(line)
              )
              val work = in.run.getOrElse(WorkName.named(text))
              exitOnLeft(
                ChatEdges
                  .serving(
                    directory,
                    root,
                    offered,
                    scoutServer,
                    redaction,
                    clock,
                    fresh,
                    guarding,
                    deployment.visibility.clearances,
                    compile,
                    Some(copies),
                    pushing
                  ) { here =>
                    // Built here, where its copies are: a run in a copy is one of this engine's.
                    Work.run(
                      asked,
                      text,
                      cap,
                      Work.Under(
                        deployment,
                        secrets,
                        Work.Where.Copy(copies, work, pushing),
                        sys.env,
                        redaction,
                        stubDelay.millis,
                        RepositoriesEnv.startedHere
                      ),
                      here,
                      clock,
                      fresh,
                      println
                    )
                  }
              ).swap.toOption
          }
        }
      else if (tui) {
        // The lock first, before anything paints (ADR 0015): held, this grit is the engine;
        // refused, it attaches to the one that holds it, and serves its own directory.
        // A command a run left going ends with the chat; a signal leaves it to the next start's
        // sweep in its checkout.
        exitOnLeft(
          ChatEdges.serving(
            directory,
            root,
            offered,
            scoutServer,
            redaction,
            clock,
            fresh,
            guarding,
            deployment.visibility.clearances,
            compile,
            None
          ) { here =>
            val opener = Kit.console(deployment, secrets, stubDelay.millis, clock, here) match {
              case Right(found) => found
              case Left(refused) => failed.refuse(refused.message)
            }
            Chat.run(
              opener,
              origin,
              model = modelName,
              session = s"$session · ${written(root)}",
              startTheme,
              budget,
              CharEstimate,
              prefs = prefsFile,
              log = Some(java.nio.file.Path.of(log)),
              clock,
              fresh
            )
          }
        )
        None
      } else
        Kit.open(config, deployment, clock) match {
          case Left(Unopened.Lock(NotTaken.Held(_) | NotTaken.HeldUnnamed)) =>
            // Another grit runs the engine: its turns are sent to it, as a TUI's are.
            val link =
              Link.attach(
                config,
                deployment.runsUnder,
                identity,
                deployment.budget,
                deployment.visibility,
                deployment.machines,
                clock
              )
            try say(link, args.toList)
            finally link.close()
          case Left(refused) => Some(refused.message(clock.now()))
          case Right(engine) =>
            try say(ownEngine(engine, deployment, secrets, run), args.toList)
            finally {
              // DBOS's threads are non-daemon: a throw that skips this leaves the JVM, and
              // mill, waiting forever.
              engine.close()
            }
        }

    if (tui) println(s"[main] log: $log")
    failure.foreach(failed.refuse)
  }

  /** `engine`, the database's engine this process holds for the chat or a run with arguments,
    * with `deployment`'s workflows launched ([[Kit.launch]]). It ends no attestation, whatever
    * `deployment` trusts: only `grit serve` and `grit backfill` do, since they alone serve the
    * Slack attester, and a chat's environment may claim other domains than theirs. Throws as
    * [[Kit.launch]] does.
    */
  private[main] def ownEngine(
      engine: Engine^,
      deployment: Deployment,
      secrets: Secrets,
      run: Launch.Run
  ): Engine^{engine} =
    Kit.launch(engine, deployment, secrets, run)

  /** Each message answered by one turn, printed. */
  private[main] def say(engine: Link^, messages: List[String]): Option[String] = {
    val started = messages.map { text =>
      for {
        // The text is its own source id, so repeating a message redelivers it.
        turn <- engine.inbox.ingest(
          RunOrigin,
          SourceId(text),
          Message.User(text),
          Account.Local,
          None
        )
        _ <- engine.inbox.startTurn(turn)
      } yield turn
    }
    started.collectFirst { case Left(error) => error } match {
      case Some(error) => Some(InboxError.told(error))
      case None =>
        started.collect { case Right(turn) => turn }.distinct.foreach { turn =>
          val outcome = engine.awaitTurn(turn)
          val reply = Reply.of(engine, turn).fold(identity, _.getOrElse("(no reply)"))
          println(s"[main] ${describe(turn)} -> $outcome: $reply")
        }
        None
    }
  }

  /** `dir` as the header shows it: under the home directory as `~/…`. */
  private[main] def written(dir: java.nio.file.Path): String = {
    val home = sys.props.get("user.home").map(java.nio.file.Path.of(_))
    home
      .filter(h => dir.startsWith(h) && dir != h)
      .fold(dir.toString)(h => s"~/${h.relativize(dir)}")
  }

  private[main] def describe(turn: TurnRef): String =
    grit.core.id.WorkflowId.value(turn.workflowId)
}
