package grit.kit.run

import java.nio.file.Path
import java.time.Instant

import grit.act.moves.{MoveRecords, MovesEnv, Occasioning}
import grit.act.phase.{Placing, SpawnEnv}
import grit.assembly.estimate.CharEstimate
import grit.assembly.linear.LinearAssembler
import grit.assembly.retrieval.RetrievalAssembler
import grit.core.act.Dreaming
import grit.core.admin.Administration
import grit.core.classify.ClearedClassifier
import grit.core.clock.{Clock, Fresh}
import grit.core.context.ContextAssembler
import grit.core.durable.Durable
import grit.core.edge.ServedEdge
import grit.core.files.{FileArea, Files, PieceKeeper}
import grit.core.host.{AbsPath, Admissions, MachineName, RemoteRepository}
import grit.core.id.{EdgeName, JobName, PluginName, ShadowName, TurnRef, WorkflowId}
import grit.core.job.{NotOwn, ScheduleDesk, ScheduleStore}
import grit.core.message.Message
import grit.core.model.{Catalog, ModelSettings, Pinned}
import grit.core.need.{Needs, Unneeded}
import grit.core.period.{LifecycleSettings, Probability}
import grit.core.persona.Persona
import grit.core.place.{Place, Repository, Weight}
import grit.core.plugin.Plugin
import grit.core.provider.{CallLine, ModelRequest, Models, Provider, ProviderError}
import grit.core.speech.Unprompted
import grit.core.stitch.{StitchReads, StrandExcerpts, StrandShelf, Tuning as StitchTuning}
import grit.core.store.{Askers, Db, Jot, LifecycleStore, StoreError}
import grit.core.tool.{SetRefusal, Tool, Toolbox}
import grit.core.visibility.Subject
import grit.dbos.engine.{Engine, Executes, Runtime, Stores}
import grit.dbos.sql.DbConfig
import grit.edge.http.Listen
import grit.edge.machine.{Client, MachineListener}
import grit.host.blobs.LocalBlobs
import grit.host.checkout.{LocalResourceRequests, Redaction}
import grit.host.machine.{LocalAdmissions, LocalListening}
import grit.job.clock.ClockEdge
import grit.job.run.{Run as JobRun, RunEnv, RunRecords}
import grit.kit.deployment.{Assembly, Deployment, Desks, Offered, Placer, PluginBinding}
import grit.kit.environment.Secrets
import grit.lifecycle.close.{Close, CloseEnv, CloseRecords}
import grit.lifecycle.post.{PostEnv, Posting}
import grit.lifecycle.settle.{Settle, SettleEnv, SettleRecords}
import grit.lifecycle.shadow.{Shadow, ShadowAsking, ShadowEnv, ShadowVariant}
import grit.lifecycle.stitch.{Stitch, StitchEnv}
import grit.lifecycle.triage.{Mentions, Triage, TriageEnv, TriageRecords}
import grit.models.{
  CatalogModels,
  JevClassifier,
  JevConfig,
  PricedByStart,
  Seed,
  StubClassifier,
  StubModels
}
import grit.std.either.Proven
import grit.tools.{
  About,
  Administering,
  Cleared,
  Coding,
  FileReading,
  MessageIds,
  Probes,
  Tuning,
  Versioning
}
import grit.turn.{
  Spawnable,
  Turn,
  TurnEnv,
  TurnHosting,
  TurnRecords,
  TurnRouting,
  TurnSessions,
  TurnSpeech,
  TurnStitching,
  TurnTally,
  TurnTooling,
  TurnWeighing
}

/** The engine's workflows, launched on an open engine the same way by every way grit runs:
  * the chat, a run with arguments, `grit serve` and a catch-up.
  */
private[grit] object Launch {

  // Lazy: a chat reads `temp` for its log file's path before setting it, and a logger made
  // here would load slf4j first, writing every log line onto the screen.
  private lazy val Log = org.slf4j.LoggerFactory.getLogger("grit.launch")

  /** What a process wants beside its deployment: whether each model call is printed with
    * the model it goes to, and once answered with what it consumed (`announced`: a run with
    * arguments or `grit work`, where a replayed turn is then visibly one that did not call), how
    * long the stub model waits before it answers, in milliseconds (`stubDelay`; the stub answers
    * only without OpenRouter's key), and whether its edges host the deployment's repositories
    * (`hosts`, [[Deployment.hosted]]): a served deployment's do.
    */
  final case class Run(announced: Boolean, stubDelay: Long, hosts: Boolean = false)

  object Run {

    /** A served deployment's: nothing printed, the stub answering at once, its repositories
      * hosted ([[Kit.opened]]).
      */
    val Served: Run = Run(announced = false, stubDelay = 0, hosts = true)
  }

  /** `engine`, opened on `s.database`, logged first as `database: <host:port/name>` (its
    * [[grit.dbos.sql.DbConfig.endpoint]], never its login), with `d`'s lifecycle settings written
    * over those its database keeps (logged as they stand after), its declared schedules made the stored ones ([[reconcile]]), and its
    * workflows launched on it, each job's run by `d.allJobs`, sweeping every `d.sweep` and
    * starting what the schedules have waiting every [[ClockEdge.Every]] when `sweeping`
    * (otherwise its caller sweeps it, and nothing starts a schedule's slot): the assembler reads
    * its stores, and the models its kept model settings, OpenRouter's under `d.policy` when `s`
    * holds its key, the stub's otherwise. Each plugin's tools write its schedules through a
    * desk of its own jobs. Throws when the settings or the declared schedules cannot be
    * written, when the
    * seed catalog cannot be read or the tools repeat a name (faults of the build no setting
    * can cause), or when the kept model settings cannot be read. `finished` is told each
    * turn's [[TurnTally.line]] when its workflow's body returns (again if a recovered turn's
    * body returns again), or, when the tally cannot be read, what the body returned and why.
    * Its workflows, the clock edge and the declared schedules tell the time by
    * [[Engine.clock]], as the sweep and the plugins' desks do. Its answer is the file area its
    * turns read files from ([[area]]), for its edges to keep files in.
    */
  def apply(
      engine: Engine^,
      d: Deployment,
      s: Secrets,
      run: Run,
      sweeping: Boolean,
      finished: String => Unit
  ): FileArea^ = {
    val area = fileArea(engine, d, s)
    launched(engine, d, s, run, finished, area)
    if (sweeping) swept(engine, d, area)
    area
  }

  /** `engine`'s file area for `d`, as [[apply]] makes it, after logging `database: <endpoint>`;
    * nothing launched, so an edge can keep files in it before [[launched]] runs anything.
    * Throws when its directory cannot be made ([[area]]).
    */
  private[grit] def fileArea(engine: Executes^, d: Deployment, s: Secrets): FileArea^ = {
    Log.info(s"database: ${s.database.endpoint}")
    area(engine, d, filesDir(s.files, s.database, temp))
  }

  /** The JVM's temporary directory (`java.io.tmpdir`). */
  private[grit] def temp: Path = Path.of(System.getProperty("java.io.tmpdir"))

  /** `d`'s workflows launched on `engine` as [[apply]] launches them, over `files`, the area
    * [[fileArea]] made for it, sweeping nothing. Throws as [[apply]] does.
    */
  private[grit] def launched(
      engine: Executes^,
      d: Deployment,
      s: Secrets,
      run: Run,
      finished: String => Unit,
      files: FileArea^
  ): Unit = {
    val reached: Models = s.keys match {
      case None => new StubModels(run.stubDelay)
      case Some(keys) =>
        // The catalog is bundled (CatalogModelsTests reads it): a Left is a fault of the build.
        val seed = Proven.right(Seed.catalog)
        PricedByStart.over(
          new CatalogModels(
            keys,
            seed.withPolicy(d.policy),
            engine.db,
            engine.modelSettings
          ),
          engine.clock
        )
    }
    asking(
      engine,
      d,
      variants(d, s),
      if (run.announced) announced(reached) else reached,
      classifier(d, s),
      weighing(d, s),
      files,
      finished,
      run.hosts
    )
  }

  /** `engine`, launched over `files` ([[launched]]), swept every `d.sweep`, starting what the
    * schedules have waiting every [[ClockEdge.Every]], and `files` swept every `d.sweep`, as
    * [[apply]] does when sweeping; what an earlier Drive edge's scratch left is removed first.
    */
  private[grit] def swept(engine: Engine^, d: Deployment, files: FileArea^): Unit = {
    engine.sweepEvery(d.sweep)
    ticking(
      engine,
      new ClockEdge(engine.inbox, engine.schedules, engine.db, engine.clock, d.allJobs)
    )
    LocalBlobs.leftovers(temp) match {
      case Left(e) =>
        Log.warn(s"files: an earlier Drive edge's scratch directories were not removed: $e")
      case Right(0) => ()
      case Right(n) =>
        Log.info(s"files: $n scratch directories an earlier Drive edge left removed")
    }
    val tombstones = engine.tombstones
    engine.every("grit.files", d.sweep) { () =>
      files.sweep(tombstones) match {
        case Left(why) => Log.warn(s"files: $why")
        case Right(FileArea.Swept(Vector(), 0, 0)) => ()
        case Right(swept) =>
          Log.info(
            s"files: ${swept.marked.size} marked for deletion, ${swept.removed} blobs removed, " +
              s"${swept.cleared} pending cleared"
          )
      }
    }
  }

  /** `runtime`'s file area (ADR 0045): its rows in `runtime`'s store, written in its short
    * transactions and dated by its clock; its bytes in `dir` ([[filesDir]]); kept as `d` says.
    * Throws when `dir` cannot be made: nothing a turn reads a file with, or an edge keeps one in,
    * can work.
    */
  private[grit] def area(runtime: Runtime^, d: Deployment, dir: Path): FileArea^ =
    LocalBlobs.open(dir) match {
      case Left(e) =>
        throw new IllegalStateException(s"the file area's directory $dir could not be made: $e")
      case Right(blobs) =>
        new FileArea(runtime.files, blobs, runtime.jot, runtime.clock, d.formats, d.files)
    }

  /** Where the file area of `database` keeps its bytes: `set`, or else a directory in `temp` named
    * for the database (`grit-files/<host_port_database>`).
    */
  private[grit] def filesDir(set: Option[Path], database: DbConfig, temp: Path): Path =
    set.getOrElse(
      temp
        .resolve("grit-files")
        .resolve(database.endpoint.toString.replaceAll("[^A-Za-z0-9._-]", "_"))
    )

  /** `d`'s workflows launched on `runtime` as [[apply]] launches them on an engine, but sweeping
    * nothing, every model call made through `models`, and every question the placer and a job's
    * judgments ask going to `classifier`, and the turn's weighing's to `weighing`, each as its
    * clearance allows: a launch whose calls a test counts, or a rehearsal's. `d`'s lifecycle
    * settings and schedules are written through `runtime.jot` first. Each shadow asks the
    * variant of its name in `variants`, and one it lacks asks nothing. Its turns are offered
    * the administering tools through `runtime`'s administration ([[administering]]), whatever
    * `d`'s [[Offered]]. A coding child is made in a repository of `d.hosted` only when `hosts`:
    * when this process serves them. Throws as [[apply]] does.
    */
  private[grit] def asking(
      runtime: Runtime^,
      d: Deployment,
      variants: Map[ShadowName, ShadowAsking^],
      models: Models,
      classifier: ClearedClassifier^,
      weighing: ClearedClassifier^,
      files: Files^,
      finished: String => Unit,
      hosts: Boolean = false
  ): Unit = {
    val clock: Clock^{runtime} = runtime.clock
    declare(runtime.lifecycle, runtime.jot, d.lifecycle) match {
      case Left(error) =>
        throw new IllegalStateException(s"the lifecycle's settings could not be written: $error")
      case Right(inForce) =>
        Log.info(s"lifecycle settings: ${written(inForce)}")
    }
    // Before anything runs, so the clock edge's first pass sees the schedules as declared.
    reconcile(runtime.schedules, runtime.jot, d, clock.now()).left.foreach { error =>
      throw new IllegalStateException(s"the declared schedules could not be written: $error")
    }
    val db = runtime.db
    val jot = runtime.jot
    val assembler: ContextAssembler = d.assembly match {
      case Assembly.Retrieval(budget, tail) =>
        new RetrievalAssembler(
          runtime.entries,
          runtime.conversations,
          runtime.periods,
          runtime.principals,
          runtime.lifecycle,
          runtime.search,
          runtime.documents,
          runtime.pieces,
          runtime.stitches,
          CharEstimate,
          budget,
          tail,
          StitchTuning.Default
        )
      case Assembly.Linear(budget) =>
        new LinearAssembler(
          runtime.entries,
          runtime.periods,
          runtime.principals,
          CharEstimate,
          budget
        )
    }
    // What stitching reads, the placement's and a mention's.
    val reads =
      StitchReads(
        runtime.entries,
        runtime.conversations,
        runtime.stitches,
        runtime.search,
        runtime.principals
      )
    // The one wait for an opening's placement, the turn's and triage's.
    val placing = Placing.Env(runtime.entries, runtime.conversations, db, runtime.placements, clock)
    // What every move is made with: a job's, the lifecycle's and the turn's asks.
    val moves: MovesEnv^{runtime, models, classifier, clock} =
      Launch.moves(runtime, db, models, classifier, clock)
    // One Mentions both weighs a said root before its offer and asks its task questions in route.
    val mentions =
      new Mentions(
        reads,
        runtime.rooms,
        runtime.documents,
        d.knowledge,
        d.triage,
        weighing,
        runtime.placements,
        db,
        clock,
        CharEstimate,
        StitchTuning.Default
      )
    val turnEnv =
      TurnEnv(
        TurnRecords(
          runtime.entries,
          runtime.ledger,
          CharEstimate,
          runtime.profiles,
          runtime.principals,
          runtime.documents,
          runtime.pieces,
          // No deployment names a holder yet: its turns' sessions work as none.
          TurnSessions(runtime.sessionStore, _ => None)
        ),
        TurnHosting(
          runtime.conversations,
          runtime.prompts,
          runtime.toolSets,
          runtime.requests,
          runtime.edgeDirectory,
          runtime.voices,
          runtime.askers
        ),
        moves.records,
        assembler,
        classifier,
        models,
        db,
        clock,
        Fresh.random(),
        TurnSpeech(d.speaking, runtime.speech, runtime.deliveries),
        TurnStitching(
          runtime.stitches,
          runtime.search,
          StitchTuning.Default,
          placing
        ),
        TurnWeighing(runtime.triage, mentions),
        TurnRouting(mentions, d.budget, runtime.spending, d.effort),
        runtime
      )
    val close: WorkflowId => Durable^ ?=> String =
      Close.body(
        CloseEnv(
          CloseRecords(
            runtime.entries,
            runtime.periods,
            runtime.lifecycle,
            runtime.tombstones,
            runtime.principals,
            runtime.triage,
            runtime.conversations
          ),
          moves,
          d.budget,
          db,
          clock,
          d.persona
        )
      )
    val settle: WorkflowId => Durable^ ?=> String =
      Settle.body(
        SettleEnv(
          SettleRecords(runtime.entries, runtime.periods, runtime.lifecycle, runtime.principals),
          db,
          clock,
          moves,
          d.budget
        )
      )
    val post: WorkflowId => Durable^ ?=> String =
      Posting.body(
        d.plugins,
        PostEnv(
          runtime.periods,
          runtime.cursors,
          runtime.cache,
          runtime.keeper,
          runtime.tombstones,
          jot,
          clock
        )
      )
    // What grit speaks within unasked, and the start of a turn it drafts: a heard message's
    // triage's and a job's occasion's alike.
    val unprompted: Unprompted^{runtime} =
      Unprompted(d.speaking, d.budget, turn => runtime.startTurn(turn).left.map(_.toString))
    val triage: WorkflowId => Durable^ ?=> String =
      Triage.body(
        TriageEnv(
          TriageRecords(
            runtime.entries,
            runtime.triage,
            runtime.principals,
            runtime.conversations,
            runtime.speech,
            runtime.spending,
            runtime.acknowledgements,
            runtime.deliveries,
            runtime.stitches,
            runtime.search,
            runtime.rooms,
            runtime.periods,
            runtime.documents
          ),
          moves,
          d.budget,
          db,
          clock,
          unprompted,
          StitchTuning.Default,
          placing,
          d.knowledge,
          d.triage
        )
      )
    val stitch: WorkflowId => Durable^ ?=> String =
      Stitch.body(StitchEnv(reads, moves, d.budget, db, clock, StitchTuning.Default))
    val shadow: WorkflowId => Durable^ ?=> String =
      Shadow.body(
        ShadowEnv(
          reads,
          runtime.rooms,
          runtime.documents,
          runtime.shadows,
          variants,
          d.knowledge,
          db,
          clock,
          StitchTuning.Default,
          moves,
          d.budget
        )
      )
    val needs: Map[PluginName, Needs] =
      d.plugins.map(p => p.name -> Plugin.needsOf(p, runtime.reads)).toMap
    val subagents = spawnable(d, hosts)
    val runs: WorkflowId => Durable^ ?=> String =
      JobRun.body(
        RunEnv(
          RunRecords(
            runtime.entries,
            runtime.conversations,
            runtime.schedules,
            runtime.deliveries
          ),
          db,
          jot,
          clock,
          moves,
          files,
          Occasioning(runtime, runtime.speech, unprompted),
          SpawnEnv(
            runtime,
            subagents.declared,
            runtime.conversations,
            subagents.hosts,
            runtime.requests
          ),
          d.budget,
          runtime.keeper,
          plugin => runtime.pieceKeeper(plugin, PieceKeeper.Bound),
          Dreaming.Reads(
            StrandShelf.over(runtime.stitches, runtime.conversations, runtime.principals),
            // A dreaming job's plugin is always among the deployment's: none other is asked.
            plugin => needs.getOrElse(plugin, Needs.over(plugin, Vector.empty)),
            StrandExcerpts.over(runtime.stitches, runtime.conversations, runtime.principals),
            runtime.documents,
            runtime.pieces
          )
        ),
        d.allJobs
      )
    // A tool of grit's named as one every turn adds (topic, read_hidden, extract) is refused
    // here, at start, rather than as a failed offer on every turn.
    def reserved[C^](all: Toolbox[C]): Unit =
      TurnTooling
        .reserving(all)
        .foreach(why => throw new IllegalStateException(s"grit's tools cannot be offered: $why"))
    def launch[C^](tooling: TurnTooling[C]^): Unit =
      runtime.launch(
        // Told after the body returns, outside any step: the turn's steps are unchanged.
        id => d ?=> told(runtime, id, Turn.body(turnEnv, tooling)(id)(using d), finished),
        close,
        settle,
        post,
        triage,
        stitch,
        d.plugins,
        shadow,
        d.shadows.map(_.shadowing),
        runs
      )
    // Each plugin's desk, of its own jobs: built per call, since it keeps nothing but the
    // runtime's transactions and its clock.
    val desks: Desks^{runtime} = new Desks {
      def of(plugin: PluginName, jobs: Vector[JobName]): ScheduleDesk^ =
        runtime.desk(plugin, jobs)
    }
    // Every plugin's tools, each bound over its own documents and its needs' services.
    val plugged = PluginBinding
      .bound(d.plugins, runtime.reads)
      .fold(
        {
          // Deployment.of refuses a tool asking for a plugin its own does not list, or booking
          // a job not its plugin's.
          case u: Unneeded =>
            throw new IllegalStateException(
              s"plugin ${PluginName.value(u.plugin)} asks for ${PluginName.value(u.dependency)}, which it does not need"
            )
          case n: NotOwn =>
            throw new IllegalStateException(
              s"plugin ${PluginName.value(n.plugin)} books ${JobName.value(n.job)}, which is not its job"
            )
        },
        identity
      )
    // The engine's own tools touch no file of the machine's: they read grit's store and its file
    // area, keep a model setting, probe a model. The coding tools are hosted: offered here, run
    // by the edge serving the conversation's directory (ADR 0017).
    // Each plugin's commands a turn is offered: the commands a person gives through an edge.
    val commands = PluginBinding.commands(
      d.plugins,
      runtime.reads,
      runtime.keeper,
      runtime.claims,
      runtime.askers,
      clock
    )
    // grit's own tools for a conversation with people, offered first unless the recipe briefs a
    // turn for one task; then, everywhere, every plugin's tools and the commands it offers
    // turns; and the two joined, refused here when they share a name.
    type Everyone = caps.CapSet^{desks, files, clock}
    val everyone: Either[SetRefusal, (Toolbox[Everyone], Toolbox[Everyone], Toolbox[Everyone])] =
      for {
        conversing <- Toolbox.of[Everyone](
          own(
            d.persona,
            runtime.askers,
            MessageIds.Stores(runtime.entries, runtime.rooms, runtime.search, runtime.principals),
            files
          )*
        )
        every <- Toolbox.of[Everyone]((plugged.map(_.over(desks)) ++ commands)*)
        both <- Toolbox.joined[Everyone](conversing, every)
      } yield (conversing, every, both)
    // Offered whatever d.offer is, where TurnOffer.decide offers them.
    val administration = runtime.administration
    val administers: Either[SetRefusal, Toolbox[caps.CapSet^{administration, clock}]] =
      Toolbox.of[caps.CapSet^{administration, clock}](administering(d, administration, clock)*)
    val shows = renders(d)
    val launching = d.offer.tools match {
      // Neither asks first, so neither offers the operator's tools, which do.
      case Offered.Read | Offered.Allowlisted(_) =>
        (everyone, administers) match {
          case (Right((conversing, tools, both)), Right(admin)) =>
            // Refused here, at start, rather than as a failed offer on some turn.
            Toolbox.joined[caps.CapSet^{desks, files, administration, clock}](both, admin).map {
              all =>
                reserved(all)
                launch(
                  TurnTooling[caps.CapSet^{desks, files, administration, clock}](
                    tools,
                    Toolbox.Empty,
                    d.offer.tools.hosted,
                    runtime.jot,
                    d.offer.rounds,
                    worksIn = d.worksIn,
                    reaches = d.reaches,
                    recipe = d.recipe,
                    knowledge = d.knowledge,
                    persona = d.persona,
                    administering = admin,
                    renders = shows,
                    conversing = conversing,
                    subagents = subagents,
                    hostedAt = hostedAt(d)
                  )
                )
            }
          case (Left(repeated), _) => Left(repeated)
          case (_, Left(repeated)) => Left(repeated)
        }
      case Offered.All =>
        // Offered only to the operator (Audience.operator): they tune grit, and ask first.
        val tuned = new KeptModelSettings(runtime.jot, runtime.modelSettings, clock)
        (
          everyone,
          Toolbox.of[caps.CapSet^{tuned, models}](operator(tuned, models)*),
          administers
        ) match {
          case (Right((conversing, tools, both)), Right(operator), Right(admin)) =>
            // Refused here, at start, rather than as a failed offer on some turn.
            Toolbox
              .joined[caps.CapSet^{tuned, models, desks, files, clock}](both, operator)
              .flatMap(
                Toolbox.joined[caps.CapSet^{tuned, models, desks, files, administration, clock}](
                  _,
                  admin
                )
              )
              .map { all =>
                reserved(all)
                launch(
                  TurnTooling[caps.CapSet^{tuned, models, desks, files, administration, clock}](
                    tools,
                    operator,
                    d.offer.tools.hosted,
                    runtime.jot,
                    d.offer.rounds,
                    worksIn = d.worksIn,
                    reaches = d.reaches,
                    recipe = d.recipe,
                    knowledge = d.knowledge,
                    persona = d.persona,
                    administering = admin,
                    renders = shows,
                    conversing = conversing,
                    subagents = subagents,
                    hostedAt = hostedAt(d)
                  )
                )
              }
          case (Left(repeated), _, _) => Left(repeated)
          case (_, Left(repeated), _) => Left(repeated)
          case (_, _, Left(repeated)) => Left(repeated)
        }
    }
    // Its caller closes the engine and reports the throw: in the chat, as the engine that
    // could not open.
    launching.left.foreach(refused =>
      throw new IllegalStateException(refused.refusing("grit's tools"))
    )
  }

  /** What moves over `stores` are made with: a job's, the lifecycle's and the turn's asks, their
    * costs kept in its ledger and admitted against its spending, read through `db`, `models`
    * answering their asks and `classifier` their judgments, at `clock`. An engine and a
    * rehearsal each pass their own stores and `db`.
    */
  def moves(
      stores: (Stores & caps.SharedCapability)^,
      db: Db^,
      models: Models^,
      classifier: ClearedClassifier^,
      clock: Clock^
  ): MovesEnv^{stores, db, models, classifier, clock} =
    MovesEnv(moveRecords(stores), models, classifier, db, clock)

  /** Where moves over `stores` keep what they did: its ledger and spending, its edges' requests,
    * its schedules and savepoints.
    */
  def moveRecords(stores: (Stores & caps.SharedCapability)^): MoveRecords =
    MoveRecords(
      stores.ledger,
      stores.spending,
      stores.requests,
      stores.edgeDirectory,
      stores.toolSets,
      stores.schedules,
      stores.askers,
      CharEstimate,
      stores.savepoints
    )

  /** grit's own tools for a conversation with people ([[TurnTooling.conversing]]): what grit
    * is, as `persona` is told it
    * ([[About]]), what the person asking is cleared for, its turn's asker as `askers`
    * resolves them, explained as read through the reads its turn hands it ([[Cleared]]), and
    * the ids of this conversation and of the asker's messages, read from `messages`
    * ([[MessageIds]]), and more of a file `files` keeps ([[FileReading]]);
    * the kit, and the turn it launches, which reads them in its dispatch,
    * alone hold the engine's askers, so no plugin's tool can read who asked. Throws when
    * grit's shipped docs cannot be read, a fault of the build.
    */
  private[run] def own(
      persona: Persona,
      askers: Askers,
      messages: MessageIds.Stores,
      files: Files^
  ): Vector[Tool.Offered^{files}] = {
    // Its docs are bundled (AboutTests loads every one): a Left is a fault of the build.
    val about: Tool[Option[About.Section]] = Proven.right(About.load(persona))
    Vector[Tool.Offered^{files}](
      about,
      Cleared.tool(askers),
      MessageIds.tool(messages, askers),
      FileReading.tool(files)
    )
  }

  /** The administering tools ([[Administering]]), acting through `administration` at the time
    * `clock` tells, unless some edge `d` serves is [[ServedEdge.Asks.Unanswered]]: each asks
    * first, and there a call would wait its whole time; none then. Whatever `d`'s
    * [[Offered]], which governs only the coding and operator tools.
    */
  private[run] def administering(
      d: Deployment,
      administration: Administration^,
      clock: Clock^
  ): Vector[Tool.Offered^{administration, clock}] =
    if (d.edges.exists(_.asks == ServedEdge.Asks.Unanswered)) Vector.empty
    else Administering.tools(administration, clock)

  /** What each edge `d` serves says its replies show ([[ServedEdge.renders]]), by its name. */
  private[run] def renders(d: Deployment): Map[EdgeName, String] =
    d.edges.flatMap(e => e.renders.map(e.name -> _)).toMap

  /** The operator's tools: a measured model setting proposed, kept through `tuned` once a person
    * approves it ([[Tuning]]), and a battery of calls measuring a model through `models`
    * ([[Probes]]).
    */
  private[run] def operator(
      tuned: ModelSettings^,
      models: Models^
  ): Vector[Tool.Offered^{tuned, models}] =
    Vector[Tool.Offered^{tuned, models}](Tuning.propose(tuned), Probes.probe(models))

  /** `said`, what the body of the workflow `id` returned, once `finished` is told its
    * [[TurnTally.line]], or `said` and why the tally could not be read.
    */
  private def told(
      runtime: Runtime^,
      id: WorkflowId,
      said: String,
      finished: String => Unit
  ): String = {
    finished(TurnRef.fromWorkflowId(id) match {
      case None => said
      case Some(turn) =>
        runtime.db
          .read(Subject.Turn(turn))(
            TurnTally.read(runtime.conversations, runtime.entries, runtime.ledger, turn, said)
          )
          .fold(why => s"turn ${WorkflowId.value(id)}: $said; not tallied: $why", _.line)
    })
    said
  }

  /** `declared` written over the settings `lifecycle` keeps, through `jot`; the settings in
    * force after, read back.
    */
  private[run] def declare(
      lifecycle: LifecycleStore,
      jot: Jot,
      declared: LifecycleSettings
  ): Either[StoreError, LifecycleSettings] =
    jot.write(Subject.Public)(lifecycle.set(declared).flatMap(_ => lifecycle.current()))

  /** `d`'s declared schedules made the stored ones as of `now` ([[ScheduleStore.declare]]),
    * through `jot`.
    */
  private[grit] def reconcile(
      schedules: ScheduleStore,
      jot: Jot,
      d: Deployment,
      now: Instant
  ): Either[StoreError, Unit] =
    jot.write(Subject.Public)(schedules.declare(d.declared, now))

  /** `edge`'s passes run every [[ClockEdge.Every]] on `engine` ([[Engine.every]], as
    * `grit.clock`): a pass that cannot read the schedules is logged, and so is each schedule
    * the inbox failed to start, which the next pass tries again.
    */
  private def ticking(engine: Engine^, edge: ClockEdge^): Unit = {
    val log = org.slf4j.LoggerFactory.getLogger("grit.clock")
    engine.every("grit.clock", ClockEdge.Every) { () =>
      edge.tick() match {
        case Left(e) => log.warn(s"the schedules could not be read: $e")
        case Right(ticked) =>
          ticked.failed.foreach((id, e) =>
            log.warn(s"schedule ${grit.core.id.ScheduleId.value(id)} not started: $e")
          )
      }
    }
  }

  /** `s` in one line, for the log. */
  private def written(s: LifecycleSettings): String = {
    val w = s.windows
    s"idle ${w.idle.toCoarsest}, retention ${w.retention.toCoarsest}, ledger ${w.ledger.toCoarsest}, balance ${s.balance}, " +
      s"settle ${s.settle.toCoarsest}, resolve at ${Probability.value(s.resolveAt)}, asks ${s.asks}, " +
      s"weight ${Weight.value(s.weight)}"
  }

  /** The classifier `d` places messages with: Jev over `s`'s settings, which [[Secrets.of]]
    * holds for [[Placer.Jev]], as the party [[JevClassifier.Service]]; the stub as
    * [[StubClassifier.Service]].
    */
  private def classifier(d: Deployment, s: Secrets): ClearedClassifier^ = jev(d, s, c => c)

  /** `use` given this machine's admissions ([[LocalAdmissions.open]]) in `s.admissions`, its
    * holders named to `s`'s database, closed once `use` returns or throws. `Capacities` when no
    * directory is named, or it cannot be opened.
    */
  private[grit] def admitting[A](s: Secrets)(
      use: Admissions^ => Either[KitFailure, A]
  ): Either[KitFailure, A] =
    s.admissions match {
      case None =>
        Left(
          KitFailure.Capacities(
            s"no directory keeps it: set ${Secrets.AdmissionsVar}, XDG_STATE_HOME or HOME"
          )
        )
      case Some(dir) =>
        LocalAdmissions.open(dir, s.database.endpoint.toString) match {
          case Left(why) => Left(KitFailure.Capacities(why))
          case Right(admissions) =>
            try use(admissions)
            finally admissions.close()
        }
    }

  /** [[admitting]], the capacity also admitted, while `use` runs, to builds started outside grit: a
    * [[MachineListener]] on a loopback port as `machine`, its commands redacted by `env`'s
    * secrets, named in the directory with its token and client ([[LocalListening]]). A listener
    * that cannot be opened or named is warned of on `log` and `use` runs without it: an outside
    * build then runs unadmitted, as its client says.
    */
  private[grit] def serving[A](
      s: Secrets,
      machine: MachineName,
      env: Map[String, String],
      clock: Clock^,
      log: org.slf4j.Logger
  )(use: Admissions^ => Either[KitFailure, A]): Either[KitFailure, A] =
    admitting(s) { admissions =>
      val redaction = Redaction.of(env)
      val opened = for {
        dir <- s.admissions.toRight("no directory keeps it")
        token <- LocalListening.token(dir)
        at <- Listen.parse("127.0.0.1:0")
        listener <- MachineListener
          .open(
            at,
            admissions,
            machine,
            p => LocalResourceRequests.at(Path.of(AbsPath.value(p))).left.map(_.message),
            redaction(_),
            token,
            clock,
            said => log.warn(s"machine listener: $said")
          )
          .left
          .map(_.toString)
        _ <- LocalListening
          .serving(dir, listener.at.host, listener.at.port, Client.script)
          .left
          .map { why => listener.close(); why }
      } yield listener
      opened match {
        case Left(why) =>
          log.warn(s"builds started outside grit run unadmitted: no machine listener: $why")
          use(admissions)
        case Right(listener) =>
          try use(admissions)
          finally {
            s.admissions.foreach(
              LocalListening.closed(_).left.foreach(why => log.warn(s"machine listener: $why"))
            )
            listener.close()
          }
      }
    }

  /** `d`'s subagents as its turns run them: each coding type offered the coding tools its
    * allowlist permits at its repository, and `offer_pull_request` as the engine describes it
    * where that repository's clone has every run push, so its answers are believed as
    * [[Versioning.hosted]] declares; a coding child served in each of `d`'s hosted repositories
    * when this process `hosts` them, in none otherwise.
    */
  private[kit] def spawnable(d: Deployment, hosts: Boolean): Spawnable =
    Spawnable.of(
      d.subagents,
      (repository, allowlist) => Coding.allowlistedHosted(allowlist) ++ offering(d, repository),
      if (hosts) d.hosted.map(_.work.repository).toSet else Set.empty
    )

  /** `offer_pull_request` as the engine describes it for the runs `d` serves in `repository`,
    * when that repository's clone has every run push; none otherwise, nor for a remote named
    * blank, whose edge refuses to open ([[Pushing.declared]]).
    */
  private def offering(d: Deployment, repository: Repository): Vector[Tool.Offered] =
    pullRequestTool(
      d.hosted.find(_.work.repository == repository).flatMap(_.work.pullRequests.forServed)
    )

  /** `offer_pull_request` as the engine describes it at each repository `d` declares work in
    * whose `grit work` runs push ([[PullRequests.forWorkCommand]]), keyed by the repository's
    * place: the root turn of a run `--in` it is offered it there when its edge advertises it, so
    * its answers are believed as [[Versioning.hosted]] declares. None for a remote named blank.
    */
  private[kit] def hostedAt(d: Deployment): Map[Place, Vector[Tool.Offered]] =
    d.repositories.flatMap { work =>
      val tool = pullRequestTool(work.pullRequests.forWorkCommand)
      Option.when(tool.nonEmpty)(work.repository.place -> tool)
    }.toMap

  /** `offer_pull_request` as the engine describes it for `remote`; none for no remote, or one
    * named blank.
    */
  private def pullRequestTool(remote: Option[RemoteRepository.Declared]): Vector[Tool.Offered] =
    remote.flatMap(r => Versioning.hosted(r.place, r.named).toOption).toVector

  /** The classifier the machine guard of `d`'s coding tools asks ([[grit.tools.MachineGuard]]),
    * at each call's classification under `d`'s clearances: [[classifier]]'s, each request
    * given up after [[GuardWithin]]. Under the stub placer it is the stub, which finds every
    * harm likely, so every command code does not clear is refused.
    */
  private[grit] def guarding(d: Deployment, s: Secrets): ClearedClassifier^ =
    jev(d, s, _.copy(timeout = java.time.Duration.ofMillis(GuardWithin.toMillis)))

  /** 10 seconds: the longest the machine guard waits on its classifier before refusing. */
  val GuardWithin: scala.concurrent.duration.FiniteDuration =
    scala.concurrent.duration.FiniteDuration(10, java.util.concurrent.TimeUnit.SECONDS)

  /** The classifier `d` places messages with, as [[classifier]] makes it, Jev's settings first
    * changed by `config`: every other classifier the deployment asks is this one.
    */
  private def jev(d: Deployment, s: Secrets, config: JevConfig -> JevConfig): ClearedClassifier^ =
    (d.placer, s.jev) match {
      case (Placer.Jev, Some(c)) =>
        ClearedClassifier.of(JevClassifier.Service, new JevClassifier(config(c)))
      case (Placer.Jev, None) => ClearedClassifier.none("JEV_API_KEY is not set")
      case (Placer.Stub, _) => ClearedClassifier.of(StubClassifier.Service, new StubClassifier)
      case (Placer.Off(reason), _) => ClearedClassifier.none(reason)
    }

  /** [[classifier]] for a mention's weighing: Jev's requests time out at
    * [[Mentions.AskWithin]], so a call the weighing gave up on ends there too.
    */
  private def weighing(d: Deployment, s: Secrets): ClearedClassifier^ =
    jev(d, s, _.copy(timeout = java.time.Duration.ofMillis(Mentions.AskWithin.toMillis)))

  /** Each of `d`'s shadows by name, asking its question of the model [[shadowModel]] names,
    * through the classifier `d` places messages with ([[classifier]]) made for that model.
    */
  private def variants(d: Deployment, s: Secrets): Map[ShadowName, ShadowAsking^] = {
    // Recursive rather than a `map`: each classifier is a capability made per variant, which
    // a lambda's result cannot carry out into the map.
    def asked(shadows: List[ShadowVariant]): Map[ShadowName, ShadowAsking^] = shadows match {
      case Nil => Map.empty
      case v :: rest =>
        val model = shadowModel(d.placer, v)
        asked(rest).updated(v.name, ShadowAsking(v.questions, model, classifying(model)))
    }
    // Deployment.of refuses shadows with the placer off.
    def classifying(model: String): ClearedClassifier^ = jev(d, s, _.copy(model = model))
    asked(d.shadows.toList)
  }

  /** The model the shadow `v` asks of, under a deployment whose placer is `placer`: the one it
    * names, else Jev's [[JevConfig.DefaultModel]] or the stub's [[StubClassifier.Model]];
    * `"none"` with the placer off, which [[Deployment.of]] refuses beside a shadow.
    */
  private[grit] def shadowModel(placer: Placer, v: ShadowVariant): String = placer match {
    case Placer.Jev => v.model.getOrElse(JevConfig.DefaultModel)
    case Placer.Stub => v.model.getOrElse(StubClassifier.Model)
    case Placer.Off(_) => "none"
  }

  /** `models`, each call printed with the model it goes to ([[CallLine.called]]), and once
    * answered with what it consumed ([[CallLine.answered]]).
    */
  private def announced(models: Models): Models =
    new Models {
      def catalog(): Either[String, Catalog] = models.catalog()
      def provider(pinned: Pinned): Provider^ = {
        val model = models.provider(pinned)
        new Provider {
          def complete(request: ModelRequest): Either[ProviderError, Message.Assistant] = {
            println(CallLine.called(pinned.assignment.ref, request.messages.size))
            val answer = model.complete(request)
            answer.foreach(reply => println(CallLine.answered(pinned.assignment.ref, reply.usage)))
            answer
          }
        }
      }
    }
}
