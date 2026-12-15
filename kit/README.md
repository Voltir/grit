# grit.kit

The kit a deployment is built against (ADR 0021): a deployment declares itself as a
`Deployment` value in a module of its own, and runs it with `Kit.serve` or `Kit.catchUp`.
The kit owns the DBOS application version: it opens every engine under the deployment's
`runsUnder`, grit's epoch joined with the deployment's own `DeploymentVersion` (ADR 0004), and
a deployment registers no workflow of its own. It reaches DBOS only through
`grit.dbos.engine.Engine`, whose openers are `private[grit]`: code outside `grit` cannot open
an engine but through the kit (`kit/probes`' `BoundaryTests`).

A deployment names the deployment surface (the `deployment-surface` component in
[`enola-intent.yaml`](../enola-intent.yaml)): core, this kit and each extension's entry
folders. `deployment` exports the few types a declaration takes from past the kit (`Rounds`,
`ShadowVariant`, `TriageQuestions`, `Seed`), and `Placer.JevService` names Jev's party.

Where a module goes (core, extension, kit or deployment), what a deployment can supply, and
how it is built outside grit: [`docs/extending.md`](../docs/extending.md). An edge reaches
the kit as a `grit.core.edge.ServedEdge` value its extension's entry object makes
(`grit.slack`'s `SlackEdge.serving`), as a plugin reaches it as a `Plugin`: the kit names no
plugin, and offers every plugin's tools the same way, each bound when the engine starts over
the plugin's own documents and the services of the plugins it needs (ADR 0027).

Its types are the code's (`scripts/scout area deployment`); this file holds the package
order and what the signatures cannot say.

In dependency order:

- **`deployment`**: what a deployment declares, built by `Deployment.of`, whose doc lists each
  refusal: its plugins and its own jobs (ADR 0029), the tools every turn is offered, how a
  window is assembled and messages placed on the agenda, triage's shadows and the corpora they
  ask about, a review, the turn recipe (ADR 0025), the persona (ADR 0021), its visibility (ADR
  0030) and its identities (ADR 0071), and by core's links which conversations work in or reach
  a service an edge hosts. Imports nothing in kit.
- **`environment`**: what the process environment supplies, never declared: a `.env` file under
  the real environment, the database, OpenRouter's key, Jev's settings, the directory
  this machine keeps its capacities in (`Secrets.admissions`, ADR 0072), which machine this
  process is (`Secrets.machine`: `GRIT_MACHINE`, else its host's name, refused as
  `SecretsRefusal.HostUnnamed` when that is no machine's name), and the clones it holds
  (`MachineClones`, each a `HeldClone` whose `CloneSource` is `Existing`, a person's checkout
  grit never changes, or `Owned`, a clone grit makes and fetches with its own key), read
  without touching the disk: a clone's directory is checked, and an owned one made, only where
  serve, a machine's serve or `work --in` joins it with what the deployment hosts. An edge's
  credentials are its own `needs`. It also holds `Exit`, how a program ends on a refusal: not
  something the environment supplies, but the eval harness may name no other kit package
  (`enola-intent.yaml`), and its command line ends as grit's does. ← `deployment`
- **`run`**: running a deployment. `Kit.serve` runs the engine and every edge until the process
  is stopped; `Kit.serveMachine` runs one other machine's executor beside it (ADR 0070),
  serving only the repositories hosted there; `Kit.catchUp` hears an edge's catch-up once, estimated, each source's label shown
  and agreed to first, then sweeps until nothing is left to close; `Kit.console` is a screen's
  way to the engine, running it when the database's lock is free and attaching to the process
  that holds it otherwise, the screen's own edge served before any recovered turn runs.
  `LocalEdge` is that edge for the checkout the process runs in (ADR 0017): it offers the
  coding tools `LocalTools` runs there (one `LocalRuns` per checkout, closed when the chat
  ends), with the instruction files around it, read again so an
  edit reaches the next turn without a restart; given a repository's `WorkingCopies`, it also
  serves that repository's place, each run of work in its own copy (`grit.host.git`). Each repository a served deployment hosts on its engine's machine (`Deployment.hostedOn`) is served so by an edge of its own, from its clone in `Secrets.clones`, an owned one cloned when absent (serve and a machine's serve refuse before opening anything when one is undeclared here, an `Existing` one is no directory, or an `Owned` one cannot be made or fetches from another origin), opened by `Kit.serve` after the deployment's: a spawned coding child's run in its own copy, what it leaves uncommitted committed to its branch as each of its turns ends, nothing pushed. Only
  `serve` and `catchUp` end what the deployment's identities no longer trust as they start: a
  process running its own chat may be declared with fewer edges, and so trust fewer realms. Every way grit runs launches the same
  workflows, telling the time by the engine's clock, with declared schedules reconciled at
  start and grit's own tools (`about`, and `clearance` over the engine's askers, which the kit
  alone holds) offered beside every plugin's. `Checks` runs a run's acceptance check as one of
  its commands: `work`'s after a turn that answers, and `LocalTools`' `branch_state`, grit's own
  call as each turn of a coding run ends, which commits what its copy left uncommitted, then
  answers its copy's diff and its check's verdict.
  ← `deployment`, `environment`
- **`rehearse`**: seeing what a shipped workflow body would do, without running it on the engine
  (ADR 0041).
  `Rehearsal` runs a body once and tells each step as it goes; nothing replays, and it is never
  handed to a workflow that must survive a crash. `RehearsalRunner` runs the workflows one
  message starts, in the session that recorded it, and answers their placements from its own.
  `Taps` are a dry rehearsal's models and classifier: every call is kept on its `Tape`,
  answered by `StandIns`, and the turn's own call stops the rehearsal (`Stop`). `Rehearse.dry`
  runs a `Situation` so over a database as it stands, and shows each call's input by part as
  `Rehearsed`.
- **`work`**: `work`, one task said to a deployment in a directory and its turns awaited, a
  check run after each that answers, or its first model call shown dry (`Work.run`).
  Each deployment runs it under its own program's name, passing only what is its own:
  `Work.Under` (its program, deployment, secrets, environment, redaction and admission) and
  `Work.Here` (its directory and session, and the tools it offers), and any edge it serves
  beside them. The kit builds the rest: for `--in`, the repository's clone on this machine
  (`Secrets.clones`), made ready as serve makes it, worked in as `Deployment`'s `repositories` declares, its working copies,
  and the push to its `remote`, its token read from the environment; one held on another
  machine, one with no clone here, or an engine another process runs, is refused. `Work.Under`'s `admit` says whether any run may go on when another
  process runs the engine: a turn runs on the engine holding the database, so an attached run
  is offered that engine's deployment's tools, not its own. A run's text is said, and its check
  runs, at an origin in a directory, or as a run of work in that run's working copy, held while
  the run goes on. A task that goes on carries in
  its note what `Work.checkout` read of the checkout after the turn before (ADR 0058).
  ← `deployment`, `environment`, `run`, `rehearse`

No source file sits at the module's root, and the test tree mirrors it.
