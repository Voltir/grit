# grit.core

The domain and the traits everything else is written against. No DBOS, no JDBC driver on its
classpath; implementations live in the modules that need the libraries (CLAUDE.md, rule 8).
It names one other grit module, `grit.prose`, whose form a file is read into (`files`) and
whose words grit writes alike everywhere (`Words`).

Each package's types and their docs are the code's: `scripts/scout area <name>` maps a part of
grit, and `scripts/scout show <Type>` reads one. This file holds what the code does not say:
the packages' order, each one's idea, and the rules enforced outside the compiler.

In dependency order, each with the core packages it imports:

- **`json`**: a JSON object's fields read, each refusal naming the object and the field. Imports
  nothing in core.
- **`clock`**: what a function cannot compute: the time, values no one made before, and an
  instant as grit writes it. Imports nothing in core.
- **`secret`**: a value no label admits: a `Secret`, read from the environment for a
  variable named like one (`Named`, the one rule for names), its value leaving only through
  `Reveal`, which the law confines to the quarantines. Imports nothing in core.
- **`id`**: the opaque ids, a web link as grit keeps it (`Href`), the one short content hash
  every content-addressed id uses, and the full digest bytes are kept by (`Sha256`); a claim's
  holder, with the two forms a session's and an agent's take, read back by `ClaimHolder.form`. A
  `PrincipalId` is made from text only by `grit.dbos`, through `PrincipalIds`
  (enola-intent.yaml). Imports nothing in core.
- **`place`**: where conversations happen (ADR 0013): one containment tree, one namespace per
  source, and the weight a window gives its own conversation against the rest. Imports
  nothing in core.
- **`occasion`**: a job's ground for grit to post unasked at a room's top level (ADR 0067), and
  the key it is posted at most once under. ← `id`, `place`
- **`identity`**: who someone is across sources (ADR 0071): accounts, the realms that name them,
  what a trusted realm attests, and the person the store resolves them to. An account is never
  an email address. ← `id`
- **`model`**: what grit knows about models, as data: the catalog, the settings a call is made
  under, and the policy of which pair does each job. Imports nothing in core.
- **`visibility`**: security labels on both axes over one compartment set: who may see what
  (ADR 0030), with the clearances of people and of the parties grit sends to (ADR 0031), and
  what may be believed (`Integrity`, ADR 0036), with what each service's results and each room's
  speech are believed at; and what a transaction is opened for. `Label` and `Integrity` are
  opaque, never taken apart; `LabelParts`, a label's stored form, may be named only here and in
  `grit.dbos` (enola-intent.yaml). ← `id`, `place`, `identity`, `model`
- **`prompt`**: a turn's system prompt as ordered fragments (ADR 0016), the most stable layer
  first, for a provider's prompt cache. ← `id`
- **`persona`**: who grit presents as, and how it sounds where people read it; a deployment
  declares one (ADR 0021). ← `prompt`
- **`message`**: the model's vocabulary: messages, usage and cost, and the most a subagent may
  spend (`SpendCap`). ← `id`
- **`schema`**: the JSON Schemas a reply is held to, in the subset every provider's strict mode
  accepts. ← `model`
- **`agenda`**: a conversation's agenda (what it is about, item by item) as recorded events and
  the pure fold over them. ← `id`
- **`period`**: a conversation's time as periods that close (ADRs 0011, 0012, 0018): the one
  definition of each deadline, and the closing a closed period leaves. ← `id`
- **`retention`**: what grit deletes, and when (ADR 0014). ← `id`, `period`
- **`store`**: what is kept, and the transaction it is kept under: `Tx` is opened for a subject,
  at the clearance it resolves to (ADRs 0030, 0031); the stores, each a trait `grit.dbos`
  implements. ← `id`, `place`, `identity`, `visibility`, `message`, `agenda`, `model`, `period`,
  `retention`, `prompt`, `occasion`, `host`
- **`route`**: which of a role's pairs a call is made with (ADR 0031): the pins cleared for what
  a transaction knows, the pin a wanted grade picks among them, the narrowing to a day's ceiling
  and the raising to a room's baseline, and what a turn says when none is. ← `model`, `store`,
  `visibility`
- **`classify`**: the `Classifier` trait (Jev's shape: closed questions answered with a
  probability per option), the pure readers of its answers, and the deployment's classifier
  behind its clearance check. Above the packages that record what a classifier answered.
  ← `id`, `message`, `place`, `visibility`, `route`
- **`screen`**: a text checked by a classifier for its axis's floor and a steward's signals,
  each absent or present, passed by code only when every one holds; a steward's examples
  benched against the signals first. Names no axis. ← `period`, `classify`
- **`spend`**: what grit spends on model calls, read back (a day's, a conversation's, a turn's),
  and the daily budget. ← `id`, `message`, `model`, `store`
- **`triage`**: what grit makes of a message it heard (ADR 0020): its question sets, the gates
  over their answers, shadow variants, and the corpora that could supply what a message asks
  for. ← `id`, `message`, `place`, `period`, `store`, `spend`, `classify`
- **`allot`**: what effort a turn's root calls for (ADR 0031's stages after safety): the task
  questions' features, the day's headroom, and the router that allots a grade, reasoning
  effort and calls from them. Not in `route`, which `classify` imports. ← `id`, `message`,
  `model`, `period`, `spend`, `classify`, `triage`
- **`speech`**: whether grit speaks where it was not addressed (ADR 0022); never unprompted to
  a message believed below `Outside`. ← `id`, `identity`, `visibility`, `message`, `period`,
  `place`, `spend`, `store`, `triage`, `occasion`
- **`durable`**: steps that survive a crash, and waits for a message; a workflow's steps as a
  flow of pure step values, run over `Durable` and read over a recorded history (ADR 0038). Not
  the `flow` package below, whose values carry integrity. ← `id`, `visibility`, `store`
- **`flow`**: values that carry the integrity they are believed at (ADR 0036): unchecked
  (`Tainted`) or checked (`Trusted`), raised only by a `Downgrade`, a described node a flow
  lists and applies only through the `Raise` it hands where it sits: an extraction endorses a
  bounded value, the sanitiser raises a text; and a turn's cell, which only falls. Downgrades
  are made here, but for the declassification, which `document` makes. Raw values become these only through `Mint`, which only `grit.turn`,
  `grit.act` and `grit.kit` may name (enola-intent.yaml). ← `visibility`, `durable`
- **`approval`**: a person's answer to a gated tool call. ← `id`
- **`provider`**: the `Provider` trait the engine plugs a model into. ← `model`, `message`
- **`stitch`**: a Slack thread's first message, recorded before rooms, joined to an exchange in its room (ADR 0060).
  ← `id`, `message`, `place`, `period`, `store`, `classify`
- **`host`**: what a tool may do to the machine, and the bytes kept on it by their digest
  (`Blobs`), as capabilities `grit.host` implements, and the pure rules they share; a machine's
  name, and which machine runs a conversation's workflows (`Machines`, ADR 0070). ← `id`,
  `place`, `secret`
- **`agent`**: the kinds of agent a deployment declares that a turn may start for one task
  (subagents): each one's persona, tools, pins, spend cap and the integrity its brief must carry.
  Only `act` imports it. ← `id`, `place`, `model`, `visibility`, `persona`, `message`, `host`
- **`session`**: each working session's record, a grit turn's or a harness's: one row of who,
  when and its counters, and a capped log of its events in grit's words, an event recorded again
  known by its source's ordinal, and what a tool's call adds to it (`Event.Unrecorded`). ← `id`, `identity`,
  `place`, `visibility`, `store`
- **`tool`**: tools as typed data: the spec the model is shown and the reader of its calls,
  hosted descriptions the engine offers and an edge runs (ADR 0017), and the toolbox that binds
  a call, and a cut result fitted to what the model is shown. ← `id`, `place`, `visibility`,
  `message`, `model`, `schema`, `store`, `provider`, `approval`, `flow`, `host`, `session`
- **`document`**: plugins' documents (ADR 0028): a version is current until the next under its
  key, or a withdrawal, supersedes it; and a document's declassified rewrite, under a
  compartment's policy applied to it, the one write kept below its transaction's floor.
  ← `id`, `place`, `period`, `visibility`, `store`, `flow`, `tool`, `screen`
- **`claim`**: which holder works a plugin's subject, as which role: one live claim per subject
  and per holder at each label, never versioned, leased on the session working it, and that
  session's agents' (`Claim.active`), deleted by its release or once lapsed. ← `id`, `identity`, `visibility`, `store`
- **`files`**: files as the engine and edges see them: what a file's bytes are (`Kind`), the
  `Format`s a deployment reads each kind with (an extension point) into `grit.prose`'s form,
  every span noted with where it lies, never silently wrong (what a read covers and missed is
  in its result, ADR 0044), a range of that tree as the model reads it, and the arguments a
  reading tool takes for one (`RangeArgs`); and the file area (ADR 0045): files an edge puts
  under handles, kept a while, that a transaction admits and its holder opens outside it; a
  tree cut into pieces of about one judged candidate's size (`Pieces`), the text each is
  searched by (`PieceIndex`), and the pieces a plugin keeps of a file, bounded in bytes, as
  windows search and label them (`PieceKeeper`, `PieceSearch`); and where a passage lies in a
  file's text, found again after the file changes (`Anchor`). Above `tool` and `document`, so
  a kept file may name the call that reads it. ← `clock`,
  `id`, `place`, `host`, `visibility`, `store`, `message`, `provider`, `tool`, `document`
- **`review`**: what a person says of what grit puts up for review, by one edge path
  (`Reviews`): a verdict on grit's speech decision, asked of a few heard messages a day and kept
  after the message's entry is gone (ADR 0022), and a word on a plugin's document, kept after
  its version is gone (ADR 0028). ← `id`, `identity`, `place`, `visibility`, `classify`,
  `store`, `speech`, `document`
- **`need`**: what one plugin reads of documents: its own (`PluginReads`), and the services of
  the plugins it needs (`Needs` over what each exports), the only way it reads another's. Below
  `plugin`, so the moves a job is handed may name it. ← `id`, `document`, `store`
- **`context`**: the `ContextAssembler` trait, and what the model is shown of a window. ← `id`,
  `place`, `message`, `period`, `store`, `document`
- **`sanitise`**: the integrity tree (ADR 0036): what code flags in a text, what the classifier
  is asked of it, and the one decision that raises an untrusted text to `Outside`, which alone
  makes `Downgrade.sanitiser` (`scripts/enola-law.sh`). ← `period`, `visibility`,
  `classify`, `flow`, `context`
- **`recipe`**: what a call's input shows beyond its own thread, and how a turn is shaped.
  Nothing in core imports it. ← `id`, `place`, `message`, `classify`, `period`, `store`,
  `triage`, `context`, `stitch`
- **`act`**: what an actor may do, and under what (ADR 0068): who acts, its moves within their
  limits, and what they come to; the acting a subagent is narrowed to from its parent's, and how
  a run started for one task came out (`Delegated`); and the declassifying move's model-facing
  text. ← `id`, `place`, `visibility`, `message`, `classify`,
  `store`, `document`, `period`, `spend`, `durable`, `flow`, `provider`, `tool`, `schema`,
  `sanitise`, `stitch`, `screen`, `agent`
- **`job`**: jobs and their schedules (ADRs 0021, 0029). ← `id`, `clock`, `visibility`,
  `message`, `store`, `document`, `flow`, `act`
- **`inbox`**: the `Inbox` trait the engine takes messages through. ← `id`, `place`, `identity`,
  `visibility`, `message`, `store`, `spend`, `triage`, `speech`, `approval`, `agent`, `job`,
  `occasion`, `act`
- **`plugin`**: features a deployment turns on (ADR 0027), each a pure bundle of contributions
  to core's points; one plugin reads another's documents only through what it exports. ← `id`,
  `period`, `store`, `document`, `need`, `job`, `tool`
- **`admin`**: changes to who may see what, and to a room's baseline, that people make through
  grit, each kept with its audit row, under one rule over what a change raises, lowers and
  removes; a place a service shares is labelled from any room (`Command.At`), named as the
  deployment's `PlaceNames` read a person's words. ← `place`, `identity`, `model`, `visibility`, `store`
- **`edge`**: what an edge and the engine share (ADRs 0002, 0017, 0021, 0071): served edges,
  attesting, joins, deliveries, tool requests, a turn's reply read back, the coding runs an edge
  starts and sends a reviewer's findings back to (`EdgeSpawns`), and an outside harness's adapter (ADR 0062). Named for the same idea as the `grit.edge`
  module: this package is the types every side agrees on, that module the loop an edge runs
  over them. ← `clock`, `id`, `place`, `identity`, `visibility`, `prompt`, `store`, `model`,
  `message`, `approval`, `tool`, `admin`, `secret` (it re-exports `Variable`), `agent`, `act`

No source file sits at core's root, and no two packages import each other in a circle:
`scripts/enola-law.sh` fails on a new import cycle.

The test tree mirrors it: the in-memory fakes other modules' tests use are
`store.InMemoryEntryStore`, `store.InMemoryUsageLedger`, `store.InMemoryModelProfileStore`,
`store.InMemoryPeriodStore`, `store.InMemoryLifecycleStore`, `store.InMemoryVoiceStore`,
`recipe.InMemoryRoomReads`, `plugin.InMemoryPlugins`, `job.InMemorySchedules` (with each plugin's
desk), `document.InMemoryDocuments` (which owns the `store.InMemoryTombstones` its keepers mark) and
`durable.InMemoryDurable`; `files.InMemoryFileCatalog` and `host.TempBlobs` make a file area a
test keeps, and `files.NoIntake` is one for an edge's tests that keep no file; `period.TestClosings` builds closings and balance lines,
`id.TestCallSlots` the tool calls a test's tool is told, `clock.SetClock` is a clock a test moves,
and `durable.Probes` compiles the probe sources of core's capture and separation suites. `TestTx`
lives in package `grit.dbos.sql`, because the `null` it holds is legal only inside the DBOS
quarantine (rule 6).
