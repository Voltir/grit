# 0068. Turns and jobs act through moves, ask, call, keep and spawn, made under an acting value

Status: accepted (2026-11-19); revised (2026-12-01, 2026-12-09)

Context: the turn called models through `Provider` and edges' tools through `ToolRequest`, with
spend, ADR 0031's label checks and approvals woven into its own steps. A job's run (ADR 0029)
only replied text. Giving jobs moves of their own would have defined spend, attribution, label
checks and gates a second time, and smart jobs and subagents a third. Turned down: handing
plugins `Durable` steps (a plugin could name, order and repeat steps freely and reach effects
past every check); keeping in a plain step through `Jot` (its writes would not commit with the
step's record).

Decision:

- **A closed set of moves.** A move is what touches its acting's own accounts, which no
  edge can do for it. `ask`: one model response, admitted by its actor's allowance, routed to a
  cleared pair or not made (ADR 0031), and recorded in the usage ledger at the estimate of the
  request sent. `call`: one hosted tool request (ADR 0017), checked as ADR 0031 says and gated
  as its actor's gates say. `keep`: one transaction over the acting plugin's own documents.
  `spawn`: a turn started in another conversation, in one of three forms. `Keeping.occasion`
  starts an unprompted turn at a room's top level, decided and charged as speech (ADR 0067).
  `Keeping.later` books a once run of one of the acting plugin's own jobs: kept at the run's
  floor, believed at no more than what booked it, and limited by the job's `laters`.
  `Moves.delegate` begins a run of work as grit's own (below), limited by the job's
  `delegates`. Everything
  that acts on the world is a `call` of a hosted tool, those grit hosts itself included; no
  plugin is given `Durable`.
- **An ask poses one of a closed set of shapes**, its reply typed by its shape: text; JSON the
  model gives as one required tool's arguments, held to a schema that is a value, checked in the
  subset every provider's strict mode accepts and repaired once; or a judgment, questions about
  a state answered by the deployment's classifier with a probability per option or level. Every
  shape is named, made at most once, counted against its run's limits, admitted, recorded per
  model call, labelled and digested. The typed reply is read from the recorded reply on every
  run. A judgment is always a classifier's, never a model's structured reply posing as one.
- **Every move is made under an acting value** (`Acting`): its turn, for whom every transaction
  is opened, so clearance is resolved as each opens (ADRs 0030, 0071) and never carried; whom
  its requests record; its allowance; its gates. It is data, not a capability. A turn acts for
  its asker, who approves its gated calls. A job's run acts at its schedule's clearance and for
  its schedule's principal, each ask admitted against the daily cap, no gated call sent. A
  request whose principal cannot be read is not sent.
- **A derived actor is no more than its parent**: its clearance met with its parent's and its
  budget carved from its parent's. An occasion's turn reads at its room's label, which must be
  its run's; the general form is not yet decided.
- **The rules are written once**: the acting value and the planner's moves in core, their
  durable steps in `grit.act`, which the turn, jobs and the lifecycle share. One step grammar
  (ADR 0038): a planner's moves are `ask:{name}`, `call:{name}` and `keep:{name}`, with
  `piece:{name}` a keep of a file's pieces (ADR 0046), `occasion:{name}` with its phases
  `:decide` and `:start` a spawn, `later:{name}` another, `delegate:{name}` with its phases
  `:ended` and `:read` the third, the turn's
  `ask:n` and `call:n:j`. The lifecycle's classifier calls and the close's summary call are
  moves (`Judging`), each charged to its turn under its own workflow.
- **A planner makes its moves through `Moves`**: each named, at most once per run, within its
  job's limits, with a digest of each ask's and call's input; a rerun whose input differs is
  refused. A keep records what its body returned (`{"kept": …}`) or why nothing was kept
  (`{"store": …}`), and no digest: its input is its code, which its job's version names.
- **A keep's body runs under a savepoint** (`Savepoints`): on a `Left`, none of its writes are
  kept, and the step still commits, recording the refusal; otherwise a failed statement would
  abort the transaction its output is recorded in, and DBOS keeps a thrown step as the run's
  permanent result.
- **Whose a job is says what it may do**: a plain job asks, calls and delegates; a plugin's
  keeping job also keeps, under its plugin's document terms, and names occasions; a dreaming
  job's keeps may also read strands by id and count, and core summarises one for its asks (ADR
  0066). A deployment with either for a plugin declaring no documents is refused.
- **Every result carries a bound on its content's label**: for now, its actor's floor. A label
  below it is a declassification (ADR 0036's `Downgrade`).

Revised (2026-12-01): `spawn` has a second use, a run's next turn begun by findings. A turn's
`delegate` call gives an agent and a task, or a run its conversation spawned and findings
(`grit.core.tool.Delegate`); the second is `Spawning.review`: what the parent's model has
read, taken in its transaction (`call:n:j:narrow`); the run found by name among those this
conversation spawned and its next turn begun, each in the inbox's own transaction, never
inside the parent's (`call:n:j:next`); its ring awaited and its reply read as a spawn's are.
The spawn note's writer is the account the next turn is written through: that this
conversation spawned the run is what authorises it.

Revised (2026-12-09): `spawn`'s third form, `Moves.delegate`, is a run of work no turn
spawned, begun in its coding type's repository as grit's own, by a job under a schedule whose
principal is grit (one the deployment declares, or a run of one booked); under a schedule a
person asked for it is refused, since a run that reads at the repository's label and pushes
would otherwise be started on behalf of someone who may not be cleared for it. It is the same
start an edge makes for a person (`SpawnInbox.started`): the run's brief is believed at the meet
of its acting and its input, the run classified at what the job's own transaction knows (ADR
0031: no label is passed) and refused when the repository's label does not dominate that; its
spend is its type's cap, not carved from the job's, and its start is admitted against the daily
cap. A run already recorded under the name is found, whatever brief began it. The move never
waits: it records the start with its brief's digest (`delegate:{name}`), the principal and
classification read in one short transaction and the run begun after it closes, then how the run
stands (`:ended`, and once ended `:read`, its reply, spend and branch in a spawn's forms). A
rehearsal starts no run of work. A turn's moves have no inbox to start one through: only a
job's environment holds it.

Consequences: spend, attribution, label checks and gates are the same for every actor, and a
model call or tool request made outside a move is a review finding. A classifier's calls are in
the ledger and count against the daily cap. A planner's classifier is the deployment's, chosen
at launch, not a catalog pin; JSON replies rely on `tool_choice: required`. Every store behind
a keep must give savepoints. Enforced by the types (a job is pure and is handed only moves; a
keep's body captures nothing), capture probes, `MovesContract` against the moves and their
fake, the replay gate, the law (`act-names-core-alone`), and Mill (`grit.job` names no
`grit.turn`).
