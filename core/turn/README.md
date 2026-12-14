# grit.turn

The durable turn: one workflow per user-visible turn — weigh its root by the answers triage
kept, or, for a message said to grit whose answers its recipe reads, by live triage's set
asked of it (`TurnWeighing`), route it (the pairs cleared for what it reads, under the day's
ceiling; its root's task asked when those span grades; the grade, reasoning and calls allotted
from that, raised to its room's baseline; ADR 0031), decide what it offers (its tools and its system prompt as fragments, among them its own room's label and, in brief, who may see what and how grit keeps it; ADRs 0016, 0017),
shaped by its deployment's recipe (ADR 0025), place its message among the
conversation's agenda (ADR 0008), draw its window (its search query written, what that finds judged, only what passed packed; ADR 0040), appended after the window its conversation carries when the turn can send that unchanged, else afresh (ADR 0052), call the model (each call gated by what the turn has read, its tools refused when what it read is not believed enough for them; ADR 0036), send its hosted tool calls to
the edge serving its directory and wait for their answers, append, summarise.
Written against `grit.core`'s seams and `Durable`, never DBOS, so its tests run it over
core's in-memory fakes (`InMemoryDurable`, `InMemoryEntryStore`).

The turn is one flow (`grit.core.durable.Flow`), its files in this order, each reading those
before it and, of `Turn`, only its names and pins:

- **`TurnShown`**: what the model is shown: the tools each call offers (its tool set's,
  whatever its gates decide), the notes a gate adds, the request built part by part from the
  window carried and drawn and the turn's own entries, the items it shows.
- **`TurnRound`**: the tool loop, as a flow, and what its steps act through (`Env`); what a
  loop runs under (`Looping`) and where it stands (`Progress`), on the wire.
- **`TurnRounding`**: the loop's `Env` over a turn's env and tools; a call bound again inside
  a step's body goes through its one rebinding.
- **`TurnSteps`**: every other step as a value, with its body; what they act through (`Env`)
  and its implementation, `Turning`; what crosses between them.
- **`TurnAssembly`**: the steps the window is drawn in, from the placed message: the window
  carried, the query, the search, each batch judged, the window packed.
- **`TurnFlow`**: the description: the steps in order, which run when, and what follows the
  reply. Which steps a turn records, and in what order, is read from it alone.
- **`Turn`**: the body that runs the flow and the readers of a recorded turn, each reading it
  over the flow (`running`, `rebuilt`), beside the step names and pins.

The other files are the helpers these steps call: an offer (`TurnOffer`), a route
(`TurnRoute`), the agenda, a verdict, a summary, a judge, what a search found judged (`TurnRelevance`), a gate (`TurnGate`), hosted calls
(`TurnHosted`), the tool calls (`TurnTools`), the loop's pure decisions (`TurnLoop`), and the
recorded codecs (`TurnJournal`).

## What a turn is offered

`TurnOffer.decide` offers a turn its tools in this order: the hosted tools of its `TurnTooling`
that the live edge serving its workspace advertises, then the others it advertises that
`Hosted.advertised` offers, less any whose name one of the tooling's has; then, on an addressed
turn, the tools advertised at each service `reaches` links its place to that `Hosted.advertised`
offers, less any whose name an earlier tool has; then the tooling's `conversing` tools unless its
recipe briefs the turn for one task (`Briefing.Tasked`); then its own `tools`; then its `operator`
tools when its origin is the operator's (`Audience.operator`); then its `administering` tools when
its root is `Addressed` or `ByName` and its origin is colleagues' (`Audience.Colleagues`).
After its own tools it is offered `delegate` (`TurnDelegate`), when its deployment declares
subagents, its root is put to or heard by grit (never an occasion's, nor a spawned child's), its
room is no direct message's, and a person's account wrote its first entry, as
`SpawnInbox.spawned` requires; that last read is made only when the rest hold.

A `delegate` call binds to `Bound.Delegating`, and its round records it as
`Kind.Delegating(agent, task)`. It is settled through `Spawning.spawn`, not run: in
`call:n:j:narrow` (the parent's transaction reads its type, its own conversation's room and its
earlier children, and decides), `call:n:j:spawn` (the child recorded and started),
`call:n:j:await` (the wait for the child's ring: DBOS's `Received`, named so by `Turn.Step.named`),
`call:n:j:ended` (its end read after a wait passes) and `call:n:j:read` (its reply, spend and branch
read in the parent's transaction); then `call:n:j` keeps what the child came to, answered from the
type its round recorded, a reply fenced in `<reply>` and believed at its own integrity met with the
turn's level (`Delegated.said`, `TurnDelegate.believed`).

A turn whose offer is rooted on a spawn note asks, once its steps to `append` are done and before it
rings, for its run's branch (`TurnBranch`, under the patch `branch-state`): `branch:send` reads its
note's type and check and sends grit's own `branch_state` call (`BranchRequest`, a turn's ending
slot) to the edge serving the type's repository, nothing for a type that codes nowhere, then waits
for it as a hosted call (`branch:expire`, `branch:abandon`). The answer stays on the request, where
its parent's `call:n:j:read` and an edge's status read it, each only where its transaction reads the
run's room. A turn that fails before its offer has no workspace and asks nothing.

Of its own tools a turn is offered, in that order, by four questions: what runs its conversation
(the recipe's briefing: `conversing`), every turn (`tools`), who reads it (its origin's audience:
`operator`), and what it answers in which room (its root and audience: `administering`). The coding
tools, `hosted`, the deployment's `Offered` chose.

Before them all, a turn whose gate could hide an item (`ToolSet.mayGate`) is offered `read_hidden`
and `extract`, unless it is briefed for one task in a workspace (a run of `grit work`, or a spawned
coding child: `Hiding.Sealed`, `TurnOffer.Recorded.hiding`): what such a turn's gate hides stays
unread, and its stub and the gate's note say so. A spawned child whose type's allowlist declares an
outside rule, as its offer recorded it, is offered `extract` alone (`Hiding.Extracting`): it may
ask what is hidden a question, never read it.

Every turn of a spawn-rooted conversation (root `Spawned`: its first entry is a spawn note,
`SpawnNote`), whatever its origin and its own first entry, is offered from its type's tooling instead
(`TurnTooling.at`): briefed for one task, its type's persona, the services its type reaches, and,
for a coding type, the coding tools its allowlist permits, at its type's repository; none of the
deployment's own, operator, administering or conversing tools, and no subagent. Its hosted tools
are offered only where an edge serves that repository, as any workspace's are. Its calls are made
under its type's pins (`pin-models`), met with its room's clearances as every turn's are, and a
child whose type is not declared ends at that first step (`TurnFailure.Undeclared`). Each round's
gate admits its call under the spend cap its conversation's first entry recorded (`Payload.Spawn`,
read by `SpawnNote`), in every turn of that conversation, whatever its origin: once its recorded
calls reach the cap, or one was not priced, the turn ends before that call (`TurnFailure.OverCap`).
A turn that reads no note ends there too, as the store's failure (`Rounding.CapUnread`), never
uncapped, when its origin is `Origin.Spawned` or it reads none of its own entries (a note may be
hidden from it). Any other turn that reads no note is not capped. So once a spawn-rooted run of
work's first period is purged, its retention after it closes (`Windows`), it has lost its cap, its pin and its type's
tools: whatever starts a later turn of such a run must refuse it. Its parent reads `OverCap` as
`Delegated.Limited`, by the same `SpendCap.admits`. Once its flow returns, however it ended,
`Turn.body` rings its parent with its ending (`SpawnInbox.returned`), outside any step: a rerun
rings again and the ring's key keeps one. The parent takes the ending from the ring, since the
child's workflow status says it ended only after its body returns. A child whose step threw rings
nothing; its parent reads its workflow's error as `Otherwise` at its next `Spawning.Every`, at most
5 minutes later.

Its prompt, in order: the base (`TurnPrompt.TaskBase` when briefed for one task),
`TurnPrompt.Candour`, `TurnPrompt.Answering`, `TurnPrompt.Security` (not when so briefed),
`TurnPrompt.Briefed` when it is briefed, its edge's fragment, what its edge says its reply shows
(`renders`, `TurnPrompt.rendered`), where its reply goes (`TurnPrompt.destination`), what it is
called (`persona`, `TurnPrompt.called`), `TurnPrompt.unprompted` when its root is heard
(`TurnPrompt.unpromptedAtTop` when its venue is its room's top level), `TurnPrompt.occasion` when
it is rooted on a job's occasion, how its persona sounds
(`TurnPrompt.voiced`), its own room's label (the transaction's floor, `TurnPrompt.room`), what it
may reach there, what it reaches besides (`TurnPrompt.reached`, for each reached service offering
tools), the voice set with `/set voice` at a terminal alone (`Audience.Operator`; none for plain),
the instruction files the edge read there, and, after them, the instructions each reached
service's edge declared there, for each reached service offering tools.
