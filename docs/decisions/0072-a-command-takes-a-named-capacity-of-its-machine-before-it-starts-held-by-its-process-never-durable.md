# 0072. A command takes a named capacity of its machine before it starts, held by its process, never durable

Status: accepted (2026-12-09), revised (2026-12-10)

Context: several harnesses build on one machine: grit's coding runs, Claude Code, a person at a
shell, another deployment. Each sees only its own builds, so their run limits (ADR 0070) add up
to more memory than the machine has, and a build that starts too many is killed by the kernel.
A build's memory is used while it runs and free once it ends, so what needs counting is what is
held now, not a reservation that outlives its process. The alternatives turned down:

- **a durable lease table**: a crash leaves rows, and not every process that builds reaches
  Postgres;
- **leases with renewals**: a `kill -9` would hold the memory until the lease expired;
- **partitions**, a fixed share for each harness: idle memory would sit unused;
- **requests on the allowlist**: one figure must reach both grit's runs and an outside `./mill`,
  and would be stated twice, with a second matcher in bash;
- **the commands edge serving admission** (ADR 0062): it runs on the engine's machine alone,
  and every machine that builds needs it.

Decision:

- **A machine's allocatable** is a total of memory and CPU, with named capacities (`build`) as
  caps over that one total: they bound it, they don't partition it. A request fits when it is
  within its capacity's cap, counting that capacity's holds, and within the total, counting
  every hold; a capacity the machine does not declare is bounded by the total alone. A request
  larger than the machine is not refused: each part, memory and CPU, is cut to the smaller of
  its capacity's cap (when declared) and the total, and the cut request waits as any other,
  which means for the whole capacity. What is admitted is the cut, and a held command is told
  its cores from it, so a build sized for a larger machine runs on a smaller one.
- **The request is read from the repository**, its checked-in `.grit/requests`: the first line
  whose words begin the command names its capacity and amount, or `none`. A command no line
  matches runs unadmitted.
- **Holds are not durable.** Each hold or waiter is a file in one directory on the machine,
  locked by its process, so the kernel frees it when the process ends, however it ends. The
  allocatable is a file there too, written by the machine's owner.
- **Waiters are admitted strictly in arrival order**, across the machine.
- **`LocalRuns` admits grit's commands** before they start, after the machine guard (ADR 0069)
  has cleared them, and holds the admission until the process ends. A waiting run has an id and
  says it is waiting. **Outside harnesses ask the machine listener**, which every grit process
  that opens the directory for serve or an executor serves on loopback, behind a token kept in
  that directory; each repository's `./mill` and `scripts/check` call its client, which **fails
  open**: with no listener answering, or an answer it does not know, the command runs unadmitted
  and says so.
- **The callers the engine waits on bound their whole call, waiting included.** The engine
  abandons a hosted call it has waited on past `Calling.RunWithin`, so a model's `run` answers
  within its own wait, and a check or a commit's compile that waits on a run inside one call
  stops it, waiting or going, at its own deadline, under `RunWithin`.
- **The label rule.** Who holds a capacity is named only to a reader whose place equals the
  holder's: that command was a checked write to that workspace (ADR 0031), and the reader's
  request passed the same check for the same place. Everyone else is "another run". A run of
  work's place is its own (`Repository.run`), so sibling runs of one repository do not see each
  other's commands; the machine listener names its own deployment's holders to its token's
  bearer, and no other deployment's.

Consequences:

- A deployment's run limit is now a share of the machine, not its protection: admission is what
  keeps the machine's memory.
- A build that orphans a child (its process killed, the child left running) frees its hold while
  the child's memory is still used; that memory goes uncounted until something sweeps it.
- No table, no `ALTER` and no workflow step change: commands run in the edge process, and a
  refusal reaches a step only as text.
- Enforced by the compiler (`Admissions` is a capability every `LocalRuns` is given, with
  `Admissions.unbounded` the explicit opt-out), `LocalAdmissionsTests` (the rule, the order,
  holds freed with their process) and `MachineListenerTests` (the outside path and its labels).
