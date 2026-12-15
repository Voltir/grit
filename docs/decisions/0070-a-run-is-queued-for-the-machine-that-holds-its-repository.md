# 0070. A run is queued for the machine that holds its repository

Status: accepted (2026-11-28); revised (2026-12-14)

Context: a coding run works in a clone, and a clone is on one machine. The one engine (ADR
0015) runs every workflow of its database on its own machine, so a repository cloned only on
a laptop could not be worked in by a deployment whose engine runs on a desktop. The
alternatives turned down: a machine column on runs or conversations (an `ALTER`, when DBOS's
`queue_name` already says where a workflow runs); an attached process serving the clone to
the desktop's engine (every tool call a round trip, and the laptop's checkout read across a
link); DBOS Conductor (it refuses a configured executor id, and grit reaches its edges only
through Postgres, ADR 0002).

Decision:

- **The queue rule.** A deployment declares its machines, by name. Which machine a process is
  (its host's name, or `GRIT_MACHINE`) and where each clone is are configured where it runs. A
  process's name is trusted as its database credential is: whoever logs in as the deployment
  can claim any declared machine. `Machines` names the engine's machine (`local` by default),
  the machine holding each repository (the engine's for the rest), and a run limit for each
  other machine. A conversation's turns, closes, settles, triages and job runs go on
  the queue `Turns.queueOf` gives for its origin: `turns` for the engine's machine, a name
  stored since before machines had queues, and `turns-{machine}` for another's, partitioned
  by conversation either way. A conversation is another machine's exactly when its room is or
  lies within a repository held there: a run of work, and a child spawned within its place.
  Every enqueuer (the engine's inbox and sweep, and an attached link's inbox) applies that
  one function to the same declaration. The run limit is a deployment's share of the
  machine; what protects the machine's memory is admission (ADR 0072).
- **The engine registers every machine's queue**, at its run limit, being the only process
  that registers queues, and **listens to its own alone** (`turns`, `posts`, `shadows`,
  `stitches`): DBOS dequeues every registered queue unless told otherwise, so without the
  listen set the engine would run a laptop's turns on the desktop.
- **Stranded work is reported, not moved.** At each start the engine counts the live
  workflows on a turns queue no declared machine has (a machine dropped, a repository moved),
  and `grit serve` logs them at WARN. They run again once the declaration gives that queue.
- **One executor per machine.** A machine other than the engine's runs one DBOS executor over
  the deployment's database (`Executor`), under a session advisory lock keyed by its name
  (`MachineLock`) and taken before DBOS is built; the lock's connection is its liveness, and
  on losing it the executor stops. Its DBOS executor id is the machine's name, so it dequeues
  only its own queue and recovers at launch only the runs it began; the next open after a
  stop recovers what was `PENDING`. It applies no schema and writes no engine row, start,
  compartments or queue: the engine is their one writer.
- **Builds.** An executor opens only on the version and build of the engine's newest start,
  both a known, clean commit, and under the compartments the database last recorded; each
  beat it reads the newest start again, and stops when the engine has started since. Two
  builds of one deployment version look alike: that is the guarantee's limit.
- **Trust.** A machine's executor is inside the engine's trust boundary: the store cannot tell
  its writes apart. It logs in as the deployment does, over a forward bound to loopback, and
  its secrets sit outside every clone and copy.

Consequences:

- Until a machine's executor runs, its conversations' workflows wait, `ENQUEUED`: its closes
  wait with them, and the sweep enqueues nothing more for a period whose attempt is queued.
- A pinned conversation's files sit in its machine's local file area, which the engine's edges
  cannot see; coding runs take no files from edges.
- Moving a repository to another machine strands what was queued for the old one until it is
  moved back or drained.
- Two machines with one name are refused at declaration (an engine given a run limit, a
  credential named twice) or at the lock (a second executor of one name); one of them is then
  named by `GRIT_MACHINE`.
- An `Existing` clone, a person's checkout, is never changed: its tree, index and HEAD are
  left alone, and each run works in a worktree of it under the machine's copies. An `Owned` clone grit
  makes fetches with its own key alone, never the ssh agent.
- Enforced by `MachinesTests` (the rule and its refusals) and `MachineExecutorLiveTests` (a
  machine's run, its crash and recovery in a second JVM, its lock, each refusal, and both
  stops).
