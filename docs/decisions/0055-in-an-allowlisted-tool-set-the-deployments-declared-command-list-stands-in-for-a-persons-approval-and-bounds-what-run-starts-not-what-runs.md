# 0055. In an allowlisted tool set the deployment's declared command list stands in for a person's approval, and bounds what `run` starts, not what runs

Status: accepted (2026-11-02); revised (2026-11-27, 2026-12-07, 2026-12-10)

Context: ADR 0017 has a person approve each `write`, `edit` and `run` before it runs, and a
deployment with no one to answer (a run with arguments, `grit serve`) offers only the tools that
read. A coder that works unattended needs to change files, build and commit with nobody
watching, as a Claude Code coder does with a list of allowed commands and no prompts.

Turned down:

- Asking per call, as today: nobody is there to answer in an unattended run.
- Standing approvals a person grants once per conversation: ADR 0017 turned these down, and they
  still ask someone.
- Predicates over a command's arguments: a predicate cannot be shown to the model or to a person,
  and filtering flags buys nothing while a listed build runs the checkout's code.
- A shell command line checked against the list: a shell reads what follows the first word.

Decision:

- **The list is the approval.** In an allowlisted set (`Offered.Allowlisted`, `Coding.allowlisted`)
  the deployment's declared `Allowlist` stands in for a person's approval of `write`, `edit` and
  `run`. It is given once, when the deployment is declared, per command shape (`Exactly` an argv,
  `Leading` with one, or `Following` with at least one more), never per call; none of the three asks.
- **What remains.** `write`, `edit` and `run` still require a call stamped at Member integrity, so
  only an attested asker's turn drives them. `run` takes a program and its arguments, with no
  shell, and `Allowlisted`, a sealed capability, starts only what the list permits, for at most
  its longest (never past `Runs.Longest`, 60 minutes); anything else is refused and nothing starts. The
  default offers are unchanged: the set is opt-in (`GRIT_TOOLS=allowlist`).
- **What it does not bound**, by name:
  - a file `write` puts in `.git` (a hook, `core.hooksPath` in `.git/config`) runs at the next
    listed `git commit`;
  - a listed build (`./mill`, `scripts/check`) runs the checkout's code, which `write` and `edit`
    change, so with a build listed, `run` can start any program;
  - the network, which a build reaches;
  - the OS user's other credentials (ADR 0054's adversaries).
  So the list names the programs `run` starts and removes the shell; it is not a boundary on what
  those programs do. What it buys is an accident bound: no one-line `rm -rf` or `curl … | sh`,
  and two deliberate calls before foreign code runs. What one admitted command would do to the
  machine beyond the checkout is the machine guard's to judge (ADR 0069).
- **A program outside the checkout.** A rule may name a program by an absolute path outside the
  checkout, such as a wrapper that runs the checkout's commands in a container. It starts as
  the machine's user, in the checkout, with that user's `HOME` and the other passed variables;
  the guard reads its arguments, never its path (ADR 0069). What it may reach is its own to
  limit: a wrapper that keeps commands from the home directory enforces that wholly itself. A
  wrapper's rule names the program it runs (`wrapper make …`), since a rule of the wrapper
  alone admits `wrapper sh -c …`, and that program is not also listed bare, which would let
  `run` start it outside the wrapper.
- **Output from outside.** A rule the list declares outside (`Allowlist.outside`) is one whose
  commands print text from outside grit, such as a page a program fetched; what they print is
  believed untrusted, so a run's gate hides it from a coder that holds write, run and offer
  (ADR 0036). A spawned coder whose type declares such a rule may put a question to what is
  hidden with `extract`, never read it; its type's own model answers, shown only that output and
  the question, so a type that declares an outside rule is declared on a model no weaker than
  Haiku 5.5. A `grit work` turn has no type and stays sealed, so a repair a person starts by hand
  cannot extract.
- **Why it is accepted:** it is the grant a Claude Code coder runs under, its allowed commands
  and no prompts, so a bench compares the two harnesses on like terms; and it holds only until an
  OS boundary contains what runs.
- **Under `grit serve`** a repository a coding subagent works in is served at its place by an
  edge of its own on its clone's machine (`LocalEdge.served`), and the allowlisted set runs
  there with no prompt, in the working copy of each run: a child a turn delegates to, a run the
  commands edge starts, or a job's run. Who may start one is bounded by the type's `requires`
  and the repository's label. Those runs push their branches and offer pull requests only when
  the clone declares `PullRequests.FromEveryRun`; then whoever can start a run causes a push,
  with no approval first, and the pull request is the person's review. A program a run executes
  from its copy runs as the user the deployment is served as, and can read the remote's token
  while another run pushes and the deployment's environment file at any time, so a deployment
  that turns served pushes on wraps every allowlisted program that runs the copy's code. What
  bounds what reaches the remote: the daily cap on runs started, each coding type's spend cap,
  and the sweep, which deletes branches under the clone's prefix there once they are done with;
  an open pull request nobody reviews stays until a person closes it.

- **Long runs.** A command still going after `run`'s wait outlives the call: its id comes back,
  and `tail` and `stop` take it (`Runs`). It belongs to the edge's process, not the turn's
  workflow, so no step changes and one call still waits at most `Shell.Longest`. Its handle lives in that process's memory and is forgotten on a
  restart, which answers `Gone`, never a throw: a table or a `Job` (ADR 0029) would outlive a
  process that no longer holds the program. Handles are per checkout, not per conversation:
  any conversation working there reaches them, as it reaches the checkout. The chat's end kills
  what is going; a signal leaves an orphan to its timeout or to the next start's sweep, which
  kills a run whose process left it. Its output is a file under `.grit/runs` in the checkout,
  killed past 16 MB, at most four going and eight ended kept: never a table. An answer is sent
  again with every later call, so an output past `RunAnswer.WholeBytes` is answered as its size,
  that file, its lines that look like failures, numbered as `read` numbers them, and its tail.
- **Long answers.** An MCP server's answer too long to show whole (`Clipped`'s limits) is shown
  as its ends, as a run's long output is: its first lines and its last (`Clipped.ends`, the tail
  `Clipped.TailLines` within `Clipped.TailBytes`, the bound a run's tail shares), and between them
  which lines were cut, or how many bytes from which character, and to call again asking for
  less. Keeping the whole answer for a later read is not built: it would be kept at its
  service's place, never in the checkout, and fetched by a call checked as the original was.
  An answer its server's extension cut into parts, or a JSON list cut to its leading items, is
  cut as before.

Consequences:

- An unattended run can change files, build and commit. A deployment that wants a person in the
  loop keeps `Offered.All` in the chat.
- `Deployment.of` refuses only `Offered.All` while a served edge cannot answer an ask; an
  allowlisted set asks no one.
- The list is code a person reads once, and the model is told it whole in `run`'s description,
  from the same value that is enforced.
- Enforced by the sealed `Allowlisted` (probe `AllowlistedCaptureTests` in `grit.core`), the
  toolbox's capture set, which never names `Processes` (probe `AllowlistedCaptureTests` in
  `grit.tools`), and `AllowlistTests`.
