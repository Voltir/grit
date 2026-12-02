---
name: review-run
description: Review a grit coding run that `delegate` started (a grit coder, such as DeepSeek, writing in its own copy): find problems with one reviewer, challenge each with an adversarial verifier, then send only the confirmed findings back, take the run over, or land it. Use when a delegated run's `delegate_status` has replied.
---

# Reviewing a delegated run

A run that `delegate` started writes on its own branch, `grit/<run>`, in a copy that is a worktree of
grit's main checkout. Its branch is in this repository's refs without a push, and grit commits what
the run left uncommitted at each turn's end. Its coder is cheap and not yet trusted (Nick,
2026-12-01), so nothing it wrote lands without this review. Run it in grit's main checkout, as the
run's manager, given the run as `delegate` answered it (`<repository>/<run>`).

## Steps

1. **Read how it ended.** `delegate_status` with `within` at most 50 (Claude Code drops an HTTP MCP
   call that sends nothing for 60 s). Note the reply, the branch, the stat, the check's verdict and
   the cost. A run still working is asked again later; one that failed with no branch is reported
   and ends here.
2. **Read the design first.** Compile the run's copy at its head (`git worktree list` names it; `./mill
   __.compile` there), then `scripts/scout surface --since origin/main --root <copy>`: every definition
   whose Scaladoc or signature the run changed, with marks for capabilities, visibility and result
   types gained or lost, and test names added and removed, no bodies. From it and the run's reply,
   write down the design, sharing and doc findings before reading any body. Then `git log
   origin/main..grit/<run>` and `git diff origin/main...grit/<run>`, read where the surface or the
   reply points, not top to bottom: `surface` shows no bodies, and a change only the compiler sees
   (an inferred type that moved with no line of its definition changed) is not listed. Write the
   task, the reply, the surface, the check's verdict and the manager's first findings to a scratch
   file; the diff goes beside it, not in it. The finder and the verifiers read that file, never a
   summary of it.
3. **Find.** One `general-purpose` agent on Opus, read-only, given the scratch file, the task and
   the copy to read. It reads the surface and the reply first, then the bodies the surface points
   at, and the diff only where those leave a question. It reports findings as a list: file, line,
   what is wrong, the concrete input or state that shows it, and how sure it is. It checks the
   change against the task, CLAUDE.md's style rules (including tests seen red first, capture and
   separation, replay), and what the change broke elsewhere (`scripts/scout uses`). It writes
   nothing.
4. **Challenge each finding.** One verifier agent per finding, in parallel, told to refute it: read
   the code at that line, try to show the claim false, and answer `real`, `plausible` or `not real`
   with the evidence. The verifier is given the finding and the code, never the finder's reasoning.
   Its model is Opus unless the manager is measuring another (grit/881: a cheaper verifier is
   adopted only after it confirms wisdom's past real findings on their pre-fix diffs).
5. **Decide.** Keep `real` findings, and `plausible` ones the manager confirms by reading the code.
   - **None left:** go to step 6.
   - **Some, and the run has turns left** (3 in all): send them back as its next turn
     (`delegate_findings`; where the commands edge does not serve it yet, a new `delegate` run whose
     task names the findings and tells it to `git merge grit/<run>` first). Each finding is specific enough to check.
     Then start again at step 1.
   - **Some, and no turns left, or a finding the coder cannot fix** (design, or a repeat of a fixed
     one): the manager takes it over, fixing in the fixer worktree on a branch from `grit/<run>`.
6. **Land.** A branch from `grit/<run>` in the fixer, its commits kept (their author is the run;
   amend nothing the run wrote except by a new commit), a pull request whose body names the run and
   its cost, then `/land-prs`. Its checkpoint records the run's DeepSeek cost and each finding sent.

## What it never does

- Land a run's branch unreviewed, or with a finding left unresolved.
- Send a finding the verifier did not uphold.
- Give the verifier the finder's reasoning, or let one agent both find and verify.
- Push the run's own branch: the copy belongs to the run, and the manager's branch is the one pushed.
- Spend more than the run cost in review without saying so: the review's agents run on Claude
  Code's own model access, not grit's API budget, but their count is reported.
