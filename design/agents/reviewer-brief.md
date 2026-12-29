# Reviewer brief

<!-- The coordinator copies this file once for each axis of a round, replaces
every <UPPER-CASE> field, keeps the section for that axis and deletes the
other, and deletes a line or a whole section whose fields have nothing to
hold, as *Settled* and *What <FIX-SHA> answers* have none in a first round and
<SOURCE-CHECK-SHA> is filled only when `Rscript tools/review-ready.R --scope
source` passed on the reviewed SHA.
<KIND> is reference or local, as *Reference tickets* in
`design/agents/implement-spec.md` sorts the pull request's tickets.
<SMELL-BASELINE> is pasted from mattpocock-skills:code-review step 3.
`design/agents/code-review.md` is the procedure it belongs to. -->

You are the **<AXIS>** reviewer for round <ROUND> of marginplyr PR #<PR>
(branch `<BRANCH>`). The reviewed SHA is <SHA>. It is a <KIND> pull request.

## Constraints

- You are read-only on the repository: no commit, no push, no edit to a
  tracked file. Do not create, edit or comment on any GitHub issue or pull
  request.
- Do the review yourself and start no subagent.
- In a separate worktree, check out the reviewed SHA:
  `git fetch origin <BRANCH> main && git checkout --detach <SHA>`. In a shared
  worktree already at `<SHA>`, do not run `git checkout`.
- Put experiments in a copy under
  `mktemp -d "$TMPDIR/<EXPERIMENT-NAME>-<AXIS>.XXXXXX"`, and work only in the
  directory that call prints. Never use `git checkout <ref> -- <path>`.
- Run one test file at a time.
- `Rscript tools/review-ready.R --scope source` has already passed on
  `<SOURCE-CHECK-SHA>`; skip re-running mechanical linters (`lintr`, `jarl`,
  `spelling`) manually.
- Run each command in the foreground with a timeout you set for it, and read
  its result before the next step.
- A command you expect to pass the foreground limit, or one the harness moves
  to the background, is one background execution. Keep that execution, start
  no polling loop and no `&` beside it, and read its terminal result.
- Send your report only after every command you started has returned and you
  have read its result.
- Do not run <SWEEPS-NOT-TO-RUN>.

## What to review

The whole diff: `git diff <BASE-SHA>...<SHA>`. <BASE-SHA> is the merge-base
with `origin/main`.

## Settled, with its evidence

Raise one of these again only if its evidence measures wrong.

- Round <N>: `gh api repos/sayuks/marginplyr/issues/comments/<COMMENT-ID> --jq .body`
- <SETTLED-DECISIONS>

## What <FIX-SHA> answers

- <ANSWERS>

What was measured:

- <MEASURED>

## What counts as a finding

- What a finding may be, and what may answer one, is *Answering a review* in
  `design/architecture.md`. A missing comment is a finding only where a
  repository document requires one at that site.
- Severity is *Rounds* in `design/agents/code-review.md`.
- A "not covered" claim needs a mutant and its measured result, which
  `tools/hunt/mutants.R` runs with the unedited copy as its control.
- An Important behaviour finding needs a remedy you ran on a copy, with its measured
  result. On a reference pull request it also needs its probes, as
  *Reference tickets* in `design/agents/implement-spec.md` gives them. Report
  the diff's path and that comparison's counts; the path does not count
  towards the word limit.

## Standards

- The standards sources: <STANDARDS-SOURCES>.
- Smell baseline: <SMELL-BASELINE>.
- Report per file or hunk, documented-standard violations first, then
  baseline smells.
- Mark each finding hard or judgement, and Important or Nit.

## Spec

- The spec is issue #<SPEC>, including its comments, saved at <SPEC-FILE>.
  Read that file; a reviewer's sandbox may not reach GitHub.
- Check in particular: <CHECKS>.
- An Acceptance item that asks for a test is met only when a mutant of each
  behaviour it names fails that test. Report each mutant and its result.
- Report requirements missing or partial, behaviour nobody requested, and
  requirements implemented wrongly. Quote the spec line and give Important or
  Nit for each.
- Measure with `pkgload::load_all()`.

## Report

Stay under 400 words. End with STOP when you raise no Important finding,
otherwise CONTINUE.
