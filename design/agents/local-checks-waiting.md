# Bounded work while waiting or checking

While a Review-ready invocation waits for admission or runs its check, the
submitting agent continues a hypothesis/investigation/evidence loop across both
phases. Keep the original execution handle across both phases, as
[Local checks](local-checks.md#observing-one-invocation) requires.

1. **Account for the submission:** compare every originating requirement with
   the submitted diff. Record omissions and concrete concerns, then prioritize
   hypotheses about changed behavior and directly affected code.
2. **Form a failure hypothesis:** state the contract, the boundary condition or
   error path that might violate it, and the observation that would distinguish
   failure from correct behavior. Derive it from requirements and implementation
   before reading tests to assess coverage.
3. **Investigate:** inspect the relevant implementation, then determine whether
   tests detect the hypothesized failure and whether their assertions establish
   the contract. Use the focused-test recipe or a small reproduction when
   execution would settle the question.
4. **Record and continue:** capture the hypothesis, evidence, coverage gap if
   any, disposition (confirmed, refuted, or pending), and next step. Use the
   evidence to refine the next hypothesis. Once submission concerns are
   accounted for, expand to other package areas while meaningful hypotheses
   remain; route separate confirmed defects through *Separate defects* below.

Use disposable copies of the SHA pinned by the original Review-ready invocation
for investigation and execution. Keep notes, logs, checkpoints, generated
artifacts, and reproductions outside the submitting worktree. Each evidence
record names its SHA and environment; a later-main confirmation is separate
evidence and cannot establish what the submitted commit did. Prepare the PR
explanation and validation record there too, leaving the gate outcome pending.

When meaningful hypotheses are exhausted, checkpoint what was investigated and
what would supply new evidence, then wait on the retained invocation. Finding
no defect is normal; neither activity nor finding counts have quotas. Revisit a
settled hypothesis when new evidence warrants it, rather than repeating a pass.

Reading, searching, small reproductions, and explicitly selected focused tests
are allowed. Full-suite runs, successive files reconstructing a suite, builds,
rendering, and continuously adding agents are outside this workflow. The same
agent owns the loop; it is separate from `mattpocock-skills:code-review`, whose
first round follows the branch's `source` invocation. Exploration is not
another gate.

Observe the original invocation at natural work boundaries through
[Observing one invocation](local-checks.md#observing-one-invocation). Admission
is automatic: continue the bounded work without an agent-ready handshake or
delaying the check. Immediate interruption of reasoning is not assumed. When a
transition is observed:

- **Check completion:** briefly save the current hypothesis and next step;
  stop and collect any additional execution and its owned children, then
  prioritize the actual terminal check outcome. Dispose of the test copy only
  after shutdown. Partial or interrupted execution, or execution that skipped
  a relevant test, is not a pass.
- **Required fix confirmed:** use the retained Review-ready handle to cancel
  only this invocation under [Cancellation](../../tools/review-ready-runner.md#cancellation).
  Confirm terminal completion and cleanup, and stop and collect any additional
  owned execution, before editing, committing, and submitting a fresh request.
  A suspicion alone warrants investigation; an unrelated defect follows
  *Separate defects*. Neither cancels this request.
  If the check already completed, preserve its result for that SHA; it does not
  certify the later fix.
- **Pass:** resolve concrete open concerns, then proceed to the step the
  invocation precedes. Unfinished broad exploration or unrelated issue
  preparation does not delay that step once concrete submission concerns are
  resolved. Failure and NOTE handling remain as defined in
  [Recording the outcome](local-checks.md#recording-the-outcome).

Reports focus on useful findings and unresolved concerns with concise evidence.

## Separate defects

For a confirmed defect outside the required submission fix, collect:

- the violated contract and its source;
- a minimal reproduction, expected behavior, observed result, and impact;
- the exact tested SHA, environment, and any relevant-test skips or limitations;
- current-main status, checked at an explicitly recorded SHA using a separate
  disposable copy when reproduction is needed; and
- a duplicate search across open and closed issues and relevant pull requests,
  with the queries and matching links recorded.

Decide a defect of the package by
[*Which defects are fixed*](triage.md#which-defects-are-fixed), and handle a
private defect as that section says. Follow
[the issue tracker guide](issue-tracker.md) and publish an English GitHub issue
for any other defect that is nonduplicate and remains valid on current main, or
at the reviewed SHA for a Nit a review sends here, or at the measured head for a
rare form a sweep or a crossed matrix lists. Close it at once where the
decision is `wontfix`. Link an existing report for a duplicate; record a
main-fixed defect without opening a new one. Keep unconfirmed hypotheses,
unavailable main/duplicate checks, and failed publications as pending notes
with the evidence and next action outside the submitting worktree. Keep
repairs as separate tasks. If the original check finishes during this
preparation, checkpoint it and prioritize that outcome; resume publication
separately without holding up that step.

## Focused-test recipe

Each submitting worktree may have at most one additional focused-test or
reproduction execution at a time, including any later-main confirmation. Keep
testthat parallel execution explicitly disabled. Different worktrees may each
run one concurrently; after an execution and its owned work stop and are
collected, that worktree may start another relevant target independently. There
is no user-wide additional-execution limit, duration cap, backend-thread cap, or
aggregate CPU or memory bound.

Select one relevant existing test file explicitly. Inspect its helpers, setup,
teardown, and any subprocesses before running: one file alone does not establish
that it is lightweight. Account for how to stop and collect its owned work
through the execution interface; select a smaller reproduction if that cannot
be established. Never replace a missing or empty selection with the suite.

Create a disposable copy of the submitted SHA outside the submitting worktree.
Use the SHA pinned by the retained Review-ready invocation, not a later HEAD:

```sh
submitted_sha='<40-character SHA from the Review-ready invocation>'
focus_workspace=$(mktemp -d "${TMPDIR:-/tmp}/marginplyr-focused.XXXXXX")
mkdir "$focus_workspace/source"
git archive --format=tar --output="$focus_workspace/source.tar" "$submitted_sha"
tar -xf "$focus_workspace/source.tar" -C "$focus_workspace/source"
```

Check each preparation command succeeds before continuing. Save the following
as `$focus_workspace/run-focused.R`, outside the submitting worktree:

```r
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L || !nzchar(args[[2L]])) {
  stop("Supply a disposable source directory and one explicit test filename.")
}
copy <- normalizePath(args[[1L]], mustWork = TRUE)
target <- args[[2L]]
if (!grepl("^test-[A-Za-z0-9_-]+[.][Rr]$", target)) {
  stop("Select one test-<letters/digits/_/->.R filename, not a path or pattern.")
}
test_dir <- file.path(copy, "tests", "testthat")
stem <- sub("[.][Rr]$", "", sub("^test-", "", target))
filter <- paste0("^", stem, "$")
selected <- testthat::find_test_scripts(test_dir, filter = filter,
                                       full.names = FALSE)
if (!identical(selected, target)) {
  stop("Selection must resolve to exactly the requested existing file.")
}
Sys.setenv(TESTTHAT_PARALLEL = "false")
testthat::test_local(copy, filter = filter, reporter = "summary",
                     stop_on_failure = TRUE)
```

Run it with the chosen filename, for example:

```sh
Rscript "$focus_workspace/run-focused.R" "$focus_workspace/source" test-example.R
```

Retain this focused-test execution's handle separately from the original
Review-ready handle. A yielded execution is still active: do not start the
next focused target until it and its owned work have stopped and been
collected. The copy contains generated files and snapshot side effects; the
submitting worktree stays clean for admission. Store logs and checkpoints
outside that worktree too. After shutdown, remove the disposable workspace.
A focused result never replaces the fixed gate or supplies its outcome.
