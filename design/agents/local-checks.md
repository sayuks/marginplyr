# Local Review-ready checks

This is the operational authority before publishing a marginplyr commit for
review. The [runner guide](../../tools/review-ready-runner.md) owns setup,
artifacts and cancellation; the [specification](../specs/review-ready-repository-runner.md)
and [ADR 0039](../adr/0039-run-review-ready-from-the-target-worktree.md) own the
accepted design. CI remains the cross-platform and release-matrix authority;
[Tiers and path filter](../../tools/ci-queue.md#tiers-and-path-filter) says
which of it a pull request runs.

## Rollout state

The drained Mac cutover completed on 2026-11-02. The repository-owned R
command below is the required operational entry. The installed CLI and obsolete
checker-owned state and diagnostics were removed, and the user-wide Codex/Claude
instructions were updated together. The
[retirement guide](../../tools/review-ready-admission.md) records the operation.
Old worktrees and their existing sessions are outside migration scope.

Cutover completion does not establish a package-check result.
[PR #1124](https://github.com/sayuks/marginplyr/pull/1124) records real `source`
and `full` results by pinned SHA, retained execution handle and terminal outcome.

FIFO adoption completed on the maintainer Mac on 2026-11-03 for
`604f1aebfeb954234e8c672d773c5906670621ec`. The
[adoption evidence](../../investigation/review-ready-fifo-adoption-2026-11-03.md)
records the empty pre-adoption process/queue state, real-process fixtures and
real full result. Older nonparticipating runners retain heavy exclusion but
fall outside FIFO; old worktrees remain outside migration scope.

## Boundary and scope

Run one invocation against a clean committed `HEAD` before opening a non-draft
pull request, marking a draft ready or requesting review, or pushing to a
pull request already ready for review. Alternatively return the pull request
to draft before pushing, and check before making it ready again.

Before either scope, complete the agent-owned
[current-main assessment](integration.md#check-the-current-base), including any
required integration. Inspect the submitted diff and its effects, choose a
scope, and supply a concrete reason. Run from the worktree root:

```sh
Rscript tools/review-ready.R --scope source --reason 'Explain why package build/check can be omitted.'
Rscript tools/review-ready.R --scope full --reason 'Explain the package-check obligation.'
```

`source` runs repository contract consistency and the mandatory six checks,
then omits heavy verification. `full` runs that same baseline, then waits for
the shared heavy slot and automatically
builds and checks the source tarball. The AI makes this judgment; the runner
does not infer scope from paths or reuse a previous result.

Except for the evidence-backed cases below, package-affecting changes require
`full`: changes to package code, tests,
examples, vignettes, data, installed files, dependencies, generated
package documentation, generation sources, build exclusions, or tooling whose
effects change a package-check result. A package-tests-only change is
package-affecting.
Light prose, documentation or research may use `source` when its effects
justify omitting package build/check. A filename, directory, extension or
exclusion from the source package alone is insufficient. Use `full` when the
effects are uncertain. Change-specific checks still establish the changed
tooling's contract; a package-check pass alone cannot do that.

### Package-unaffected infrastructure changes

Choose scope over the cumulative diff from the latest verifiable successful
full-checked ancestor to the submitted SHA. When none is available, use the
merge-base with freshly fetched `main`. Record the immutable baseline and
target SHAs, why that baseline applies, changed content, its consumers and
effects, and the relevant checks and results. A harmless final commit cannot
hide an earlier package-affecting change. Each source result explicitly records
`package build/check, complete suite and snapshots omitted`; an ancestor's
full result certifies only its own SHA and is never inherited.

CI, development-tool, verification and standalone command/process-fixture edits
may use `source` when their content and consumers establish no package
build/check effects and their relevant contract/behavior checks pass. A path,
build exclusion, executable-code edit or infrastructure label alone decides
neither scope. Standalone tooling fixtures differ from package tests/fixtures,
which remain package-affecting. Run the affected infrastructure command/process
fixtures as change-specific verification; routine static consistency does not
establish their behavior and does not execute those suites automatically.

For example, the isolated PR #1372 repair
`42d68446423b98cc448a0baf0123c1822866aa61..7537e98d9c4a514d9996cff9cea1a266ab3f53d7`
qualifies for source plus relevant command fixtures after confirming the two
expectation repairs and standalone fixture have no package-check consumers,
with mandatory consistency present. The earlier package implementation in that
PR still requires full when included in the cumulative diff. A change to a
package test, dependency, installed file, build behavior or an unresolved
consumer also requires full. There is no automatic diff classifier.

### Equivalent explanatory edits

Under [ADR 0041](../adr/0041-check-generated-documentation-before-omitting-heavy-checks.md),
ordinary explanatory comments, whitespace/line-break formatting and prose-only
roxygen edits within existing files may use `source` when execution and
verification effects are established as unchanged. Assess the whole diff from
the latest verifiable successful full-checked ancestor, or the merge-base with
`main` when none is available, through the submitted SHA. An earlier full result
certifies only its own SHA; prior full success is not a prerequisite.

For every changed R file, retrieve both immutable revisions and compare
`parse(file = ..., keep.source = FALSE)` results with `identical()`. Unparseable
or unequal expressions require `full`. Inspect the committed generated diff:
no change, or explanatory prose/formatting alone, may qualify; NAMESPACE,
usage, executable examples and other behavioral/structural metadata require
`full`. Also inspect consumers of the changed text, including source scans,
generation, snapshots and source-location-sensitive diagnostics. Use a focused
check when needed to settle their effects; parse equality alone is insufficient.

Record both SHAs, baseline basis, changed files, parse outcomes, generated-diff
assessment and text-consumer findings with the scope reason. Expression-rewriting
refactors, lint/coverage directives, additions/deletions/renames, other package
effects and uncertainty require `full`. Mixed submissions need justification
for every other edit too. Byte-different tests remain subject to the independent
timing-proposal eligibility rules; this exception does not relax those rules.

### Priority metadata

Register new tests at the end in native discovery order before submission,
remove deleted names, and treat renames as deletion plus addition. Both scopes
and CI require complete registration under the
[registration specification](../specs/review-ready-preregistration.md).

Measured priority adoption may use `source` when its only check-affecting change
is `Config/testthat/start-first`, and package code, tests/helpers, installed
files and dependency declarations are unchanged from a successful full result.
Verify the proposal's evidence is still eligible, the patch matches that
proposal, and native dispatch still selects every discovered test exactly once.
Accompanying instructions or proposal-report wording do not by themselves add
a full-check obligation. Record the earlier full SHA and these checks as the
reason for `source`; changed test inputs, dispatch machinery or other package
effects still require `full`.

Pure duplicate removal from `Config/testthat/start-first` may also use `source`
after a successful full result when all other check-affecting inputs are
unchanged. Require still-eligible full evidence, unchanged package code,
test/helper bytes and membership, installed files, dependency declarations and
dispatch machinery. Remove only later identical literal entries and prove
strict parsing plus exact equality of native ordered discovery before/after,
with every discovered file selected once. Record the full SHA, repaired SHA,
comparison and reason. Accompanying measured adoption still follows its rule
above. Reader, runner and fixture changes are outside this exception; uncertain
effects require `full`.

### Mandatory baseline and heavy verification

Both scopes validate submitted priority metadata before the six checks and
heavy admission. On a duplicate, follow the runner guide's
[Duplicate priority recovery](../../tools/review-ready-runner.md#duplicate-priority-recovery)
within the active task before reporting review readiness.

Both forms pin the submitted SHA at invocation and use its disposable committed
source for every check. Waiting never switches to a later HEAD. A later fix
must be committed and receive a fresh invocation; a result identifies only its
submitted revision. After metadata validation, both scopes run the mandatory
repository contract consistency stage, then the six checks in order:

The contract stage uses `tools/repository-contracts.R` to compare workflow
inventory/full executable YAML against `tools/ci-workflow-contracts.json` and
`Config/Needs/review` against an independently maintained package sequence.
The dependency comparison preserves sequence and duplicates, validates
constraint syntax without pinning version values, and shares its base-R
implementation with the CI preflight verifier. Workflow comparison shares the
same entry with the CI artifact verifier and uses the already-declared yaml
and jsonlite tools; no new R prerequisite is added. Missing, malformed or
inconsistent inputs fail without changing them. Invalid DESCRIPTION may fail
the earlier priority preflight, leaving the contract stage `not-run`.
Syntax checking with actionlint and verifier wiring remain in CI. Routine comparison runs no
network access, installations, builds, rendering, package tests or infrastructure
regression suites. A contract expectation is reconciled manually after review;
it is never refreshed automatically. This stage precedes review prerequisites
and the six checks, so a mismatch cannot request shared capacity.

1. a mechanical test-source dependency-declaration scan against `DESCRIPTION`;
2. the registered optional test Suggests presence and version check;
3. roxygen regeneration and committed-source consistency;
4. package spelling;
5. `jarl check .`;
6. package-aware lintr after `pkgload::load_all()`, followed by
   `tools/check-nolint.R`, which reports each linter a `nolint` marker names
   where removing that name surfaces no lint.

Documentation consistency runs `roxygen2::roxygenise()` in the pinned disposable
copy and compares all filenames and file contents against its pre-generation
copy. Generation failure, stale/missing/extra output, NAMESPACE changes and any
other source mutation (including DESCRIPTION) stop before later checks or heavy
admission. Differences are reported; regeneration never repairs the submitting
worktree. Commit corrections before a fresh invocation. This check does not
replace Rd validation, example execution or CI's documentation/README checks.

A failed baseline ends that invocation before admission waiting or package
build/check. Correct and commit the fix explicitly before invoking again.
`source` ends after this baseline and reports its SHA, omission and supplied
reason. It establishes repository consistency and the six checks for that SHA,
never a full package-check pass.

After the baseline succeeds, `full` prepares signed DuckDB JSON support before
admission; the runner guide's *Setup and invocation* owns cache preparation and
its failure boundary. Test cases do not acquire extensions. After preparation,
`full` atomically registers in acceptance order
across this user's marginplyr clones and worktrees on the Mac. Only the oldest
live waiter may acquire the stable shared heavy lock; admission starts
automatically. The [runner guide](../../tools/review-ready-runner.md) owns
sequencing, ownership checks and state failures. Under that slot it
builds a tarball and runs `R CMD check --as-cran`, including examples, vignette
rebuilding, the complete test suite and snapshots once. It sets
`TESTTHAT_PARALLEL=true`, `TESTTHAT_CPUS=8`, `NOT_CRAN=true` and required-Suggests
enforcement without coverage measurement. The existing local/offline check
environment uses empty local CRAN/Bioconductor indexes, disables remote incoming
and external-clock checks, and retains local future-file-timestamp checking.
`DESCRIPTION`'s testthat start-first order prioritizes measured slow files;
new files must be registered before submission. There is no admission acknowledgment or AI stop/resume
coordination.

After a successful full result, complete the runner guide's
[timing-proposal disposition](../../tools/review-ready-runner.md#priority-proposals-and-explicit-adoption)
before review or reporting completion. Inspect the measured durations,
current order and modeled scheduling gains, apply an eligible change
in this task, and verify the adopted SHA. An otherwise finished implementation
is still eligible for that follow-up commit. The guide defines stale-evidence
handling and where adoption stops after validation.

The shared slot covers this heavy check, not every R process. Additional
focused executions follow the recipe below. Routine Review-ready does not run
infrastructure regression suites or regenerate the real README/site. Retained
runner and progress suites run in CI on every PR; change-specific development
verification remains appropriate when those tools change.

### Observing one invocation

During the source-tarball check, the monitor forwards testthat's native
`Starting N test processes.` message from its check transcript. This is the
count testthat selected, including its limit by the number of test files,
rather than a repeated configuration value. It also forwards native worker
startup, unexpected-exit, and teardown diagnostics with their cause and
backtrace from that transcript. Reading continues after the reporter finishes,
and does not wait for reporter events to begin, so worker lifecycle failures
remain visible in either phase. These observations do not replace the terminal
check result. English progress lines report elapsed test time, completed files out of the
discovered total, their percentage, and the last completed file. The percentage counts files, not runtime or passing tests;
it does not estimate remaining time. A five-second heartbeat continues while
a long file runs. The ordinary testthat check summary and the check process's
terminal result remain the verdict.

The local check supplies an archived reporter through
`MARGINPLYR_REVIEW_PROGRESS_REPORTER` and a run-local event path through
`MARGINPLYR_REVIEW_PROGRESS`. Without these, `tests/testthat.R` uses testthat's
ordinary check reporter, including in CI. Only file completion adds an event;
the check keeps testthat's buffered parallel reporting. `R6` belongs to
`Config/Needs/review` because this local reporter needs it; package runtime and
ordinary package tests do not call it directly.
`Rscript tools/test-review-ready-progress.R` exercises the reporter and process
boundary on passing and failing disposable packages.

The Review-ready check can start child processes while it performs those steps.
They belong to the one check; they are not the shell execution an agent starts
to run it. A subagent is separate again: its work and any shell execution it
starts are not the agent-launched Review-ready invocation or evidence for it.

For one clean commit, start one Review-ready invocation and retain its
execution identity until it returns a terminal completion result. Only that
invocation's terminal exit or timeout outcome is evidence for its chosen
scope. Do not infer success or failure from partial output, elapsed time,
process absence, or a separate `ps` invocation. If the execution identity or
its result is lost, the evidence is unavailable: report that before any
replacement run, and do not silently rerun the check.

The following are mappings for the current shell interfaces, not a second
definition of the evidence rule:

- **Claude Code:** start the command once with `Bash(run_in_background: true)`
  and retain that execution until its terminal result, including the exit
  status. Observe that same execution through the interface available to the
  session; a queued AI-resumption message is not part of this workflow.
- **Codex:** retain the complete `exec_command` result. When it contains a live
  `session_id`, continue that same terminal session with `write_stdin` until a
  result includes `exit_code`; do not reduce an in-progress result to `.output`
  alone. An outer wrapper preserves the nested result or keeps waiting on the
  same execution instead of completing and discarding its handle. When using
  nested shell tools, follow [the adapter recipe](codex-terminal-wait.md) for
  paired wait intervals, cancellation and progress communication.

### Bounded work while waiting or checking

The submitting agent continues a hypothesis/investigation/evidence loop across
both admission waiting and execution of the admitted check. Keep the original
execution handle across both phases.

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
agent owns the loop; it is separate from `mattpocock-skills:code-review`, which
follows a successful Review-ready check. Exploration is not another gate.

Observe the original invocation at natural work boundaries through
*Observing one invocation*. Admission is automatic: continue the bounded work
without an agent-ready handshake or delaying the check. Immediate interruption
of reasoning is not assumed. When a transition is observed:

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
- **Pass:** resolve concrete open concerns, then proceed to formal review.
  Unfinished broad exploration or unrelated issue preparation does not delay
  review once concrete submission concerns are resolved. Failure and NOTE
  handling remain as defined below.

Reports focus on useful findings and unresolved concerns with concise evidence.

#### Separate defects

For a confirmed defect outside the required submission fix, collect:

- the violated contract and its source;
- a minimal reproduction, expected behavior, observed result, and impact;
- the exact tested SHA, environment, and any relevant-test skips or limitations;
- current-main status, checked at an explicitly recorded SHA using a separate
  disposable copy when reproduction is needed; and
- a duplicate search across open and closed issues and relevant pull requests,
  with the queries and matching links recorded.

Follow [the issue tracker guide](issue-tracker.md) and publish an English GitHub
issue when the defect remains valid on current main and is nonduplicate. Link an
existing report for a duplicate; record a main-fixed defect without opening a
new one. Keep unconfirmed hypotheses, unavailable main/duplicate checks, and
failed publications as pending notes with the evidence and next action outside
the submitting worktree. Keep repairs as separate tasks. If the original check
finishes during this preparation, checkpoint it and prioritize that outcome;
resume publication separately without holding up formal review.

#### Focused-test recipe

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

### Recording the outcome

Correct spelling errors; add intentional words to `inst/WORDLIST`.
ERROR, WARNING, nonzero process exit and timeout fail the invocation. Every
NOTE is printed; a NOTE outside the shared CRAN policy needs a written
disposition before review readiness. A failed check ends once. Make and commit
any fix before starting another invocation.

The invocation's terminal result is in `record.md` in its artifact directory:
the lines of [`pr.md`](pr.md#illustrative-verification-comment) the runner
owns are filled in, and the comparison basis, consumer/effect assessment,
execution handle and NOTE dispositions are that template's placeholders for
the agent. Start the pull request's verification comment from it.

Record the submitted SHA, cumulative baseline SHA and basis, consumer/effect
assessment, change-specific checks/results, chosen scope and reason, repository
contract consistency and all six check outcomes,
heavy-check execution or omission, terminal outcome, artifact directory and
NOTE dispositions in the pull request. A full result includes the source-tarball
check's errors, warnings and notes and the timing-proposal disposition required
by the runner guide. A source result explicitly says
`package build/check, complete suite and snapshots omitted`.

All runner-owned logs, results, source copies, archives, tarballs, check/install
work and supported child temporary/cache files stay together under
`.review-ready/runs/<run-id>/` in the submitting worktree. The runner guide's
[single seven-day policy](../../tools/review-ready-runner.md#artifacts-and-retention)
applies to success, failure and cancellation alike. Native OS crash reports
remain OS-owned and are outside runner cleanup.

## Roles outside the boundary

Focused tests are development feedback and never supply the Review-ready
outcome. CI owns coverage under [ADR 0030](../adr/0030-require-complete-test-line-coverage.md),
with no exclusions or rounded pass threshold. The release matrix owns
minimal-dependency, suite-coverage, library-isolation, optional-backend,
other-R-version and other-OS verification. The CRAN release playbook owns
exact-candidate preflight, remote checks and external-clock evidence.

The local command uses the developer's provisioned library. Dependency changes
still follow *Dependency metadata* in `AGENTS.md`; unused-Suggests review is
part of release preparation rather than every routine invocation.
