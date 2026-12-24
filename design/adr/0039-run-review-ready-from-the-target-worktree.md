---
status: accepted
---

# Run Review-ready from the target worktree

For [#1114](https://github.com/sayuks/marginplyr/issues/1114), retain the
repository-owned R entry and adopt the maintainer's 2026-11-02 simplification.
The [specification](../specs/review-ready-repository-runner.md) records the
accepted requirements; [local checks](../agents/local-checks.md) and the
[runner guide](../../tools/review-ready-runner.md) own operation.

## Decision

Invoke `Rscript tools/review-ready.R --scope source|full --reason TEXT` from the
target root. Git supplies that worktree's implementation. Both forms run the
same repository contract consistency stage and six checks against a pinned
committed source copy before requesting any heavy capacity.
The AI decides whether package build/check is required and
records its reason. A source-only result explicitly records the heavy omission.

The supported operational target is the maintainer's Mac, where one user's
clones and worktrees share local capacity. Run the retained process/progress
CI contracts on macOS for that target. The package OS checks and release matrix
continue to establish package portability independently of the local runner.

After successful baseline checks, `full` registers in acceptance order under
[ADR 0040](0040-learn-local-test-order-and-admit-heavy-checks-fifo.md). Only the
oldest live waiter may acquire the stable OS-backed advisory heavy lock across
this user's clones/worktrees on the Mac, then start automatically. Its package
check runs the complete suite and snapshots once with ten testthat workers.
Preserve ordinary process/progress reporting, the same execution handle, and
bounded same-agent investigation. Focused tests retain their separate
per-worktree allowance with parallelism disabled.

Under #2163, `full` overlaps independent work. It builds the
source tarball beside the baseline checks, because a build needs no heavy
capacity, and discards it where a baseline check fails. Under the slot one
`R CMD check --as-cran` runs as two parts at the same time, the tests and
everything else, and their findings are joined into one result. Each part omits
only what the other runs, so the check is the one a single process would make.
The package-aware lint step shares its files among eight processes.

On 2026-11-04, the maintainer selected one slot with eight workers for earlier
results and lower mean turnaround than two concurrent four-worker checks; the
[measurement](../../investigation/review-ready-worker-scaling-2026-11-04.md)
records the comparison. #2163 raised the count to ten, which leaves no core of
that Mac free, because eight missed its goal of half the earlier time. Timing
eligibility and priority models use ten workers; evidence from another count
cannot authorize a priority update.
Package CI retains its independently configured worker counts.

Use focused existing process and locking libraries with base R rather than a
coordination service. Ordinary cancellation collects owned child work before
releasing capacity. Abrupt termination uses library cleanup and accepts that
a subsequent check may begin before every descendant stops. The runner has
no strict crash-recovery platform or automatic native-crash retry.

Group runner-owned artifacts under `.review-ready/runs/<run-id>/` in the
submitting worktree, outside Git administration and excluded from Git/source
builds. Apply one seven-day eligibility deadline from recorded UTC start to all
artifacts and outcomes. A later invocation cleans only inactive, safely owned
expired runs in that worktree. Keep stable lock targets and unrelated user data.

Routine invocation excludes infrastructure self-tests and real README/site
regeneration. Retained runner/progress regression suites execute in every-PR
CI; relevant command/process fixtures are required when their infrastructure
behavior changes. Under #1373, routine static comparison of independently
maintained repository contracts is mandatory in both scopes before heavy
admission. The shared R entry also serves existing CI verifiers; syntax and
verifier wiring stay in CI. Comparison reads the pinned source only, fails
closed without repairs, and runs no infrastructure suites or package work.
It compares workflow inventory/executable YAML and the independent review-tool
package sequence, preserving its order and duplicates. Dependency constraint
syntax is validated without adding version pins. Its dependency-only CI route
uses base R; workflow parsing reuses the existing yaml/jsonlite prerequisites.

Scope follows actual cumulative package build/check effects. Package-unaffected
CI, tooling and standalone command-fixture changes may use source with relevant
behavior evidence. Executable machinery alone does not require full. Assess
from the latest verifiable successful full-checked ancestor, or the merge-base
with freshly fetched main if none is available; record both SHAs and consumers.
Package effects or uncertainty require full. Source explicitly records its heavy
omissions for its exact SHA and never inherits an earlier SHA's full result.

## Amendment and history

[ADR 0041](0041-check-generated-documentation-before-omitting-heavy-checks.md)
adds roxygen regeneration/committed-source consistency as the sixth mandatory
check and an evidence-backed scope exception for equivalent source edits.
The runner and local checks adopt both together under #1292.

The earlier accepted direction added main-based workload registration,
authenticated stage reuse under [ADR 0038](0038-reuse-unaffected-review-ready-stage-evidence.md),
strict recovery, private renderer capability validation, key rotation and
completion-based history retention. Those requirements are superseded by
[#1114](https://github.com/sayuks/marginplyr/issues/1114); the repository-owned
entry decision remains. The
[earlier ADR](https://github.com/sayuks/marginplyr/blob/1a9dd00a/design/adr/0039-run-review-ready-from-the-target-worktree.md)
preserves the full prior decision. Its earlier R bootstrap merged in
[PR #1117](https://github.com/sayuks/marginplyr/pull/1117) without establishing
local cutover.

## Adoption

Drain old checks before retiring the installed CLI, obsolete owned state and
coordination machinery. Update repository and user-wide instructions together.
Old worktrees and their running sessions are outside migration scope; no fleet
inventory, per-session update or compatibility launcher is required.
The drained Mac cutover completed on 2026-11-02; the installed command and
obsolete checker-owned state and diagnostics were removed, and both user-wide
instruction files were updated. The
[retirement guide](../../tools/review-ready-admission.md) records the operation;
[PR #1124](https://github.com/sayuks/marginplyr/pull/1124) records per-revision
`source` and `full` results. This ADR's accepted status and the cutover alone
do not establish a package-check result.

FIFO adoption under #1157 completed on the maintainer Mac on 2026-11-03
for `604f1aebfeb954234e8c672d773c5906670621ec`. The
[evidence record](../../investigation/review-ready-fifo-adoption-2026-11-03.md)
records the pre-adoption drain observation, process fixtures, real full
terminal result and abrupt-termination observations. The ownership and crash
limits above remain; older nonparticipating runners retain exclusion without
the FIFO guarantee, and no old-worktree migration is required.
