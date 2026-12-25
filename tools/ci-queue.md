# Routine CI lifetime

The policy is [CI queue efficiency](../design/specs/ci-queue-efficiency.md).
Automatic concurrency groups use workflow/ref identities. Manual dispatches
use a separate per-run namespace. `R-CMD-check.yaml`'s weekly scheduled run
uses a `scheduled-<ref>` namespace, so it and a push to main do not cancel each
other; its trigger's comment says what the run is for. `upstream-verbs.yaml`,
which runs the upstream-verb ledger against development heads weekly, is
scheduled or manual only and uses the one fixed `upstream-verbs` group for both,
never cancelling, so that two runs cannot file the same issue at once; its
header says what it is for. The Pages deployment
job retains its `pages` serialization group; altdoc cancellation remains scoped
to the build job.

Dispatch-enabled workflows use a new `auto-<ref>` namespace so new automatic
runs cannot cancel pre-change manual runs sharing the former workflow/ref
group. Pre-change automatic runs in those old groups finish naturally or are
retired by the close handler; no backlog cancellation is performed at rollout.
Workflows without manual dispatch retain their former automatic groups.

## Tiers and path filter

`R-CMD-check.yaml` and `release-matrix.yaml` divide their jobs into two tiers.
The pull-request tier runs whenever its workflow does. The full tier runs for
every event of its workflow except a pull request without the `full-ci` label.
`release-matrix.yaml`'s `checktor` is in neither: it runs on a manual run
alone.

| Workflow | Pull-request tier | Full tier |
|---|---|---|
| `R-CMD-check.yaml` | `R-CMD-check` (Ubuntu release with the complete suite, Windows release with the CRAN tier), `duckdb-floor` | `R-CMD-check-full` (macOS, Windows, R-devel and oldrel with the complete suite) |
| `release-matrix.yaml` | `build`, `depends-only`, `tarball` | `backend-matrix`, `structure`, `structure-verdict`, `backend` |

`test-coverage.yaml` and every other routine workflow have one tier. What a
pull request therefore leaves to main is a failure specific to a platform, an
R version other than release and devel, a library holding one optional backend,
or R-devel with Suggested packages installed, and the structural
verdict that every test executes with at most one backend; `Rscript
.github/scripts/verify-suite-coverage.R` gives that verdict locally. Apply
`full-ci` to a pull request that changes what only the full tier reads: a
full-tier job's own steps, an entry of `optional_suggest_spec()`, or code that
branches on the platform or the R version.

A job's condition reads the labels in the event that started its run. A label
added afterwards takes effect at the next push, and re-running a run repeats
its original event. `labeled` is not a trigger: every label would then start a
run that cancels the one in progress.

Those two workflows, `test-coverage.yaml`, `mssql-portable.yaml` and
`postgres-transactions.yaml` skip a pull request whose changed files all match
their shared `paths-ignore` list. A path is on that list only
when none of them reads it: `.Rbuildignore` keeps it out of the tarball, and no workflow
step, script under `.github/scripts/`, or test reads it from the working
tree. The list covers repository documentation and agent directories,
Review-ready/priority/contract tooling, CI artifact/queue/fixture tooling,
lint/outbound-text/hunt/upstream-verb/interruption/CRAN-release/site tooling,
and non-package site or configuration files (`altdoc/**`, `.lintr.R`,
`jarl.toml`, `cran-comments.md`, `data-raw/**`); unfiltered workflows
(`lint.yaml`, `altdoc.yaml`) and `review-ready-runner.yaml` verify those
paths where applicable. `tools/` as a whole is not ignored because the heavy
workflows read `tools/coverage-*`, `tools/test-coverage-shards.R`,
`tools/required-test-suggests.R`, `tools/duckdb-json.R`,
`tools/setup-duckdb-json.R`, `tools/test-duckdb-*`,
`tools/test-local-duckdb-json.R`, `tools/mssql-portable-summary.R` and
`tools/postgres-*.R` (alongside `codecov.yml` at the root).
`.github/workflows/**` and `.github/scripts/**` stay outside `paths-ignore`
because `release-matrix.yaml` runs `check-tarball.R`, which sources
`.github/scripts/verify-verifier-invocation.R` over both trees, and workflow
edits must trigger the workflows they change. `tools/test-ci-queue.R` enforces
that the shared list uses no `!` negations and matches none of these
heavy-workflow inputs.
`review-ready-runner.yaml` uses a positive `paths:` filter on pull requests
instead, running its macOS Review-ready process suites only when a pull
request touches a path those suites read (`tools/**`, `.github/workflows/**`,
`.github/scripts/cran-note-policy.R`, `inst/suggests/guard.R`,
`tests/testthat.R`, `tests/testthat/helper-review-timing.R`,
`design/agents/pr.md`, `DESCRIPTION`), and not for one whose only such paths
are under `tools/hunt/`; it is dispatch-enabled and uses the
`auto-<ref>` / `manual-<run_id>` concurrency namespace.
GitHub evaluates both path filters over the pull request's whole diff from its
merge-base, so one matching change anywhere in the branch runs the workflow.
A push to main is not filtered.

Nothing gates a merge on the full tier, so its failure on main is read by
whoever integrates next:
[*Check the current base*](../design/agents/integration.md#check-the-current-base)
has the command.

## Close-event eligibility

`retire-pr-ci.yaml` runs only default-branch control code, without checkout,
artifacts, caches, package installation or PR-controlled script interpolation.
It needs `actions: write` and `pull-requests: read`; routine test workflows
retain their read-only permissions. `actions/github-script` supplies the
authenticated API client without provisioning R and JSON dependencies in the
privileged handler. Its external API/time fixtures execute that JavaScript
with Node; R owns the fixture command and workflow assertions.

GitHub's [target-event policy][target-policy] can block this event. Read the
repository's applicable policies, including parents, before activation:

```sh
gh api 'repos/sayuks/marginplyr/actions/policies?has_parents=true'
```

When no applicable custom policy already permits this handler, create the
path-scoped policy from `tools/ci-close-event-policy.json`:

```sh
gh api --method POST repos/sayuks/marginplyr/actions/policies \
  --input tools/ci-close-event-policy.json
```

Do not widen a repository-wide event allowlist. Existing applicable policies
layer with the new policy and must also permit the handler. The workflow
becomes operational after it reaches the default branch; fixtures establish
its behavior before that point without cancelling live runs.

## API selection and limits

Only known routine workflows with `event: pull_request`, an active status, the
event's head repository/ref tuple, and creation no later than the close are
candidates. A unique run `pull_requests` association identifies the target PR.
When that array is empty, an all-state [PR lookup][pulls] must identify exactly
one PR with the same head repository/ref, and the run SHA must occur in the
target's API commit history. Ambiguous or missing
associations are reported as failures without cancelling those runs. This also
supports historical runs and fork runs without introducing PR artifacts or
trusting their run names. It does not promise identification when the API has
lost historical commits, a head repository is deleted, or one head branch has
been used for multiple PRs.

Each of five active statuses has at most three pages of 100 runs, filtered by
the head branch as a search optimization. More than 50 candidates fails without
cancellation. Requests have a ten-second timeout and no configured retries.
The fallback PR lookup reads at most 100 PRs and rejects a full page; commit
membership reads at most three pages of 100 commits and never infers membership
from an incomplete or missing result.
Before each cancellation, the live PR must still be closed at the event's
`closed_at`; a reopening or later close invalidates this event. The run's live
eligibility and attempt are rechecked too. A reopening immediately after the
last API read remains an ordinary event race, not an atomic guarantee.

Cancellation requests are observed together for at most twelve polls, five
seconds apart, inside a ten-minute job deadline. Natural completion is accepted;
an API rejection, changed attempt or unobserved completion fails visibly.
There is no force cancellation, periodic recovery or manual backlog cleanup.

Run `Rscript tools/test-ci-queue.R` for workflow lifetime, failure-continuation
and API behavior fixtures. `tools/verify-ci-artifacts.R` and
`tools/test-ci-artifacts.R` retain independent executable-contract checks.

[target-policy]: https://docs.github.com/en/actions/reference/security/securely-using-pull_request_target
[pulls]: https://docs.github.com/en/rest/pulls/pulls
