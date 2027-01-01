# CRAN release playbook

This is the durable release authority for marginplyr. A local Codex agent
normally operates the commands, interprets their evidence, and updates one
English GitHub issue per release. A human can follow the same procedure without
Codex. The process prepares one candidate commit and one retained source
tarball, proves them, leaves confirming a CRAN submission to the maintainer, and
follows the published release for 72 hours.

The release is not resumable state hidden in a script. The repository, the
external preflight bundle, and the release issue are the records. After an
interruption, read them, verify the candidate identity again, and continue at
the first unchecked stage whose evidence still belongs to that candidate.

## Work and approval at a glance

| Kind | Meaning | Examples |
|---|---|---|
| Automatic | A command computes or checks deterministic local state. It may run without approval when read-only. | helper preview, release-readiness audit, publication lookup |
| Agent-operated | Codex runs a documented command, reads its result, and summarizes it. A human can run the same command instead. | CI inspection, semantic review, R-hub inspection, stage 4 release-dependency update |
| Agent-prepared | Codex makes a bounded remediation PR from one audit; a human reviews and approves its result before it becomes a candidate. | spelling/source corrections, checktor remediations, generated-file repairs |
| Approval-gated | Codex stops immediately before an external release action or a change to the approved candidate, and states the exact target and action. | merge, workflow dispatch, issue update, win-builder send, tag/Release, CRAN upload |
| Human-only | Codex may prepare evidence but cannot perform the action. | CRAN policy agreement and submission confirmation, rejection/follow-up email |

The helper previews tracked edits by default. `--apply` is an explicit local
mechanism, not approval: an agent must still obtain human approval immediately
before using it. The same applies to direct `git`, `gh`, R-hub, and web actions.
There is no global `--yes` setting or approval database.

## Roles and durable artifacts

- [`tools/cran-release.R`](cran-release.R) makes only deterministic preparation
  and post-publication edits and performs a read-only CRAN publication lookup.
  It is stateless and requires a clean worktree.
- [`tools/cran-preflight.R`](cran-preflight.R) remains the directly invoked,
  non-mutating release-readiness audit. It neither calls the release helper nor
  performs an external release action.
- [`tools/submit-win-builder.R`](submit-win-builder.R) and
  [`tools/submit-cran.R`](submit-cran.R) send one retained tarball to Win-Builder
  R-devel and to CRAN, and only with `--send`. Stages 9 and 11 own their use.
- One release issue is the current checklist and evidence ledger. It records
  durable summaries and URLs, never credentials, authentication material, raw
  local logs, or an unexpired private win-builder result URL.
- A formal preflight bundle is private, repository-external release evidence:
  the audited tarball, raw logs, and machine-readable results for one candidate.
  Its public record is a sanitized issue comment, never its local path or raw
  contents. Once a passing bundle's SHA is approved and frozen, its tarball is
  the canonical candidate artifact. Retention and cleanup are stage-4 duties.

Every approval request must name the operation, exact branch/SHA/file or remote
target, and expected effect. Approval for one checkpoint does not authorize a
later one.

## Initial release and update release

Both use the same stages below. `Config/marginplyr/cran-status` selects the
genuinely different work:

| Concern | Initial release (`unpublished`) | Update (`published`) |
|---|---|---|
| Preparation version | Already at the first release version | Advance the `.9000` development version to the chosen release version |
| CRAN comments | Explain `New submission` | Give the update rationale and all current NOTE dispositions |
| External evidence | No existing CRAN results or reverse dependencies | Inspect current CRAN flavors; run reverse-dependency checks when applicable and record downstream communication |
| Comparison with the last release | Nothing to compare | Compare every probe with it at stage 1 |
| Publication-only edit | Change status to `published`; add CRAN install text and badge | Preserve the already-published status and CRAN text |

The publication-only initial edits never run merely because CRAN accepted an
upload. They run only after the public CRAN source index contains the expected
version.

The stages below write each release's own values as placeholders: `<version>`
is the version this release publishes, `<dev-version>` is the development
version that follows it (`<version>.9000`), `<last-tag>` is the tag of the last
CRAN release, and `<issue-number>` is the release issue's number from stage 2.
Substitute them before running a command.

## Helper interface

All mutating operations preview first:

```sh
Rscript tools/cran-release.R prepare --version <version>
Rscript tools/cran-release.R prepare --version <version> --apply

Rscript tools/cran-release.R verify-publication --version <version>

Rscript tools/cran-release.R post-release --version <version>
Rscript tools/cran-release.R post-release --version <version> --apply
```

`prepare` changes only deterministic version and NEWS headings. The maintainer
still writes release notes, metadata, and `cran-comments.md`. `post-release`
first verifies CRAN publication, then conditionally adds the initial-only CRAN
README text, sets the development version, adds its NEWS heading, and regenerates
`README.md` with the current Quarto and its bundled Pandoc. It installs the
edited tree into a disposable library for rendering, so the README cannot load
an older installed marginplyr.

If a helper refuses dirty or unexpected state, inspect `git status --short` and
the named file. Do not bypass the refusal. If `--apply` is interrupted or a
generation command fails, inspect `git diff`; either fix the named prerequisite
and rerun after committing the intended partial edit, or restore only the
helper-owned files from the disposable release branch and retry. Never reset an
unrelated working tree.

## Complete sequence

### 1. Inspect prerequisites and state

Purpose: establish whether this is an initial or update release and whether the
local and hosted tools can produce valid evidence.

Prerequisites: repository root, clean default branch, `gh` authenticated,
current release/R-patched R, current stable Quarto, TeX, all `Suggests`, and
`Config/Needs/preflight` plus `Config/Needs/release` installed. The release
helper checks the latter set before it performs an operation. Show the branch
and remote update to be integrated and obtain approval before synchronizing
with `git pull --ff-only`.

Agent-operated, read-only commands:

```sh
git status --short
git branch --show-current
sed -n '1,80p' DESCRIPTION
sed -n '1,80p' NEWS.md
sed -n '1,160p' cran-comments.md
gh auth status
gh run list --limit 20
Rscript .github/scripts/verify-context-budget.R
```

For an update, also open the package's current CRAN check page and inspect every
flavor before choosing the version. Determine whether reverse dependencies now
exist and record the required check/communication plan.

For an update, then compare the default branch with the last release's tag:

```sh
comparison=$(mktemp -d)
Rscript tools/hunt/regression-sweep.R run <last-tag> tools/hunt "$comparison/release"
Rscript tools/hunt/regression-sweep.R run "$(git rev-parse HEAD)" tools/hunt "$comparison/head"
Rscript tools/hunt/regression-sweep.R compare "$comparison/release" "$comparison/head" \
  > "$comparison/misses"
gh issue list --state open --label bug --limit 200
gh issue list --state closed --label known-silent --limit 200
```

Group the misses by the kind of call and what changed for it. Calls of different
kinds that fail with one message, or that `compare` lists as `values differ`,
are different groups. Decide every group by
[*Which defects are fixed*](../design/agents/triage.md#which-defects-are-fixed),
which has no rule of its own for a regression. First set aside a change that an
issue, a pull request or an ADR decided when it was made: it is not a defect, and
`NEWS.md` names it where it reaches a documented call. A rare form that fails, or
whose message or output is wrong, needs no issue unless it is of an always-fixed
kind. Run one call of each group left in both builds and natively first. The
two issue lists show the open defects and the ones closed as `known-silent`.

Success evidence: clean status, current default branch, valid publication state,
version and NEWS that agree, authenticated GitHub access, and a written list of
missing prerequisites or none; for an update, also the groups of misses, each
with what was decided for it and why. Block on
unexplained dirty state, an invalid publication field, an unresolved current
CRAN ERROR/WARNING/NOTE, an unrepaired defect among the misses in a documented
call or of an always-fixed kind, or a missing required tool. Recovery:
install/fix prerequisites or move work into a clean disposable worktree; rerun
the inspection, and after such a defect is repaired, the comparison. A human fallback
is to run and read the same commands and CRAN page.

### 2. Create the release checklist issue

Purpose: create the one-run checklist and evidence ledger. Posit's
`create-release-checklist` and `usethis::use_release_issue()` are checklist
inputs, not workflow engines or runtime dependencies.

Approval-gated external action: after showing the proposed English title and
body, create it with:

```sh
release_issue_body=$(mktemp)
# Copy the ledger template below into "$release_issue_body" and adapt it.
gh issue create \
  --title "Release marginplyr <version> to CRAN" \
  --body-file "$release_issue_body"
```

Use the template under [Release issue ledger](#release-issue-ledger). Success
evidence is the issue URL and an unchecked “Next human action” naming stage 3.
Block if an open issue already owns the same version, the version is unsettled,
or approval is absent. Recovery: edit the existing issue after approval rather
than creating a duplicate. Human fallback: create the issue in GitHub's UI with
the same title and template.

For every later ledger change, first read the current body, edit a temporary
copy, show the exact proposed diff, and obtain approval before the external
update:

```sh
release_issue_body=$(mktemp)
gh issue view <issue-number> --json body --jq .body > "$release_issue_body"
# Edit the temporary copy, then show its diff against the fetched body.
gh issue edit <issue-number> --body-file "$release_issue_body"
```

The human fallback is the issue's Edit action in GitHub's UI after reviewing
the same proposed checkbox/evidence change.

### 3. Prepare the release candidate

Purpose: make version, NEWS, `cran-comments.md`, metadata, and generated files
reviewable without disturbing the maintainer's normal checkout. A tracked diff
goes through a pull request. A preparation that remains identical to the clean
default branch after the same review follows the zero-diff path below.

Prerequisites: stages 1–2 complete and a chosen version. Create a disposable
detached worktree after approval; a release branch is created later only when
the review produces a tracked diff:

```sh
git fetch origin
git worktree add --detach ../marginplyr-release-<version> origin/main
cd ../marginplyr-release-<version>
Rscript tools/cran-release.R prepare --version <version>
```

#### Dependency-metadata advisory audit

Before making a tracked dependency-metadata edit, run
`attachment::att_amend_desc()` only on a disposable copy of the exact clean
preparation worktree. It is an advisory scan, not a metadata editor: never run
it in the release worktree and never copy its mutated `DESCRIPTION` back. The
preparation commit SHA is the clean worktree's `HEAD`; record it before making
the copy. A later change that can affect dependency usage requires a new audit
from its own clean preparation commit.

Choose a durable absolute directory outside the repository for the copy and its
evidence; retain it through the release. The issue ledger records a non-secret
summary rather than its local location or raw logs. A release agent records the
preparation commit SHA, `attachment` version, the exact invocation, console output
(including its exit status), and resulting DESCRIPTION diff. For example:

```sh
set -e
preparation_sha=$(git rev-parse HEAD)
test -z "$(git status --short)" || {
  echo "The preparation worktree must be clean." >&2
  exit 1
}
audit_root=/absolute/external/path/marginplyr-<version>-dependency-audit
test ! -e "$audit_root"
mkdir "$audit_root"
printf '%s\n' "$preparation_sha" > "$audit_root/preparation-sha.txt"
printf '%s\n' \
  "Rscript -e 'packageVersion(\"attachment\"); attachment::att_amend_desc(document = FALSE, must.exist = FALSE, check_if_suggests_is_installed = FALSE, use.config = FALSE)'" \
  > "$audit_root/attachment-invocation.txt"
git clone --no-hardlinks . "$audit_root/source"
(
  cd "$audit_root/source"
  test "$(git rev-parse HEAD)" = "$preparation_sha"
  set +e
  Rscript -e 'packageVersion("attachment"); attachment::att_amend_desc(document = FALSE, must.exist = FALSE, check_if_suggests_is_installed = FALSE, use.config = FALSE)' \
    > "$audit_root/attachment-console.txt" 2>&1
  attachment_status=$?
  set -e
  printf 'attachment exit status: %s\n' "$attachment_status" \
    >> "$audit_root/attachment-console.txt"
  git diff -- DESCRIPTION > "$audit_root/attachment-DESCRIPTION.diff"
)
```

Partial scanner output or evaluation errors are not a clean result.
Preserve them in the console output, label the scan `partial/error` in the
evidence, and do not read an empty or partial diff as evidence that a dependency
is unused. Block if the dependency-audit evidence is incomplete, including a
missing preparation identity, tool version, invocation, console output, or
`DESCRIPTION` diff.

The release agent then semantically reviews every proposed addition, removal,
and field move. Inspect direct and bare-name usage across package code, tests,
examples, vignettes, installed files, optional-dependency guards,
`VignetteBuilder`, and repository-only tooling fields such as
`Config/Needs/website`. For each proposal, record one disposition — `remove`,
`keep`, `reclassify`, or `scanner false result` — with repository evidence and
an explanation of whether the dependency is genuinely optional. Dispositions
must be accepted before making any tracked dependency-metadata edit; a proposed
change without acceptance remains unchanged.

Show the preparation preview and dependency-audit dispositions. Resolve every
manual release-content and dependency-metadata decision before deciding whether
the preparation has a diff. When tracked edits are required, obtain approval
for the exact edits, then run:

```sh
Rscript tools/cran-release.R prepare --version <version> --apply
```

Write/review NEWS, `cran-comments.md`, DESCRIPTION metadata, the year in
`inst/CITATION`, examples, and any other necessary release content. Regenerate
after source edits, using the repository authorities:

```sh
Rscript -e 'roxygen2::roxygenise()'
Rscript -e 'devtools::build_readme()'
git diff --check
git diff
```

Record `quarto --version` and `quarto pandoc --version` before the README
command. `devtools::build_readme()` installs the working tree because its chunks
load marginplyr, as `.github/workflows/document.yaml` documents beside
*Regenerate README.md*.

After the review and required regeneration, inspect `git status --short` and
`git diff`. Follow exactly one of these paths:

- **Tracked-diff path.** Show the detached `HEAD` and exact
  `release/<version>` branch to be created, then obtain approval before creating
  it. Obtain separate approvals before commit, push, and PR creation:

```sh
git switch -c release/<version>
git add <reviewed-paths>
git commit -m "Prepare marginplyr <version> for CRAN (#<issue-number>)"
git push -u origin release/<version>
gh pr create --fill
```

- **Zero-diff path.** Use this only when the helper preview is already complete,
  every release-content review and dependency-audit disposition is accepted,
  required generation leaves its outputs equal to their sources, and
  `git status --short` is empty. Show the exact remote to be fetched and the
  reviewed `HEAD`, then obtain approval before fetching again. Require the
  reviewed `HEAD` to remain the current `origin/main`; if it moved, recreate
  the worktree and repeat stage 3 against the new default-branch SHA. Record in
  the release issue that a preparation PR is not required because the reviewed
  preparation has zero diff. Record the helper invocation and no-op result, the
  reviewed release content, generated-file equality, the complete
  dependency-audit evidence and accepted dispositions, and the clean
  default-branch SHA. Show that zero-diff preparation evidence and obtain
  approval to use its SHA at stage 4. Do not create an empty commit, branch, or
  pull request.

Success evidence is either a reviewed PR with green checks and its merge commit
on the default branch, or approved zero-diff preparation evidence naming the
current clean default-branch SHA. Both paths require generated files equal to
their sources and complete, accepted dependency-audit evidence. Block on
unresolved metadata/content, stale or incomplete evidence, unexpected generated
diffs, failing checks, or missing approval. Recovery on the tracked-diff path is
to amend the branch and rerun affected generation/checks. Recovery on the
zero-diff path is to make a required change through the tracked-diff path or to
repeat the review from the current default branch. Human fallback is the same
review and either the same PR or the same recorded zero-diff evidence.

### 4. Run the release-readiness audit

Purpose: find candidate defects before binding the candidate SHA.

After the preparation PR is merged, or after the zero-diff preparation evidence
is approved, show the remote/default-branch target and obtain approval before
the switch/pull. Synchronize the clean default branch, retain its SHA as the
audit SHA, then make a **formal preflight attempt**. An argument-free
`Rscript tools/cran-preflight.R` run writes only a diagnostic cache bundle and
is not part of this ledger.

First derive the public attempt ID and the standard private bundle location.
The candidate SHA is the full 40-character value. Use the path-safe basic UTC
timestamp required by [`tools/cran-preflight.md`](cran-preflight.md):

```sh
git switch main
git pull --ff-only
audit_sha=$(git rev-parse HEAD)
attempt_started_at=$(date -u +%Y%m%dT%H%M%SZ)
attempt_id="preflight-${audit_sha}-${attempt_started_at}"
attempt_root=$(Rscript -e 'cat(tools::R_user_dir("marginplyr", "data"))')
attempt_output="$attempt_root/release-evidence/<version>/$attempt_id"
git status --short
printf '%s\n' "$attempt_id"
printf '%s\n' "$attempt_output"
```

Then, on that synchronized tree, bring the release library up to date. It is a
repository-external library used only for the formal preflight, holding the
newest repository version of every preflight dependency and marginplyr
installed from the candidate, so the audit sees what CRAN and the hosted checks
will install rather than whatever a local library last received. The
operator's everyday library is never changed. DuckDB JSON support is prepared
per duckdb version, so it is prepared again against the release library:

```sh
Rscript tools/update-release-dependencies.R
Rscript tools/update-release-dependencies.R --apply
release_library=$(Rscript tools/update-release-dependencies.R --library)
R_LIBS_USER="$release_library" Rscript tools/setup-duckdb-json.R
```

The first command is a read-only preview. It stops when R is older than the
current R release, which only the operator can install, and otherwise lists
each package the release library lacks or holds at an older version. After
reading that list, the agent may run the remaining commands without a separate
approval; they are the local mutation stage 4 pre-authorizes. When the agent's
permissions cannot write the release library or reach the network, it shows
the user the commands it could not run, and continues once the user reports
their output. A command that ends with an error blocks the attempt.

Show that resolved absolute path and state its retention purpose: it is the
release operator's private raw-evidence bundle for this attempt. Obtain explicit
approval before creating it. An agent cannot select another path. If the
standard data directory is unavailable, show a durable repository-external
override and obtain approval for that exact replacement. Do not add a permanent
agent write grant, and do not make the command interactive.

The standard location and every approved override are `--output` paths. Their
spelling and resolved targets must omit `.Platform$path.sep`; otherwise the
command stops before candidate build or check as invocation unavailable with
exit `2`, without relocating the bundle.

After approval, run the command once and retain its start and finish times in
UTC. `R_LIBS_USER` puts the release library in place of the everyday one for
the preflight and every R process it starts. Let it reach a terminal exit
before preparing any GitHub update:

```sh
R_LIBS_USER="$release_library" Rscript tools/cran-preflight.R --output "$attempt_output"
attempt_exit=$?
attempt_finished_at=$(date -u +%Y-%m-%dT%H:%M:%SZ)
printf '%s\n' "$attempt_exit"
printf '%s\n' "$attempt_finished_at"
```

#### Observing one formal attempt

The preflight can start child processes while it performs its checks. They
belong to the one audit; they are not the shell execution an agent starts to
run it. For one audit SHA, start one formal preflight attempt and retain its
execution identity until it returns a terminal completion result. Only that
attempt's terminal exit or interruption outcome is evidence. Do not infer
completion or interruption from partial output, elapsed time, process absence,
or a separate process check.

If the execution identity or terminal result is lost, the evidence is unavailable.
Report that before any replacement run, and do not silently rerun the preflight.
A bundle on disk does not recover a lost shell result.

The following is the current Codex mapping, not a second definition of the
evidence rule: retain the complete `exec_command` result. When it contains a
live `session_id`, continue that same terminal session with `write_stdin` until
a result includes `exit_code`; do not reduce an in-progress result to `.output`
alone. An outer wrapper preserves the nested result or keeps waiting on the
same execution instead of completing and discarding its handle.

The audit is specified in [`tools/cran-preflight.md`](cran-preflight.md). It
runs package-aware lintr against the loaded unpacked candidate and checks spelling, checktor,
the exact source tarball, candidate-library identity in a fresh base-only
child, and the candidate-tree invariant once each. It neither creates nor
updates a GitHub issue. The private bundle contains the tarball, SHA-256
manifest, raw logs, check directory, machine-readable evidence, and
`candidate-library-identity.dcf`. That record names the expected candidate
directory, the fresh child's `find.package()` and `loadNamespace()` paths, and
their match. A missing or mismatched candidate-library identity is tooling
unavailable with exit `2`, never a candidate finding or a passing check; do not
publish the bundle's local absolute path, raw logs, credentials, or private
URLs.

One terminal attempt produces at most one append-only issue comment. Do not
post start or progress comments. After classifying the exit, show the proposed
sanitized attempt comment and the exact release-issue body diff, then obtain
approval before either external update. The issue body is the sole current
checklist: its candidate, currently valid evidence, latest formal attempt, and
one concrete next human action. Comments are immutable attempt history; never
rewrite an old comment to make it current.

Use this comment template, omitting the artifact fields when no tarball was
produced. It deliberately contains neither a local path nor raw/private
evidence:

```markdown
## Formal preflight attempt

- Attempt: `preflight-<full-candidate-sha>-<UTC timestamp>`
- Candidate SHA: `<40-char-sha>`
- Started: `<UTC timestamp>`
- Finished: `<UTC timestamp>`
- Terminal exit: `<0 / 1 / 2 / 130>` (`<classification>`)
- Tarball: `marginplyr_<version>.tar.gz` / not produced
- SHA-256: `<digest>` / not produced
- Result: <non-secret summary>
- Next action: <one concrete action>
- Superseded by: <attempt-comment link / not applicable>
```

| Exit | Classification and append-only comment | Current issue-body transition |
|---|---|---|
| `0` | `passed`; record the approved passing result and artifact identity. | Mark stage 4 complete, populate Exact local artifact, and advance to candidate freeze. |
| `1` | `candidate-failed`; record the candidate findings and approved remediation direction. | Leave stage 4 incomplete; next action is the remediation PR. |
| `2` | `unavailable`; record the tooling or infrastructure classification and rerun condition. | Leave stage 4 incomplete; next action is repair and rerun. |
| `130` | `interrupted`; record the interruption and required state checks. | Leave stage 4 incomplete; next action is inspect and rerun. |

Every comment contains only the attempt ID and candidate SHA; start and finish
times in UTC; terminal exit and classification; tarball name and SHA-256 when
produced; a non-secret result summary; and one next action. It may link to its
superseding attempt. A candidate finding does not undo a still-valid
preparation or earlier stage. The release agent reads the complete audit output
and groups candidate-remediable, non-behavioral findings from that audit into
one remediation PR. A change to public behavior, dependencies, or release
policy remains a separate PR. After any remediation PR merges, restart this stage:
its final SHA needs the one authoritative clean audit. Repair a tooling
or infrastructure failure and rerun it into a new approved external bundle.

Any tracked candidate change invalidates this preflight and every
candidate-dependent later result. Reset their current-body checkboxes, add a
new comment recording the invalidation, and mark the old attempt
`superseded`; preserve its original comment. The next candidate needs a new
formal attempt even when a prior bundle remains locally intact.

Retain exit `1`, `2`, and `130` bundles, and superseded bundles, until their
cause is dispositioned and a later formal attempt reaches a terminal result.
Retain an approved passing bundle through CRAN submission, publication, and the
complete 72-hour monitoring window. The command never deletes a formal bundle.
After monitoring, verify that the matching tarball and `SHA256SUMS` are
attached to the GitHub Release, show the exact local cleanup targets, and
obtain explicit deletion approval. Record the cleanup in the checklist before
closing the release issue. The GitHub Release tarball and manifest remain
permanent; private local raw logs and check directories do not.

Human fallback: run the same approved command, retain the same private bundle,
then prepare and approve the same sanitized comment and body update.

### 5. Freeze the candidate SHA

Purpose: bind every later artifact and result to the human-approved audit.

Show the remote/default-branch target and the approved audit SHA, then obtain
approval before the switch/pull. Then run:

```sh
git switch main
git pull --ff-only
candidate_sha=$(git rev-parse HEAD)
test "$candidate_sha" = "<approved audit SHA>"
git status --short
printf '%s\n' "$candidate_sha"
```

This is read-only after the pull. Success evidence is the approved 40-character
audit SHA on the clean default branch. On the zero-diff path it must also be
identical to the approved preparation SHA; if the default branch advanced, the
audit evidence is stale and stage 4 repeats at the new SHA. Block if neither the
preparation PR is merged nor the zero-diff preparation evidence is approved, if
any of the three SHAs differ, or if status is dirty. Human fallback is the same
commands or GitHub's commit page.

Any later tracked change to metadata, documentation, examples, dependencies or
guards, executable source, or `cran-comments.md` creates a new candidate and
invalidates the preflight and every later stage as stage 4 specifies. Evidence
remains in the release issue and private repository-external bundle, outside the candidate worktree;
it never creates a candidate itself.

### 6. Require CI for the candidate

Purpose: prove the pushed candidate in each existing CI owner; hosted archives
are bound to the commit but are not assumed byte-identical to the retained
tarball.

Inspect without changing remote state:

```sh
gh run list --commit "$candidate_sha" \
  --json databaseId,name,event,status,conclusion,headSha,url
```

Require routine R CMD check, documentation, lint (including both release
contract verifiers), site, coverage, and the release matrix's release/devel/
oldrel, depends-only, suite-coverage, library-isolation, and live backend jobs.
The `test-coverage` job must show strict 100% test line coverage for the
candidate SHA, and Codecov must show its 100% project report for that same
SHA. A missing or still-processing Codecov report is not release evidence; wait
for it or diagnose
the upload before proceeding. [ADR 0030](../design/adr/0030-require-complete-test-line-coverage.md)
owns the reason coverage is checked here rather than rerun in formal preflight.
If no strict manual release-matrix result exists for this SHA, obtain approval
before dispatch:

```sh
gh workflow run release-matrix.yaml --ref main
gh run list --workflow release-matrix.yaml --limit 5
gh run watch <run-id> --exit-status
```

Verify `headSha` with `gh run view <run-id> --json headSha,conclusion,url`.
Success evidence is every required green URL and the Codecov report at the
candidate SHA. Block on a failure, cancellation, SHA mismatch, missing job, or
missing coverage report. Recovery: rerun a transient
infrastructure failure after approval and record both outcomes; a package change
requires a new PR and restarts at stage 4. Human fallback: dispatch and inspect
the Actions UI.

### 7. Perform the semantic CRAN review

Purpose: review requirements deterministic checks cannot decide. This is a
non-mutating agent review; every finding needs a human disposition.

#### Dependency-audit candidate confirmation

First reopen the Stage 3 dependency-audit evidence and compare every recorded
dependency disposition with the exact candidate. Confirm that every accepted
`remove`, `keep`, `reclassify`, or `scanner false result` is reflected in the
candidate `DESCRIPTION`, or explicitly remains unchanged where no tracked edit
was accepted. Record candidate-file evidence for each row. Block if the
dependency-audit evidence or a Stage 7 disposition is missing; no dependency
metadata may pass this stage by an unrecorded scanner result.

Use the commit-pinned Posit `cran-extrachecks` rubric at
[`b58a92e`](https://github.com/posit-dev/skills/blob/b58a92e7c479b7795f4f003490b046c01e345fce/r-lib/cran-extrachecks/SKILL.md)
as a checklist. CRAN policy and marginplyr repository rules take precedence.
Record that rubric SHA and the candidate SHA. Review:

- DESCRIPTION Title/Description, software/package naming, URLs, acronyms,
  `Authors@R`, copyright holder role, license, and bundled license;
- meaningful runnable exported examples and every `\dontrun{}`/`\donttest{}`;
- references for implemented methods/algorithms and citation form;
- user/global state, filesystem, external-resource, and parallelism risks;
- `cran-comments.md`, optional-backend explanations, and installation text;
- for updates, update rationale, current CRAN results, reverse-dependency
  evidence, and downstream communication.

Each finding cites a candidate file/location and an authority, or says
“heuristic.” Before updating the issue, show the proposed finding table and get
approval. Success evidence is a disposition of `fix`, `accept`, or `not
applicable` for every item. Concrete policy conflicts, missing required content,
and reproducible defects block, a defect of the package only in a documented
call or of an always-fixed kind. Heuristics remain advisory but cannot be left
undispositioned. Recovery: fix through a PR/new candidate or record the approved
reason for acceptance. Human fallback: open the pinned rubric and perform the
same file-by-file review.

Repeat this stage only when a later change touches DESCRIPTION, NAMESPACE, `R/`,
manual sources, examples, vignettes, README, NEWS, licensing, dependencies or
guards, or `cran-comments.md`.

### 8. Dispatch one targeted R-hub v2 check

Purpose: cover one current R-devel Linux environment not duplicated by routine
CI. Prerequisites: stages 4–7 green/dispositioned, pushed candidate SHA, existing
R-hub workflow, authenticated GitHub access, and `rhub::rhub_doctor()` passing.

Resolve by capability each release rather than assuming a stale alias:

```r
platforms <- rhub::rhub_platforms()
platforms[, c("name", "type", "os_type", "os_name", "r_version")]
```

Choose one container whose OS is non-Ubuntu Linux and whose R is R-devel; at the
time this manual was written, `atlas` satisfied that rule. If none exists,
choose the current Ubuntu-clang R-devel container. Do not add no-Suggests,
sanitizer, LTO, valgrind, `rchk`, or all-platform checks without a concrete new
risk. Show the resolved platform and branch, obtain approval, then run:

```r
rhub::rhub_check(platforms = "<resolved-name>", branch = "main")
```

Inspect the resulting Actions run and verify its `headSha` equals the candidate.
Success evidence: SHA, resolved image/platform, date, green result URL. Block on
SHA mismatch, unavailable current target, or check failure. Recovery: choose the
documented fallback or rerun transient infrastructure after approval; a package
fix restarts at stage 4. Human fallback: run the same R calls interactively and
inspect Actions.

### 9. Send the retained tarball to win-builder R-devel

Purpose: test the exact candidate archive on CRAN-like Windows-devel
infrastructure. Prerequisites: stages 4–8 complete and the external bundle still
intact.

Verify identity first:

```sh
shasum -a 256 /absolute/path/marginplyr_<version>.tar.gz
cat /absolute/path/SHA256SUMS
```

Approval-gated external action: send that archive over HTTPS, through the form at
`https://win-builder.r-project.org/upload.aspx`. Do not use FTP, which has
failed for this maintainer, or `devtools::check_win_devel()`, which rebuilds the
package instead of sending the retained archive and sends by FTP by default. Add
release/oldrelease only for a concrete Windows-specific risk or missing CI
coverage.

[`tools/submit-win-builder.R`](submit-win-builder.R) is the agent's route to that
form. Its preview verifies the digest, fetches the form, and sends nothing:

```sh
Rscript tools/submit-win-builder.R \
  --tarball "/absolute/path/marginplyr_<version>.tar.gz" --sha256 <digest>
```

Show its output, which names the destination, path, size, and digest, and obtain
approval. Then run the same command once with `--send`, under a command timeout
above the ten minutes its two requests may take. Retain its printed UTC time,
response, and exit status:

| Exit | Meaning | Next action |
|---|---|---|
| `0` | Win-Builder named this tarball and its exact size. | Wait for the e-mail. |
| `1` | Nothing was sent. | Repair the named cause and rerun the preview. |
| `2`, or killed after printing `Sending:` | An upload was attempted and its acceptance is unknown. | Report it; send again only after a new approval. |

When the preview stops at curl status 60 with `unable to get local issuer
certificate`, as macOS's curl does, add `--ca-bundle` with a current CA bundle to
both commands, such as `cert.pem` in the directory a Homebrew OpenSSL's
`openssl version -d` prints. Never turn certificate verification off.

The tracked agent network allowlist does not name this host, and
[`tools/cran-preflight.md`](cran-preflight.md) owns that list, so do not add it.
Claude Code in auto mode requests `win-builder.r-project.org` for each of the
two commands through the Bash tool's `allowed_domains`. An agent whose sandbox
denies the host, as the tracked Codex allowlist does, gives the maintainer the
preview command and then the approved send command to run, and reads their
output. The result e-mail reaches only the maintainer, so ask for the downloaded
`00check.log` and `00install.out`.

Success evidence: matching digest, environment/date, and a passing emailed
result. Archive the result into the external evidence bundle before it expires;
record a durable summary in the issue, not the unexpired private URL. Block on a
digest mismatch, unexpected archive, send failure, or check finding. Recovery:
never rebuild silently—locate the retained archive or restart at stage 4; retry
transient service failure only after approval. Human fallback is the same web
form in a browser, choosing R-devel and that exact retained tarball, and email
handling.

### 10. Present the final readiness decision

Purpose: make the last pre-submission decision explicit. Codex or the maintainer
summarizes, without mutating state:

- candidate SHA and clean status;
- retained tarball name/path and SHA-256;
- required CI and strict matrix URLs with matching SHA;
- semantic findings and every disposition;
- R-hub platform/SHA/result and win-builder environment/result;
- `cran-comments.md` status and initial/update-specific evidence;
- remaining submission, confirmation, and email steps.

The result is exactly `READY` or `NOT READY`, with blockers listed. Update the
release issue only after approval. Success evidence is `READY` with no open
blocker and “Next human action: approve the CRAN submission.” Recovery: return to the stage named by each blocker. Human fallback: assemble the same
ledger entries manually.

### 11. Submit to CRAN and handle its email

Purpose: submit the proven bytes. The upload and submission are approval-gated.
The policy agreement, the confirmation, and every email are human-only, because
CRAN asks the maintainer for them.

[`tools/submit-cran.R`](submit-cran.R) is the agent's route to the form that
`https://cran.r-project.org/submit.html` embeds. Do not use
`devtools::submit_cran()`, which rebuilds the package instead of submitting the
retained archive. From the candidate worktree, the preview verifies the digest,
fetches the form, and sends nothing. `shasum -a 256 cran-comments.md` gives the
comments' digest:

```sh
Rscript tools/submit-cran.R \
  --tarball "/absolute/path/marginplyr_<version>.tar.gz" --sha256 <digest> \
  --comments cran-comments.md --comments-sha256 <comments-digest>
```

Require stage 10's `READY` for this digest. Show the preview's output and the
comments, and obtain approval that names them, the irreversible submission, and
the maintainer's own agreement to the
[CRAN Repository Policy](https://cran.r-project.org/web/packages/policies.html),
which says that submitting indicates it. Then run the same command once with
`--send`, under a command timeout above the twenty minutes its four requests may
take, in the background where a foreground command cannot wait that long. It uploads, compares CRAN's review page with the tarball's
DESCRIPTION and the comments, and submits only when they agree. Retain its
printed UTC times, review-page address, and exit status:

| Exit | Meaning | Next action |
|---|---|---|
| `0` | CRAN accepted the submission and sent its confirmation email. | The maintainer confirms. |
| `1` | Nothing was sent. | Repair the named cause and rerun the preview. |
| `2`, or killed after printing `Uploading:` | An upload was attempted and the submission is incomplete or its outcome is unknown. | Report it; the maintainer inspects their email and CRAN's incoming queue. Send again only after a new approval. |

The review-page address is private; do not put it in the issue. Certificate and
sandbox-host handling are stage 9's, with the host `xmpalantir.wu.ac.at`.

The maintainer then opens the link CRAN emails, agrees to the CRAN policies
there, and confirms. The submission is complete only after that; the tarball's
appearance under `https://cran.r-project.org/incoming/` shows CRAN holds it. The
maintainer handles rejection and follow-up email.

Record submission time and a non-secret summary in the issue after approval.
Do not paste authentication, private email headers, or private links. An
acceptance email is evidence of acceptance, not publication. Block on any CRAN
question or requested change until the maintainer decides the response.

If rejected or changes are requested, keep the issue open. A textual answer that
does not change the candidate may retain evidence after human review; any
tracked change gets a PR/new candidate and restarts at stage 4. If submission is
withdrawn, record why and the next action. Human fallback: submit that retained
tarball and the comments through the same web form in a browser.

### 12. Verify public CRAN publication

Purpose: prove the expected version appears in authoritative CRAN source package
data before publication-only edits.

Automatic, read-only command:

```sh
Rscript tools/cran-release.R verify-publication --version <version>
```

Success evidence is the exact requested version. A missing package, different
version, malformed index, or unavailable CRAN endpoint blocks. Recovery: wait
and retry the same read-only command; if CRAN rejected/archived it, return to
stage 11. Acceptance email alone never changes the publication field. Human
fallback: check `https://cran.r-project.org/package=marginplyr` and the source
package index, confirming the exact version.

### 13. Tag and publish the GitHub Release

Purpose: bind a public tag and release assets to the frozen candidate. Prepare
release notes from the matching NEWS section and a two-space-separated digest
manifest for the retained tarball:

```sh
release_manifest=$(mktemp)
release_notes=$(mktemp)
shasum -a 256 /absolute/path/marginplyr_<version>.tar.gz > "$release_manifest"
# Copy the reviewed NEWS-derived notes into "$release_notes".
```

Show tag name, candidate SHA, notes, tarball path, and manifest. Obtain approval
before creating/pushing the tag, then verify it:

```sh
git tag -a v<version> "$candidate_sha" -m "marginplyr <version>"
git push origin v<version>
git rev-list -n 1 v<version>
```

Obtain a separate approval before publication:

```sh
gh release create v<version> \
  /absolute/path/marginplyr_<version>.tar.gz \
  "$release_manifest" \
  --verify-tag \
  --title "marginplyr <version>" \
  --notes-file "$release_notes"
```

Success evidence: tag resolves to the candidate SHA; Release is published;
explicit tarball and manifest are attached in addition to GitHub-generated
source archives; manifest digest equals the retained candidate. Block on any
SHA/digest mismatch or unreviewed notes. Recovery: do not move a public tag
silently; stop for human disposition. A draft Release can be corrected before
publication. Human fallback: use GitHub's Releases UI with the same tag target,
notes, and two assets.

### 14. Prepare the one post-publication PR

Purpose: atomically publish the initial CRAN state/documentation when needed,
advance to development, add the development NEWS heading, and regenerate files.

Show the branch/worktree target and obtain approval, then create it from current
main and preview:

```sh
git fetch origin
git worktree add ../marginplyr-post-release-<version> \
  -b post-release/<version> origin/main
cd ../marginplyr-post-release-<version>
Rscript tools/cran-release.R post-release --version <version>
```

The preview repeats publication verification without editing. Show the diff and
obtain approval before:

```sh
Rscript tools/cran-release.R post-release --version <version> --apply
git diff --check
git diff
```

For either kind, verify that version is `<dev-version>` and NEWS begins with
that heading. For the initial release, also verify that status is `published`
and the CRAN badge/link and install call appear once. For an update, status and
CRAN documentation must remain unchanged. Run documentation and relevant tests,
then obtain separate approvals for commit/push and PR creation. Put all of these
changes in one PR:

```sh
Rscript .github/scripts/verify-context-budget.R
Rscript .github/scripts/verify-doc-references.R
Rscript .github/scripts/verify-cran-release.R
jarl check .
Rscript -e 'pkgload::load_all(".", quiet = TRUE); lintr::lint_package()'
Rscript -e 'pkgload::load_all(".", quiet = TRUE); testthat::test_dir("tests/testthat")'
git diff --check

git add DESCRIPTION NEWS.md README.qmd README.md
git commit -m "Start marginplyr <dev-version>"
git push -u origin post-release/<version>
gh pr create --fill
```

Success evidence: green reviewable PR with no duplicated heading, badge, or
installation text. Block on publication mismatch, dirty/unexpected state,
generation failure, or a split/partial change. Recovery: inspect helper output;
fix the disposable branch, or discard only that branch and recreate it. Human
fallback: follow this stage by hand, render with the current stable Quarto, and
create one PR.

### 15. Monitor site deployment and CRAN flavors for 72 hours

Purpose: detect publication regressions before closing the ledger. After the
post-publication PR merges, inspect the site deployment and all CRAN check
flavors periodically for up to 72 hours. Agent-operated read-only examples:

```sh
gh run list --workflow altdoc.yaml --limit 10
gh run view <run-id> --json headSha,conclusion,url
```

Also inspect `https://cran.r-project.org/web/checks/check_results_marginplyr.html`.
Delayed macOS/Windows binaries alone are not a release failure. A new ERROR,
WARNING, or NOTE requires a human disposition before closure. Record observation
times and durable URLs/summaries after approval; never copy transient private
data.

Success evidence: deployed site, no undispositioned CRAN finding, and the full
72-hour window complete. Block while the window is open or any finding lacks a
disposition. Recovery: investigate; fixes use the normal development/release
process rather than rewriting this release. Human fallback: inspect Actions,
the public site, and CRAN's check page on the same schedule. Close the release
issue only when every checkbox is complete. Show the final ledger and obtain
approval before the external close:

```sh
gh issue close <issue-number> \
  --comment "Release monitoring completed; all findings are dispositioned."
```

The human fallback is GitHub's Close issue action with the same final comment.

## Release issue ledger

Adapt this body for the version; keep it readable rather than pasting raw logs:
At the end of a zero-diff stage 3, replace the initial Next human action with
“Run the release-readiness audit for `<sha>`, then review and approve its result
before freezing the Candidate SHA.”

```markdown
## Latest formal preflight

- Status: pending / passed / candidate-failed / unavailable / interrupted / superseded
- Attempt comment: <comment link>
- Candidate SHA: `<40-char-sha>`
- Next action: <one concrete action>

## Next human action

- [ ] Review and approve release preparation edits.

## Candidate

- [ ] Preparation PR: <merged URL / not required (zero diff)>
- [ ] Zero-diff preparation evidence, when applicable: <summary/link>
- [ ] Candidate SHA: `<40-char-sha>`
- [ ] Clean candidate worktree confirmed
- [ ] Submission kind: initial / update
- [ ] `cran-comments.md` reviewed: <summary>

## Dependency-audit evidence

- [ ] Preparation commit SHA: `<40-char-sha>`
- [ ] `attachment` version and invocation: <version/command>
- [ ] Console output and DESCRIPTION diff: <complete / partial-error>
- [ ] Every proposed change has a semantic disposition and maintainer acceptance: <table/link>

## Exact local artifact

- [ ] Release-readiness audit exit 0
- [ ] Formal attempt: <attempt ID / comment link>
- [ ] Audit SHA: `<40-char-sha>`
- [ ] Retained tarball: `marginplyr_<version>.tar.gz`
- [ ] SHA-256: `<digest>`
- [ ] Non-secret preflight summary: <approved summary>
- [ ] Human approval of the audit result: <issue comment / review>

## Candidate-SHA evidence

- [ ] Routine R CMD check: <url>
- [ ] Documentation: <url>
- [ ] Lint and release contracts: <url>
- [ ] Site and coverage: <urls>
- [ ] Strict release matrix and all optional-dependency jobs: <url>

## Semantic and remote review

- [ ] Semantic rubric commit and review: <sha/url>
- [ ] Every finding has a human disposition: <table/link>
- [ ] Every dependency-audit disposition is confirmed against the exact candidate or explicitly unchanged: <table/link>
- [ ] R-hub platform, candidate SHA, date, result: <durable url>
- [ ] win-builder environment, date, digest, archived result summary

## Submission and publication

- [ ] Final decision is READY
- [ ] Retained tarball submitted to CRAN with approval
- [ ] Human confirmed the submission and handled rejection/follow-up email
- [ ] CRAN source index publishes exactly `<version>`

## Public release and follow-up

- [ ] Tag targets candidate SHA
- [ ] GitHub Release notes published
- [ ] Retained tarball and matching SHA-256 manifest attached
- [ ] One post-publication PR merged: <url>
- [ ] Site deployment healthy
- [ ] CRAN flavors monitored for 72 hours
- [ ] Every new ERROR/WARNING/NOTE has a human disposition
- [ ] Local formal-bundle cleanup approved and recorded
```

For an update, add current CRAN result URLs, the comparison with the last
release, reverse-dependency evidence (or a reason it is not applicable),
downstream communication, and update rationale.
For an initial release, add the `New submission` explanation and confirmation
that the unpublished installation policy held until stage 12.

## Pre-policy migration

After this policy is merged, migrate the live 0.1.0 checklist in #554 to the
template above before release work resumes. First read its current body and
prepare a body diff that adds `Latest formal preflight`, changes `Preflight` to
`Release-readiness audit` where needed, adds the formal-attempt field, and
removes any local-location placeholder. Its current state remains pending; do
not infer a valid formal attempt from an earlier run. Show the exact diff and
obtain approval before editing the issue.

Add one sanitized append-only history comment identifying candidate
`dedda5338b482caca8d1e1deab50806ad27daa29` as a pre-policy attempt that used
an agent-selected repository-sibling output path without explicit path
approval. It is unaccepted and must not be promoted or moved into canonical
evidence. Do not put that local path in the comment. Retain its bundle until a
later formal attempt reaches a terminal result, then show its cleanup target
and request deletion approval. Show the proposed comment and obtain approval
before posting it. #554 is the one live checklist and evidence ledger, while
this document remains the reusable operating contract.

## Conversational operation

Examples for local Codex or Codex Remote Control:

```text
Prepare the next CRAN release.
Show the current release status and remaining human actions.
Here is the win-builder result URL: <url>.
I submitted the candidate to CRAN; verify publication and continue.
Prepare the GitHub Release and development-version follow-up.
```

Codex responds by reading this playbook, the release issue, repository state,
and retained evidence; it does not infer completion from a prior conversation.
For a private win-builder URL, it archives the result externally and proposes
only a durable non-secret summary for the issue.

## Interrupted, rejected, and restarted releases

After interruption, run stages 1 and 4 read-only checks, inspect the issue's
next action, and verify every claimed result still names the candidate SHA and
retained tarball digest. An interrupted formal attempt remains an append-only
`interrupted` record; inspect its recorded state and rerun into a new approved
bundle. Continue from the first unchecked valid stage. Never infer state from a
half-run helper or from conversation history.

After CRAN rejection, record the non-secret reason and maintainer decision. A
candidate change goes through a new preparation PR, SHA, preflight bundle, CI,
semantic review where affected, remote checks, and readiness decision. A retry
with unchanged bytes may retain evidence only after the maintainer confirms the
rejection did not invalidate it. Rapid resubmission notes are explained in
`cran-comments.md`; they are never automatically allowlisted.

If publication or a remote service is temporarily unavailable, keep the issue
open and retry the read-only check. Do not interpret absence, timeout, delayed
binaries, or an acceptance email as successful publication.
