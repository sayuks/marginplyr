# Implementing a spec: `mattpocock-skills:implement-spec`

This file holds the brief each of that skill's implementers is pointed at, and
what the coordinator does around it. A brief written afresh for each run is
where #1799's lanes lost both.

A request that names `implement-ready` takes its issue set, models and review
rounds from `.claude/skills/implement-ready/SKILL.md`, which a harness that
does not load that directory's skills reads as a file.

## Open pull requests

Before sorting the tickets or dispatching a lane, list the open pull requests
with `gh pr list --state open --json number,title,body,headRefName` and match
each ticket number of the run against every pull request's title, body and head
branch name, as a whole number and not a prefix of a longer one. The run's own
pull requests are not matches. A pull request opened after triage reaches no
triage brief: on #2045, an external pull request for #2040 opened after
triage.

When a pull request matches, surface it and its ticket to the maintainer
and leave that ticket's lane undispatched until the maintainer decides how to
proceed. The ticket is still sorted with the rest, and the other tickets'
lanes are dispatched, except that a lane following the held ticket is left
undispatched as *Waves* leaves a lane that follows anything not yet on `main`.

## Reference tickets

Before the first dispatch, sort the tickets, and record the sort in each pull
request's body when it opens. A **reference ticket** is one whose Acceptance is agreement with
something else over inputs the ticket does not list — the native adapter,
`main`, plain dplyr, a native per-set composition — or that changes a
mechanism several backends share. Every other ticket is local.

- Reference tickets get their own integration branch and pull request, so the
  local tickets that follow none of them do not wait on their review rounds.
  On #1932, 38 of the 40 Important findings from rounds 10 to 27 were on
  #1930, #1924 and #1925.
- A reference ticket is built against a sweep whose oracle is its reference,
  `tools/hunt/adapter-parity-sweep.R` for the native adapter, and against
  `tools/hunt/regression-sweep.R` from the merge-base with `main`, with a
  probe file covering the ticket such as `tools/hunt/sf-geometry-probes.R`.
  Each runs before the lane's first change and again at the head it reports,
  and the lane commits a sweep or a probe file under `tools/hunt/` first when
  none covers the ticket. Give `regression-sweep.R` each committed build as a
  git revision, and several probe files as one directory that holds them, whose
  probes one set of workers then shares. On #2138 the base was given as a
  library directory and swept again over 16 probe files whose results the cache
  already held.
- Sweep the whole of `tools/hunt/` with `regression-sweep.R` at a reference pull
  request's first head sent to review, and again at the head to be marked ready,
  before its `full`. Apart from these, a review round sweeps the ticket's own
  probe files and every file that has differed from the merge-base in an earlier
  round of the pull request. The record names each whole sweep's SHA and the
  file and probe totals `compare` prints. When the second lists a difference no
  Acceptance item asks for, in a documented call or of an always-fixed
  kind ([*Which defects are fixed*](triage.md#which-defects-are-fixed)), its fix
  gets a review round and the file joins those each round sweeps. A
  difference in any other call no Acceptance item asks for goes through
  [*Separate defects*](local-checks-waiting.md#separate-defects). Without the
  second, the pull request is not marked ready.
- A change that skips a call of a generic to save time takes the short way for
  the classes it names and calls the generic for every other class. Testing
  that a class has no method of its own for a list of generics leaves out the
  generics nobody listed: on #2166, rounds 5, 6 and 7 each found one, and
  round 7's fix named the classes.
- A probe a review round measures a behaviour finding with joins that file in
  the fix. It reaches the fixer as a diff against the probe file at the
  reviewed SHA, its entries written as that file's own blocks write theirs,
  with every binding their evaluation needs, and the fixer applies the diff.
  The diff holds each case the finding's statement rests on, those its report
  lists as wrong and those it lists as controls, and nothing the reviewer
  only explored. Before it reports, the reviewer runs
  `tools/hunt/regression-sweep.R` over its copy of the file, and its report
  gives the diff's path and, for the new probes, the misses and repairs the
  sweep counts from the reviewed SHA to its remedy. The record names the entries as
  the fix commit holds them, not that path. On #2022, rounds 9, 10 and 12
  each raised a probe an earlier round had measured with and its fix had left
  out of the file.
- A probe list in a `tools/hunt/*-probes.R` file is named by its variable and
  carries no header describing its shapes: nothing requires one, and a header
  is a claim about every shape in the list, which the next shape added can
  make false (#2032, rounds 6 to 9). That holds whether the list is a
  `<name> <- list(` literal or a run of top-level element assignments,
  `<list>$<name> <-` or `<list>[[<name>]] <-`, so a comment heading such a run
  is the same header. A probe file may carry the file's own
  header at its top, saying what it probes, the issue it was written for and
  any mechanism the whole file relies on, such as a substitution or which list
  another is read against; a header above a helper function, as *Code
  comments* in `AGENTS.md` has it for `R/`; and a comment beside one entry,
  in either form, stating what only that entry needs, such as why it creates a
  binding or which ADR sets it apart, and not what the entry is.
- Where an Acceptance item lets a change to inputs that return on `main` stand
  once the shapes it reaches are named, name them by the rule that decides
  them: the predicate or function whose answer differs from `main`'s, with the
  sweep's measured families as examples. On #1947 a list of families measured
  short in two rounds, and the review converged once the rule replaced it.
- When two consecutive rounds on a reference pull request each raise an
  Important behaviour finding confined to one value of one axis (one input
  kind, one pipe, one reader position), and the earlier round's matrix, as
  *Around the implementers* defines it, did not hold the later finding's cells,
  the coordinator revisits the approach, as *Rounds* describes, before starting
  another fixer. This holds whatever the request chose in advance under
  *Rounds*, another round until one raises no Important finding included. One
  way to narrow the change is to keep that axis value on the merge-base's path,
  and the record then gives the repairs and misses the sweep measures it gives
  up. On #2032, rounds 4 and 5 each raised a new dtplyr behaviour family, and
  the narrowing that converged the review came after round 9.
- A reference lane runs on the strongest implementer model the run has.
- When the local pull request's third round raises an Important finding,
  revisiting the approach, among the options *Rounds* in
  [`code-review.md`](code-review.md#rounds) gives, is moving the tickets the
  finding falls on to a pull request of their own as reference tickets and
  marking the rest ready.

## Waves

A run's sort opens at most three reference pull requests, or the number its
request names. Each has review rounds and a Review-ready result of its own.
The split *Reference tickets* ends on is not held to the limit.

The sort reads every ticket of the run. When it gives more reference pull
requests than the limit, the run dispatches one wave and leaves the other
tickets undispatched, so the same request starts the next wave once this
one's pull requests have merged and closed their issues.

A ticket's kind and sequencing are read from its triage brief where one
states them ([*Briefs*](triage.md#briefs)), and otherwise from its body. A
ticket that states no kind is sorted from its Acceptance, and one that states
no sequencing has none.

- Tickets joined as one change are sorted as one ticket, a reference ticket
  when any of them is, and are one lane.
- Reference tickets where one follows another share an integration branch
  and pull request. Every other reference lane has its own.
- A wave's candidates are the reference pull request holding the lowest
  issue number, then the next lowest, up to the limit, and the local lanes.
- Of those, a lane that follows one on its own pull request is dispatched
  after that one reaches the integration branch. A lane that follows
  anything else not yet on `main`, or a lane this rule leaves, is left
  undispatched.

Each pull request's body lists the tickets the run left undispatched.

## The implementer brief

Point each implementer at its ticket and at this section, and a reference
lane also at *Reference tickets*.

- **Tests.** Run one test file at a time.
- **Lint.** Before committing and running
  `Rscript tools/review-ready.R --scope source`, run
  `pkgload::load_all(".", quiet = TRUE)` and `lintr::lint()` on each modified
  `.R` file under `R/`, `tests/`, `inst/`, `data-raw/`, or `tools/`, and each
  modified `.qmd` file under `vignettes/`.
- **Before reporting done**, after merging the integration tip, commit and run
  `Rscript tools/review-ready.R --scope source --reason '...'` from the
  worktree root. This is development feedback, not the branch's Review-ready,
  and `source` takes no heavy slot, so lanes run it concurrently. It covers
  what focused tests and a lint of the changed files do not: on #1799 a
  fixture package named by a literal failed the test dependency-declaration
  scan, and a vignette chunk failed package lintr, and both surfaced only
  after integration.
- **Commit messages** cite the ticket as `(#<N>)`, and the closing keyword goes
  in the pull request's body. GitHub closes an issue from any commit that
  reaches `main`, a reverted one included: merging #2124 closed #2116 and #2119,
  which had moved to #2132.
- **A new mechanism.** Where the repair turns out to need one the package does
  not have, stop and report which, and why. The coordinator asks the maintainer,
  as [*Which defects are fixed*](triage.md#which-defects-are-fixed) says.
- **Decided shapes.** Where the change makes a line of
  `tools/hunt/decided-shapes.md` false, cut the line to the shape and the issue,
  or delete it where the shape itself is false.
- **Scratch files** — repro scripts, notes, anything written outside the
  worktree — go in the coordinator's notes directory from the skill's step 2,
  or under `mktemp -d "$TMPDIR/<name>.XXXXXX"`. `$TMPDIR` is shared by
  concurrent sessions; on #1799 a lane's repro script was overwritten there.
  A bare `mktemp -d` targets the system temporary directory, which the
  sandbox refuses.
- **The report** is the final message: branch, the head SHA the `source`
  result names, that result, and anything the ticket left undecided. The
  result is the run's terminal outcome, as
  [*Observing one invocation*](local-checks.md#observing-one-invocation)
  defines it, so a message sent while the run is going is not the report. A
  child's sandbox may not let it write a report file outside its worktree.
  A reference ticket's report adds its sweeps' results at that head: no miss
  against its reference, and every other line they list matched to an
  Acceptance item. A rare form no Acceptance item names, and of no always-fixed
  kind, is listed and not repaired there; the coordinator takes it through
  [*Separate defects*](local-checks-waiting.md#separate-defects).

## Around the implementers

Before step 7's first round, the integration branch has the `source`
invocation [*Boundary and scope*](local-checks.md#boundary-and-scope) puts
before review, and the round waits for neither a `full` nor the pull-request
tier. The branch's Review-ready follows *Boundary and scope* before step 8
marks the pull request ready.

Push a round's fixes together, once: each push starts the pull-request tier
and cancels the run before it. Before each push, read the last pushed SHA's
finished checks, leaving any
still running; step 8 marks the pull request ready only once every check on
its head has finished and passed. When the coordinator commits small review
fixes directly rather than dispatching a fixer, run `lintr::lint()` under
`pkgload::load_all(".", quiet = TRUE)` on every modified `.R` file (or
`Rscript tools/review-ready.R --scope source`) before pushing, and on a
reference pull request apply the reviewer's probe diff as *Reference tickets*
has the fixer do. On #2130 the coordinator's fix for round 4 left it out, and
round 5 raised that.

Step 7 is one round of [Rounds](code-review.md#rounds) and repeats until
*Rounds* stops it; step 8 waits for that stop. Before each round hands its
findings to the fixer, disposition each as *Answering a review* in
`design/architecture.md` requires, and hand on the dispositioned findings.

Briefs: each reviewer of a round starts from
[`reviewer-brief.md`](reviewer-brief.md) and the round's fixer from
[`fixer-brief.md`](fixer-brief.md). The coordinator fills each from the round's
record and the dispositioned findings, so no earlier round's transcript is read.
It writes each filled brief to a file under a directory from
`mktemp -d "${TMPDIR:-/tmp}/<name>.XXXXXX"`, outside every worktree and so
readable from an `isolation: "worktree"` child's sandbox, which a
coordinator-private scratchpad is not guaranteed to be. `delegate_task`'s `task`
carries the file's absolute path and one line telling the child to read and
follow it, not the brief's text.

A child's sandbox may not reach GitHub, so the brief names no `gh` call for the
spec. The coordinator fetches each closed issue's body and comments once and
writes them to a file in that same directory; the Spec reviewer brief and the
fixer brief's *Target* carry the file's absolute path as `<SPEC-FILE>`.

Reviewers run with `isolation: "worktree"`. Once a round's record is posted,
remove its reviewers' worktrees, each the `worktreePath` that
`t3_thread_read` reports for its child thread, one
`git worktree remove <path>` per call. Git refuses a dirty one, which then
stays, and every round dispatches new reviewers, so nothing reads a removed one
again. The run
behind #2004 to #2012 left 80 worktrees for its end.

A behaviour finding on a reference ticket reaches its fixer with a remedy the
reviewer has run against the ticket's sweeps and with its probes as
*Reference tickets* gives them, and the fixer's report carries
the sweeps rerun at its own head, the same gate as the lane's report. On a
reference pull request the fixer is also gated on a crossed matrix, which the
reviewer's probes join and do not replace:

- It crosses every axis the changed rule branches on, plus an input axis
  holding every `grouping_backend()` kind a probe can construct in the fixer's
  environment. The report names each kind it could not construct, PostgreSQL
  without a reachable server for one, as unmeasured.
- Each cell runs at the merge-base, at the fixer's head, and against the oracle
  the Acceptance names. A violation is a merge-base value that becomes an
  error, one that becomes a value other than the oracle's, or a refusal that
  becomes a value other than the oracle's, in a documented call, in one an
  Acceptance item names, or of an always-fixed kind. The report lists the other
  such cells as *The implementer brief* has a lane's report do, and each accepted
  exception with its reason.
- The matrix is kept under `tools/hunt/` in the fix commit, so the next round
  and its fixer rerun and extend the same cells. Its header holds the question,
  the issue, the invocation, the oracle and what a violation is, and names an
  axis or a cell only where the oracle or a violation differs there: on #2130
  and #2132, three rounds raised a false sentence in a matrix header. The report
  gives the cell count and the violations at the merge-base to head range.
- `tools/hunt/regression-sweep.R compare` prints the `grouping_backend()` kinds
  a probe file's probes reached, so a probe file that reaches none of a kind
  shows before review.
