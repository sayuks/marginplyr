# Bug hunt

A hunt looks for defects nobody has reported, at one pinned commit, and ends
with each finding decided. One session coordinates it. The
coordinator plans, replays and decides; it does not search for candidates.

The package, its tests and generated files stay unchanged throughout. A repair
is a later task under [Implementing a spec](implement-spec.md).

## Orchestrator

Settle this before step 1. Finders and refuters run as separate agents, started
by an orchestrator:

- **Claude Code:** the `Workflow` tool, on the scripts steps 4 and 6 name.
- **Any other harness:** search its tools, those it loads on demand included,
  for one that starts agents, such as native subagents or T3 Code's
  `delegate_task`. It qualifies when it starts each agent in a fresh context,
  on a model the coordinator chooses, with a shell that reads the checkout and
  writes the scratch directory, and hands back the agent's whole final answer.
  Confirm that with one trial agent that writes a file under the scratch
  directory and returns a line of JSON, then use it as
  [Without the Workflow tool](#without-the-workflow-tool) says.

Resolve the roles [Budget](#budget) names to models here too. The hunt needs at
least two different models available, since a refuter never runs on its
finder's.

When no orchestrator qualifies, or only one model is available, stop the hunt
here and tell the maintainer which tools and models were found and which
requirement each one missed. The coordinator does not
take the lanes itself: a refuter that has seen the search is not a fresh
context.

Done when the orchestrator and each role's model are named in
`<scratch>/plan.md`, or the hunt has stopped.

### Without the Workflow tool

The `.workflow.js` scripts still hold what each agent is told and what it
returns. For each call steps 4, 6 and 8 make:

1. Save `args` as the step says.
2. Start one agent per lane or group, on its model and effort, with the prompt
   the script builds and its `RETURN` schema, asking for one JSON object of
   that schema as the whole final answer. Start as many at once as the
   orchestrator allows.
3. Keep the script's rule for an agent that returns nothing: a finder is
   recorded as not run, and a refuter is retried once on the same model. An
   answer that does not parse or lacks a required field counts as nothing.
   Where step 6 resumes a run after a usage limit, make a new call, with its own
   number, for the groups still without a verdict.
4. Write the answers to `<scratch>/journal-<nn>.jsonl`, `<nn>` being the call's
   number in `args/`, one line each:
   `{"type": "result", "result": <the object>}`. Run `journal-results.R` on that
   file as on a workflow's journal. Each call gets its own file, because a
   second conversion of a finder's answer overwrites the candidate file step 5
   added its lookup to.

## Steps

### 1. Pin and build

Fetch `origin/main` and pin its SHA. Build that commit outside the checkout
into a private library under the session's scratch directory, so every
observation comes from the installed build. Measure and write down the R and
dependency versions, and which of [the optional engines](#engines-and-sandbox)
answer.

Print the library of the last CRAN release's build with
`Rscript tools/hunt/regression-sweep.R library <tag>`, for both briefs to name.

Done when `library(marginplyr, lib.loc = <private library>)` loads the build
of the pinned SHA, and the versions, the engine list and the release's library
are written.

### 2. Sweep before searching

A family with a mechanical oracle is swept, not searched. Run each sweep at the
pinned commit, on every engine version available:

| Family | Sweep | What a miss is |
| --- | --- | --- |
| Names DuckDB binds with no call head | `tests/testthat/test-duckdb-implicit-reach.R`, on DuckDB 2.x and on 1.5 | A statement that reaches a caller macro the preflight admits |
| dplyr verbs that own a data mask | `tests/testthat/test-nested-data-masks.R` | An export dplyr documents as masking that the registry lacks |
| Reads of an earlier share by a name not written | `Rscript tools/hunt/share-reader-sweep.R . <out>` | A call whose value follows a same-named input column |
| Depth of what a caller supplies: a summary expression, a list value beside a share, a caller error's parent chain | `Rscript tools/hunt/depth-sweep.R <private library>` | A depth plain dplyr takes and the Margin verb does not |
| Column classes under the nesting verbs on a dtplyr step: a payload column, a fixed key, a dimension, under one grouping set and two | `Rscript tools/hunt/dtplyr-nest-sweep.R <private library>` | A probe the verb fails on the step and takes on the collected frame, where native `tidyr::nest()` on the step takes each set's keys |
| Column classes on a duckplyr frame: a dimension under the default and a typed-missing label, a fixed key, a summary value, a carried column | `Rscript tools/hunt/duckplyr-class-sweep.R <private library>` | A probe whose columns are not `identical()` to the same call on the plain data frame of those rows |
| Every Margin verb and `inspect_grouping()` on a local input while duckplyr's methods are registered for every data frame | `Rscript tools/hunt/duckplyr-class-sweep.R <private library> attached` | A probe that differs from the same call on the same frame before `duckplyr::methods_overwrite()` |
| A dimension whose name means something to a verb the package writes: a pronoun, a function a generated expression calls, a data.table symbol, a constant an engine reads; first or last in the specification, on each backend | `Rscript tools/hunt/dimension-name-sweep.R <private library>` | A probe that fails or differs where the same call with the dimension named `d`, its result renamed, returns on that backend |
| Reads of a held grouping key on a dtplyr step: the key bare, reshaped or under a reducer, as a summary, in an `across()` lambda, in an entry of its `list()` and through `...`, under one grouping set and two | `Rscript tools/hunt/dtplyr-key-read-sweep.R <private library>` | A probe the verb returns with another number of rows than native dtplyr's `summarise()` at each set's keys |

Add a sweep when a family yields three findings in one hunt and an oracle
exists: a list copied from a dependency's vocabulary is the usual sign. A
family with a sweep gets no finder lane and no second round.

Done when every miss of every sweep is a candidate file or is matched to an
open issue or to one closed as `wontfix`.

### 3. Plan the lanes

Read the *Not covered* and *Covered without a finding* sections of the three
latest hunt notes under `investigation/`, and `tools/hunt/decided-shapes.md`.
Plan lanes in the areas [not yet finished](#when-an-area-is-finished), which the
*Areas* sections of all the notes decide. Give each lane a starting point none
of the three latest notes used, and state for each the oracle its expectations
come from. Count the things a lane brief names (handlers, call sites,
exports) with a script before writing the count down.

Size the hunt by [the budget](#budget), and split it so that each phase fits
one usage window: finders, then verification, then a second round. A request
that names no size gets the lane counts of the latest hunt note, and one that
names no focus is planned from what changed after that note's repository
snapshot.

Done when each lane brief names its starting point, its oracle, the notes it
must not repeat and the optional engines it may use, and `<scratch>/plan.md`
holds each lane's model and the agent count planned for each phase.

### 4. Find

Write the finder brief from `tools/hunt/brief-finder.md` and one lane brief
each, then run the finders through [the orchestrator](#orchestrator) from
`tools/hunt/finders.workflow.js`. Before the call, save its `args`,
`{ scratch, lanes: [{ id, name, model, effort }] }`, as
`<scratch>/args/<nn>-find.json`, `<nn>` a two-digit number in call order across
the hunt's orchestrator calls. Convert the journal into one file per candidate
and one `coverage.md` per lane:

```sh
Rscript tools/hunt/journal-results.R <scratch> <journal.jsonl>
```

Done when every finder has returned or is recorded as not run, and each
candidate has a file and a script.

### 5. Replay, then look up

Replay each candidate's script yourself in a fresh process. A candidate that
does not reproduce is dropped here and recorded as such; it gets no refuter.

For each one that reproduces, attach what the tracker and the notes already
hold:

```sh
Rscript tools/hunt/known-issues.R <candidate.md>
```

Group candidates that share a cause site.

Done when every candidate is dropped, or carries its replay output and its
lookup, and belongs to one cause group.

### 6. Refute

One refuter per cause group, in a fresh context, on a model other than the
finder's, through [the orchestrator](#orchestrator) from
`tools/hunt/brief-refuter.md` and `tools/hunt/verify.workflow.js`. Before the
call, save its `args`,
`{ scratch, groups: [{ id, refuter, members }] }`, as
`<scratch>/args/<nn>-verify.json`, `members` being the ids of the group's
candidates with the group's own id among them. The refuter argues that the
candidate is not a defect and judges the lookup's hits.

A refuter that fails is retried once on the same model. A second failure is
left failed: read why before choosing another model, and when the cause is a
usage limit, resume the same run on the same model once the limit clears.

Done when every cause group has a verdict from the model assigned to it.

### 7. Decide and file

For each surviving claim, replay it once more and read the cause code. Decide a
defect by [*Which defects are fixed*](triage.md#which-defects-are-fixed) before
replaying a remedy for it:

- a private defect goes to the maintainer, and stays out of the note, its
  scripts and the pull request as well;
- any other the section fixes goes on below;
- one it closes as `known-silent` is filed with `bug`, `wontfix` and
  `known-silent`, and closed as not planned;
- any other it closes is rejected in the ledger, with its cell of the table.

Where the decision rests on a remedy, replay that remedy in memory, with
`Rscript tools/hunt/replay.R <private library> --patch PATCH.R FILE...`, or in
a scratch copy, on the claim and on every test file that pins the code it
changes. The spec's `replayed` section names the files run and what each returned, and a
remedy that was not replayed says so there. Then file:

- a defect to fix becomes `bug` with `ready-for-agent`;
- a question of specification is decided here, with the decision and what it
  costs written in the body, and becomes `ready-for-agent`, `documentation`
  with `ready-for-agent`, or `wontfix` closed as not planned;
- a third finding with one cause is not a third issue. Decide the rule that
  ends the family, in the ADR that owns it, and file that.

Write a small spec per finding and let the script assemble the body from the
candidate and the refutation:

```sh
Rscript tools/hunt/issue-body.R <scratch> <spec.md>
```

[Issue tracker](issue-tracker.md) owns the commands. File each issue as soon as
it is decided.

Done when every candidate is one of: filed, folded into a named issue, told to
the maintainer as a private defect, or rejected with its reason, in the ledger,
and every spec whose decision rests on a remedy has its `replayed` section.

### 8. Second round

Search again only next to confirmed findings, with at most four finders, and
only for families that have no sweep. Steps 4 to 7 apply unchanged, each
orchestrator call's `args` saved as in steps 4 and 6.

### 9. Record

Write the dated note and its script directory under `investigation/`, following
`investigation/README.md`. Move each script with
`Rscript tools/hunt/port-scripts.R port SOURCE.R DESTINATION.R SHA "WHAT IT SHOWS" [PACKAGE,...]`,
and the directory is ready when
`Rscript tools/hunt/port-scripts.R check <directory>` passes. Read
each count, model name and lookup result the note states from
`Rscript tools/hunt/hunt-records.R <scratch>` as you write it. Write each
*Not covered* line from a `not_covered` line that command prints under a lane,
or from something the coordinator itself left unrun.
Name under an *Areas* heading of the note each area whose documented calls the
hunt compared with an independent answer, and what it found in them.
Append the hunt's decisions to `tools/hunt/decided-shapes.md`. A line for an
issue still open names the shape and the issue, and leaves what the repair does
to the issue: the pull requests that closed the 2026-12-20 hunt's issues
amended or deleted seven of its lines, and seven of their fifteen review rounds
raised an Important finding on that file. Commit, run
Review-ready with the scope [Local checks](local-checks.md) selects, push, and
open the pull request under [PR preparation](pr.md). That pull request runs no
code review, and its review record says none ran, as *Code review* in
`AGENTS.md` asks of a branch that ran none.

Report a verdict table (confirmed, decided here, rejected) with issue numbers,
the agents run against the plan, the lanes not run, and each decision that
traded one behaviour for another.

Done when the pull request is open and the report names every candidate.

## When an area is finished

An area is a kind of input, such as dtplyr or DuckDB. It is finished when two
hunts on different days, each comparing *documented calls*
([*Which defects are fixed*](triage.md#which-defects-are-fixed)) with an
independent answer, find no defect in one. A hunt that looked elsewhere does not
count.

It reopens on a new verb, argument or input kind, on an upstream minor release,
or on one report of a defect in a documented call.

## Budget

Plan `lanes + cause groups` agents; a second round adds its own. The 2026-11-27
hunt ran 73 against a plan of 50: 12 finders, 42 refuters, 11 duplicate
lookups and 8 refuters run again after a model's usage limit sent them to
another model. Three changes since then remove the last two terms and shrink
the second:

- the lookup is a script (step 5);
- a failed refuter is not moved to another model unread (step 6);
- 22 of the 35 issues filed came from the three families step 2 sweeps, 12 of
  them from one dependency walk.

Give the *lead* role the coordinator's seat. Give contract-reading lanes to
*deep* and lanes that walk a vocabulary against an oracle to *standard*. Effort
stays `high` or above. [Models and effort](models.md) resolves each role to a
model.

A cause group's refuter follows from its highest severity and its finders'
models:

- at P2 or above, *lead*;
- below P2, whichever of *deep* and *standard* is not a finder's model;
- where that leaves only a finder's model, the most capable available model
  that is not one;
- where the group's finders used every available model, split the group by
  finder's model, and refute each part on a model that did not find it.

Keep the coordinator's context for decisions: read a refutation's verdict,
strongest argument and surviving claim, and open the rest when a decision
needs it.

## Engines and sandbox

- PostgreSQL does not start inside the sandbox. The user starts a temporary
  cluster and gives the socket; an agent that uses it creates one schema named
  `hunt_<lane>_<suffix>`, keeps every object there, and drops it. The
  coordinator lists the schemas matching `hunt%` before reporting and drops
  what an aborted process left.
- The cluster's role is whatever its `initdb` named, so take the socket, the
  port, the role and the database from the user and give them as `PGHOST`,
  `PGPORT`, `PGUSER` and `PGDATABASE` in front of each command: a variable
  does not outlive its Bash call.
- dtplyr resolves a symbol in a summary against an environment chain that
  reaches the global environment (#2117), so a variable a driver leaves there
  changes what a test or a script run after it returns. Run step 2's test files,
  from the repository root, with
  `Rscript tools/hunt/replay.R <private library> FILE...`.
- An older DuckDB and the DuckDB json extension may be in the package's R cache
  directory, `tools::R_user_dir("marginplyr", "cache")`: look under
  `duckdb-2-compatibility/` and `duckdb-json/` before writing that an engine
  was not run. Nothing is downloaded or installed during a hunt.
- Read an issue with the command [issue-tracker.md](issue-tracker.md) gives.
- `gh` fails outside a git checkout; run it from the worktree root.
- The main checkout's `.git/config` is read-only in a worktree's sandbox, so a
  command that records an upstream ends with `unable to write upstream branch
  configuration` after its other work: `git push -u` has pushed, and
  `git switch -c <branch> origin/main` has created the branch and stayed where
  it was. Write `git push origin <branch>` and
  `git switch -c <branch> --no-track <ref>`.
- A workflow agent cannot write a report file. Its structured return is its
  report; it can write scripts.
- A long workflow result is cut in the task's output file. The whole of it is
  in the run's `journal.jsonl`.
- A workflow stopped by a usage limit resumes with
  `Workflow({scriptPath, resumeFromRunId})`; finished agents replay from the
  journal.
- Send GitHub a file from the session's scratch directory, never from
  `$TMPDIR`, which sessions share.

## Why the workflow scripts are JavaScript

The Workflow tool runs JavaScript and nothing else, so
`tools/hunt/*.workflow.js` are the one place under `tools/` that R cannot
serve. Everything a workflow does not have to run is R.

## Probe syntax under `lintr`

Probe expressions in `tools/hunt/` that intentionally exercise lint-triggering
syntax — such as mixed pipe operators, bare NSE symbols, `magrittr` `.`
placeholders, or reserved internal names — must be preserved as written rather
than rewritten to satisfy `lintr`. Suppress those expressions with a
linter-named `# nolint` marker and an expression-specific reason comment,
following *Linting* in `AGENTS.md`.
