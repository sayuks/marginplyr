# Triage: `mattpocock-skills:triage`

This file holds what that skill's run does here beyond the skill itself.
[`triage-labels.md`](triage-labels.md) maps its roles to this tracker's labels,
and [`issue-tracker.md`](issue-tracker.md) holds the `gh` conventions.

## Lanes

Triaging several issues, sort them into lanes by the code their fixes would
change: issues whose decisions constrain each other share a lane, so one agent
decides them together. Each lane is one subagent, with model and effort sized
to its hardest decision.

## Measuring

Measure every claim at fetched `main` and at the head of each open pull request
the issue cites or that edits the code its fix would change.

Pin each revision by SHA and build from the SHA. `main` is pinned as
[the integration assessment](integration.md#check-the-current-base) pins it,
and never through `FETCH_HEAD`, for the reason given there. A pull request's
head:

```sh
sha=$(gh pr view <n> --json headRefOid --jq .headRefOid)
git fetch origin "$sha"
dir=$(mktemp -d "$TMPDIR/triage-<n>.XXXXXX")
git archive "$sha" | tar -x -C "$dir"
```

Where the cause sits in code several backends share, measure the condition
that triggers it and not only the issue's call: every step that can produce
that condition, on every `grouping_backend()` kind. #2108 found a group missing
from the columns after an Arrow `select()` and fixed Arrow alone; #2131 reported
the same error after a database join, and its triage found it on dtplyr too.

The tree loads with `pkgload::load_all("$dir")`.
`tools/hunt/regression-sweep.R` takes `"$sha"` itself as its build.

A count or an absence claim written into a brief's Acceptance comes from
measuring the whole set it names. A measurement over part of a set, such as
every eighth probe, records its sampling rule beside the result, and is never
stated as a property of the whole set: either measure the rest, or write the
Acceptance item about the sample the rule names. On #2038, an item saying no
probe in `tools/hunt/dot-pipe-probes.R` reached `arrow` came from one probe in
eight; the full set had one that did, and review had to re-measure it.

A defect the triage confirms outside the issue goes through
[*Separate defects*](local-checks-waiting.md#separate-defects) before the
brief is posted, and the brief's *Out of scope* names the issue filed or
linked there. #2147 was filed after the brief on #2133, which excludes that
defect and names no issue for it.

## Which defects are fixed

Decide each confirmed defect here before replaying a change for it or writing
its probe file or brief, whether a triage, an implementation, a review or a
hunt found it. Severity `P1` to `P4` chooses a hunt's refuter and decides
nothing here. Defects of documentation, tests, tools and CI are outside this
section, except a private defect.

Three kinds are fixed however the call is written, in this order:

1. **Security.** A name, label or data value changes the structure of the
   generated SQL or runs as R code, or a workflow or release weakness exposes
   secrets or runs untrusted code. Refusing the call is a sufficient fix.
2. **Damage outside the result.** The call changes the caller's object, table,
   transaction, connection or options, or writes to a backend unasked.
3. **A regression from a CRAN release.** With the same installed dependencies,
   the call returned the right value in any CRAN release, and on `main` it
   returns a wrong one, fails, or reads data without the call asking where the
   release did not. Fix it, or revert the change that broke it, before the next
   release. `Rscript tools/hunt/regression-sweep.R library <tag>` prints the
   library holding a release's build. Compare with the last release, and with an
   earlier one where a report or the code points to it.

   Two things take a call out of this kind:

   - The change was intended: an issue, a pull request or an ADR from when it
     was made says that such a call changes. `NEWS.md` then names the call or a
     condition it meets, and an entry that is missing or too wide to tell is
     corrected. An entry alone, or one written after the break was found, does
     not show intent.
   - The call is a rare form, and the maintainer gives it up because its repair
     costs too much. It is then closed as the table below closes a rare form,
     and `NEWS.md` names it with the call to write instead, or says that there is
     none.

A **private defect** is one the *Scope* of
[`SECURITY.md`](../../.github/SECURITY.md) lists as in scope, except a read of
data the call did not ask for. Tell the maintainer in the session, and keep it
out of issues, pull requests, notes and commits until they say how to proceed.

Every defect that is none of the three goes by this table:

| | A documented call | A rare form |
|---|---|---|
| **A silently wrong value, or data read without the call asking** | Fix, before the errors | Fix or refuse where that is simple; where it is complex, `wontfix` and `known-silent` |
| **An error, a crash, or a wrong message or output** | Fix | `wontfix` |

- **A documented call** is one reached from a call that the README, a help page
  or a vignette runs and gets a result from, by changing only:
  - the data, to any kind of input the documents name, with column classes they
    use;
  - the names and the number of its columns, but not to a word that marginplyr,
    dplyr, data.table or SQL gives a meaning of its own (`.N`, `.data`, `TRUE`);
  - which function or operator stands in a place where the example has one;
  - the other summaries in the call, and the steps before and after it, to ones
    other examples have.

  The decision names the example it started from.
- **A rare form** is every other call, one the documents only mention or show
  refused included. A refusal the documentation states is not a defect.
- **Simple** means that the wrong case is known from a column's name or class,
  or from the value returned, and that the check refuses no call that returns
  the right value. Anything else is **complex**, a check that reads the caller's
  expression or SQL text included.
- **`wontfix`** closes the issue as not planned, with the reason, a workaround
  that was run, and the sentence that it is reopened when somebody meets it in
  their own work.

This section gains no list of functions or forms, and the repair of a defect
adds no example that would have made it a documented call. Either would widen
what is fixed one defect at a time.

## Replaying a decision

A decision that changes behaviour is replayed with the adopted change applied
to a scratch copy of the base it will be built on. The replay runs the issue's
shapes, and `tools/hunt/regression-sweep.R` from that base, given as its git
revision, against the copy, installed into a private library, over every
`tools/hunt/*-probes.R` file whose verbs the change reaches. `run`
takes a directory holding those files in one command; where the change reaches
them all, that directory is `tools/hunt`.
Where no probe file covers a verb the change reaches, the lane writes one in
its scratch directory first and sweeps it too. It then runs each
`tools/hunt/*-matrix.R` whose calls the change reaches. A matrix takes two
libraries and no git revision; `tools/hunt/regression-sweep.R library "$sha"`
prints the base's. Once the sweeps and the matrices
have changed nothing in the decision, it also runs the whole `tests/testthat/`
suite against the copy. A brief cites test results from that run.

On #2141 no sweep showed that the change broke a call written in a `list()`.
`dtplyr-across-list-matrix.R` reported 34 violations, and the change was
corrected.

In a probe file the lane writes, a call whose value depends on row order fixes
that order, or is left out on a backend that fixes none. The lane then runs the
file twice over the copy's library, which bypasses the result cache, and a
probe `compare` lists between the runs is removed with every probe that makes
the same call on that backend kind. Two runs that agree do not show a probe is
stable: on #2134, two DuckDB `first()` probes returned a different row from run
to run, and the brief posted them under an Acceptance item asking for 0 misses.

Where the base is the head of an open pull request, the lane reads its
`headRefOid` again before the suite, and the agent that posts the brief reads it
before posting. Where the new commits change a path in `package_paths` of
`tools/hunt/regression-sweep.R`, whoever read it applies the change to a copy of
the new head and sweeps it from that head. The suite runs again only where those
sweeps change the decision. The brief names the head each ran on. On #2134,
#2151 moved after the first sweep.

On #2129 the suite passed after 109 minutes, and only then a four-minute sweep
of `key-read-dtplyr-arrow-probes.R` found a wrong value in the change, so the
suite ran again on the corrected one.

Run the suite from the copy's root, in the background:

```sh
NOT_CRAN=true TESTTHAT_PARALLEL=true TESTTHAT_CPUS=8 \
  Rscript -e 'testthat::test_local(".", reporter = "check")'
```

On #2128, a hand-written runner split the files over four processes and left
its variables, such as `g` and `f`, in the global environment. Ten tests failed
there and none failed under this command. Five of the eight files fail again
once such variables are put back, where a test expects a name to be absent.

On #2024, the brief named the test files that passed.
`test-contextual-helpers.R`, which names no function the change edits, was
not among them and failed against the change, on a shape the brief's
Acceptance said was unchanged; the implementation found it instead.

A change that may be checked with `source` under
[*Package-unaffected infrastructure changes*](local-checks.md#package-unaffected-infrastructure-changes)
cannot change a suite result, so its replay runs the fixtures that exercise
the changed tool in place of the suite. A change to
`tools/hunt/regression-sweep.R` itself holds the build fixed and varies the
script: the base's script and the copy's each sweep every probe file over
one BUILD, and `compare` reads the two outputs. A whole-file `identical()`
would also compare error messages: on #2098, 420 of the 35,844 outcomes in
`sqlite-boolean-join-probes.R` were errors carrying a `tempfile()` name, which
differs between any two processes.

The replay is done when every sweep, every matrix and the suite, or the
fixtures in its place, have run to completion, and every miss, every error class
`compare` lists as different, every matrix violation and every test failure is
either listed in the brief as an intended change or has changed the decision.
An error stops a test before its later assertions, so the lane runs those too:
on #2141 the suite reported three failures where 20 assertions had changed.
For a probe file the lane wrote, the probes `compare` counts as having reached
no backend kind are accounted for too.
A lane hands back only then, because its background processes end with it. On
#1955, the sweep a lane left running at hand-back would have reported 696 new
errors in the change its brief adopted.

## Briefs

Each lane writes one comment body per issue to `briefs/<issue>.md` in the
scratchpad, starting with the skill's disclaimer line, and returns its
decisions and every call whose result or condition they change. One agent
reads the briefs against each other and against the open pull requests, posts
each with `gh issue comment <n> --body-file`, and swaps `needs-triage` for one
state label. Its report lists every decision that turns a call that returns
into a refusal or changes a value one returns.

A brief for `ready-for-agent` carries two lines the run that implements it
sorts by ([*Waves*](implement-spec.md#waves)):

- **Kind:** reference or local, as
  [*Reference tickets*](implement-spec.md#reference-tickets) defines them.
- **Sequencing:** the tickets it shares one change with, and the tickets or
  pull requests it follows, or that it has neither. Tickets that edit the same
  function, code block, or document section, or one that cites text or a rule
  another ticket in the batch introduces, are never `none` toward each other:
  record that one follows the other, or that they share one change. *Waves*
  schedules what is recorded.

A brief whose replay swept a probe file the lane wrote carries that file in a
`<details>` block, because the lane's scratch directory does not reach the run
that implements it.

A brief that asks for an ADR edit names the section it goes in, and that
section is one the ADR lets be edited. Where the ADR says a section records
its date's decision and is not rewritten, the edit goes in an amendment. On
#2024, the brief asked for a sentence in ADR 0019's *The fix is to qualify the
recognized head*, which the ADR's `c_across` amendment says is not rewritten.
Review raised the sentence, and it was deleted.
