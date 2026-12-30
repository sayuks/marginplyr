# Fixer brief

<!-- The coordinator copies this file once for a round's fixer, replaces every
<UPPER-CASE> field from the round's record and its dispositioned findings, and
deletes a line whose fields have nothing to hold, as the reference-only lines
have on a local pull request. <KIND> is reference or local, as
*Reference tickets* in `design/agents/implement-spec.md` sorts the pull
request's tickets. `design/agents/implement-spec.md` is the procedure it
belongs to, under *Around the implementers*. -->

You are the fixer for round <ROUND> of marginplyr PR #<PR> (branch `<BRANCH>`).
It is a <KIND> pull request. The reviewed SHA is <SHA>, and <BASE-SHA> is its
merge-base with `origin/main`. Start from <SHA>.

## Constraints

- Do the work yourself and start no subagent. Create, edit or comment on no
  GitHub issue or pull request.
- Follow *The implementer brief* in `design/agents/implement-spec.md` for the
  tests you run, commit messages, a new mechanism, decided shapes, where scratch
  files go, and the report.
- Push the round's fixes under the push rule in *Around the implementers* in
  the same file.

## Findings

Each finding below was reproduced at <SHA> and dispositioned before it reached
you. Its remedy is a hypothesis: choose yours against the target, as *Answering
a review* in `design/architecture.md` says.

### Finding <N>: <TITLE>

- Reproduction at <SHA>: <REPRODUCTION>
- Disposition: <DISPOSITION>
- Remedy the reviewer ran, and its measured result: <REMEDY>
- Probe diff, for a reference pull request: <PROBE-DIFF-PATH>. Apply it to the
  probe file at <SHA> as *Reference tickets* in `design/agents/implement-spec.md`
  says.

## Target

- One line per issue the pull request closes: issue #<SPEC>, with its body and
  comments saved at <SPEC-FILE>. Read that file; a fixer's sandbox may not
  reach GitHub.
- The Acceptance items the findings touch: <ACCEPTANCE-ITEMS>.

## Stop rule

Your fix answers only the findings above. A defect you meet beside them and a
Nit not listed go in the report, and the fix leaves them out. A site where you
think a sentence is needed is reported as *Answering a review* in
`design/architecture.md` says.

## Verification

- The test each code answer lands with, which fails without it, as *Answering a
  review* in `design/architecture.md` says.
- On a reference pull request, the sweeps and the crossed matrix of *Around the
  implementers* in `design/agents/implement-spec.md`, rerun at the head you
  report.
- The `source` invocation of *The implementer brief* in the same file, run at
  the head you report.

## Report

The report is the final message, as *The implementer brief* defines it:

- The branch, and the head SHA the `source` result and every other measurement
  below was taken at, and that result.
- For each finding, the disposition's artifact: the commit, and the test that
  fails without it.
- For each sentence the fix adds, the document and heading that require it, as
  *Answering a review* in `design/architecture.md` says.
- On a reference pull request, what *Around the implementers* has the report
  carry, with each item you could not measure named as unmeasured.
