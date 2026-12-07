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
the issue cites or that edits the code its fix would change. An issue is
usually measured at a mid-review SHA that has since moved.

Pin each revision by SHA and build from the SHA:

```sh
sha=$(gh pr view <n> --json headRefOid --jq .headRefOid)
git fetch origin "$sha"
git archive "$sha" | tar -x -C "$dir"
```

`FETCH_HEAD` belongs to the worktree, and every agent working there writes it,
so a lane that reads it can measure another lane's pull request.
`git worktree add` is refused by the sandbox; a tree from `git archive` loads
with `pkgload::load_all("$dir")`, and installs into a private library for
`tools/hunt/regression-sweep.R`.

## Replaying a decision

A decision that changes behaviour is replayed as a mutant: the adopted change,
applied to a scratch copy of the base it will be built on. The replay runs the
issue's shapes, and `tools/hunt/regression-sweep.R` from that base against the
mutant over every `tools/hunt/*-probes.R` file whose verbs the change reaches.

The replay is done when every sweep has run to completion and every miss is
either listed in the brief as an intended change or has changed the decision.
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
