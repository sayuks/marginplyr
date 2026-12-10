---
name: implement-ready
description: The issue set, models and review rounds for a mattpocock-skills:implement-spec run. Use when the request for such a run names implement-ready.
---

These are the choices of a `mattpocock-skills:implement-spec` run whose
request names this skill. `design/agents/implement-spec.md` holds the policy
they fill in. Where the request names an issue set, a model or an effort, it
replaces the matching choice here.

Only the maintainer can start that run, by typing
`/mattpocock-skills:implement-spec`, because that skill sets
`disable-model-invocation`.

- The issues are every open issue labelled `ready-for-agent`.
- Local tickets are implemented on `claude-sonnet-5-5` at `high`, reference
  tickets on `claude-opus-5-5` at `high`, and a fix that rebuilds a mechanism
  on `claude-opus-5-5`.
- Every review round runs on `claude-opus-5-5`, at `xhigh` on a reference
  pull request and at `high` on the local one.
- A behaviour finding reaches its fixer with a remedy the reviewer measured
  on a mutant.
- The request has made two of *Rounds*' choices in advance
  (`design/agents/code-review.md`): on the local pull request, the split
  *Reference tickets* in `design/agents/implement-spec.md` describes, and on a
  reference pull request, another round until one raises no Important
  finding.
