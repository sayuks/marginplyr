---
name: implement-ready
description: Implement every open ready-for-agent issue through implement-spec, with reference tickets on their own pull request.
disable-model-invocation: true
---

Run `mattpocock-skills:implement-spec` over every open issue labelled
`ready-for-agent`, following `design/agents/implement-spec.md` from
*Reference tickets*. Where the request names a model, an effort or an issue
set, it replaces the matching choice below.

- Local tickets are implemented on `claude-sonnet-5-5` at `high`; reference
  tickets on `claude-opus-5-5` at `high`.
- Every review round runs on `claude-opus-5-5` at `xhigh`.
- A behaviour finding reaches its fixer with a remedy the reviewer measured
  on a mutant and on the ticket's sweep.
- The local tickets' pull request follows *Rounds* in
  `design/agents/code-review.md` as written. A reference pull request runs
  rounds until one raises no Important finding, without asking the
  maintainer between rounds.
