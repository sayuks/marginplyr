# Models and effort

This repository's procedures assign work to a **role**, and the run resolves
each role to a model when it starts. A maintained document names the role, not
a model version: a provider replaces versions without a commit here, and
nothing fails when a written one goes stale.

## Roles

| Role | Work it is given | Claude family |
| --- | --- | --- |
| *lead* | coordinating a long run; refuting a high-severity claim | Fable |
| *deep* | reading code against a contract; review; changing a mechanism | Opus |
| *standard* | a bounded change or a sweep against a stated oracle | Sonnet |

## Resolving a role

1. Use the provider the request names, and otherwise the one the coordinator
   runs on.
2. List the models that provider offers this run, from the harness rather than
   from memory.
3. On Claude, take the newest listed version of the role's family. On any other
   provider, such as Codex or Gemini, match the provider's own current
   description of each listed model to the role's work, and take the newest
   version of the family that fits. One model may fill two roles when the
   provider offers no closer match.
4. When a role has no match, *lead* falls back to *deep*. For *deep* or
   *standard*, ask the maintainer rather than change provider.

Where a procedure requires a model other than the one that did the earlier
work, the two resolved models have to differ, whatever their roles.

Record the resolved model IDs and effort in the run's report or pull request.
Those are a dated record, so they keep their versions.

## Effort

`high` and `xhigh` are the provider's reasoning-effort setting of that name,
whatever the harness calls the option. Where the chosen model lacks the level,
use the highest it offers below it.
