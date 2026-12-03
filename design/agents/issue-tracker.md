# Issue tracker: GitHub

Issues and PRDs for this repo live as GitHub issues. Use the `gh` CLI for all operations.

## Language

Everything written to the tracker is in English: issue titles, issue bodies, and comments on them, whichever language the request that prompted them arrived in. The tracker is the one surface where this needs saying, because a request can arrive in another language and be answered where it arrived; every other document here is English because it was authored that way and stays that way by being edited rather than replaced.

An issue is read alongside the files it is about — `AGENTS.md`, `CONTEXT.md`, the ADRs under `design/adr/`, and the code — and it quotes them and is quoted by them. A ticket in another language breaks that in both directions: its quotations no longer match what they quote, and a commit message or an ADR citing it reaches prose its own reader cannot use.

## Conventions

- **Create an issue**: `gh issue create --title "..." --body "..."`. Use a heredoc for multi-line bodies.
- **Read an issue**: `gh issue view <number> --comments`, filtering comments by `jq` and also fetching labels.
- **List issues**: `gh issue list --state open --json number,title,body,labels,comments --jq '[.[] | {number, title, body, labels: [.labels[].name], comments: [.comments[].body]}]'` with appropriate `--label` and `--state` filters.
- **Comment on an issue**: `gh issue comment <number> --body "..."`
- **Apply / remove labels**: `gh issue edit <number> --add-label "..."` / `--remove-label "..."`
- **Close**: `gh issue close <number> --comment "..."`

Infer the repo from `git remote -v` — `gh` does this automatically when run inside a clone.

## Pull requests as a triage surface

**PRs as a request surface: no.**

When set to `yes`, PRs run through the same labels and states as issues, using the `gh pr` equivalents:

- **Read a PR**: `gh pr view <number> --comments` and `gh pr diff <number>` for the diff.
- **List external PRs for triage**: `gh pr list --state open --json number,title,body,labels,author,authorAssociation,comments` then keep only `authorAssociation` of `CONTRIBUTOR`, `FIRST_TIME_CONTRIBUTOR`, or `NONE`.
- **Comment / label / close**: `gh pr comment`, `gh pr edit --add-label`/`--remove-label`, `gh pr close`.

GitHub shares one number space across issues and PRs, so a bare `#42` may be either — resolve with `gh pr view 42` and fall back to `gh issue view 42`.

## When a skill says "publish to the issue tracker"

Create a GitHub issue.

## When a skill says "fetch the relevant ticket"

Run `gh issue view <number> --comments`.

## Wayfinding operations

Used by `/wayfinder`. The map is a single issue with child issues as tickets.

- **Map**: a single issue labelled `wayfinder:map`, holding the Notes / Decisions-so-far / Fog body.
- **Child ticket**: an issue linked to the map as a GitHub sub-issue. Where sub-issues are unavailable, add the child to a task list in the map body and put `Part of #<map>` at the top of the child body.
- **Blocking**: use GitHub’s native issue dependencies. Where dependencies are unavailable, use a `Blocked by: #<n>, #<n>` line at the top of the child body.
- **Frontier query**: choose the first open, unassigned child with no open blockers.
- **Claim**: `gh issue edit <n> --add-assignee @me`.
- **Resolve**: comment with the answer, close the child, and append a context pointer to the map’s Decisions-so-far.

## Reporting to another repository

A report filed on another project's tracker is written in English like
everything else here, and is held to what its maintainers can check without
this repository:

- **A reprex in every report.** Render it with `reprex::reprex(input = <file>,
  venue = "gh", session_info = TRUE, std_out_err = TRUE)` under
  `LANGUAGE=en`, so the output and the messages read as the maintainers' own
  session would. Delete the previous `*_reprex.*` outputs first: reprex
  refuses to overwrite its intermediate `.R` file. Two reports on one cause
  each carry it.
- **No local paths.** sessioninfo prints the library paths and the pandoc and
  Quarto locations; delete those lines and keep the versions. Write the
  body to a file in an earlier call, then post with one `gh` command and
  `--body-file <absolute path>`: `tools/check-outbound-text.R`, the
  PreToolUse hook in `.claude/settings.json`, refuses text bound for another
  repository in any other shape it recognises, because only that one it can
  read reliably.
- **Claims about their code are measured.** Cite it by a permalink pinned to
  the commit you read, and confirm that the path a claim names is the one the
  reprex executes — a stack check from a calling handler is enough. An error
  raised at prepare and one raised at parse leave the same message and run
  different code.
- **Related issues are read, not matched by title.** Link one only after its
  body confirms the relation.

Record each filed link on the originating issue.
