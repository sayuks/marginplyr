---
status: accepted
---

# Defer adopting Air as an R formatter

marginplyr defers adopting Posit's `air` formatter and keeps `.lintr.R` and
`jarl.toml` as the repository's sole style and lint authorities. No `air.toml`
or CI formatting step is added for #2069.

## Context

Expanding `lintr` to `tools/` (#2065, PR #2066) surfaced a high share of
mechanical formatting violations, prompting #2069 to evaluate `air` as a fast,
deterministic formatter alongside `lintr` and `jarl`. Earlier work in
`investigation/lintr-scope-and-air.md` established that `air` cannot replace
package-aware `lintr`; #2069 evaluated `air` strictly as a formatter.

The evidence for this decision is recorded in
`investigation/air-formatter-evaluation-2026-12-14.md`.

## Decision

Defer adopting `air` until its formatted output is empirically verified against
this repository's `.lintr.R` and `tools/check-nolint.R` gates with an installed
binary, and any `indentation_linter` contract change is explicitly decided.

## Why defer

1. **Zero-lint compatibility is unverified.** `air` was not installed in the
   local development environment during the #2069 evaluation, so
   `air`-formatted output could not be tested against `lintr::lint_package()`,
   `lintr::lint_dir("tools")`, and `tools/check-nolint.R`. Committing an
   unverified `air.toml` would leave an untested configuration in the
   repository.
2. **Documented `lintr` contract gaps.**
   - `air` formats multi-line expressions with block indentation rather than
     tidy hanging indents, which conflicts with `lintr::indentation_linter()`'s
     defaults unless `.lintr.R` relaxes or disables that linter.
   - `air` preserves string quotes as written and does not resolve
     `quotes_linter` violations.
   - `air`'s autobracing and line-wrapping can relocate trailing `# nolint`
     comments, interacting with `AGENTS.md`'s *Linting* rule and
     `tools/check-nolint.R`.
3. **Partial file-type coverage and toolchain cost.** CLI `air format` formats
   `.R` and `.r` files only and skips `.qmd` chunks (`vignettes/*.qmd` and
   `README.qmd`), while `lintr` and `jarl` cover both. Adopting it in CI would
   also add a third external binary and action alongside `jarl` and `lintr`,
   plus a repository-wide reformatting diff.

## Configuration alignment (if revisited)

If `air` is reconsidered, the baseline `air.toml` matching `.lintr.R` and
`jarl.toml` is:

- `line-width = 80` (matches `line_length_linter()`; `.lintr.R` keeps its
  roxygen reference-definition exemption).
- `indent-width = 2`, `indent-style = "space"` (matches `indentation_linter()`
  and `whitespace_linter()`).
- `line-ending = "lf"` and `persistent-line-breaks = true`.
- `default-exclude = true` and `exclude = ["investigation/"]` (mirrors
  `jarl.toml` so dated investigation notes are left untouched).

`jarl` shares `air`'s parser infrastructure and performs semantic/bug linting
only, so `jarl.toml` needs no rule changes for `air`.

## Reopening criteria

Reopen adoption only after running a pinned local `air` binary with the
configuration above over a disposable copy of the repository and recording:

1. the diff footprint across `R/`, `tests/`, `tools/`, and any newly linted
   script directories;
2. zero `lintr` formatting findings under `.lintr.R` (or an explicit decision
   on whether to adjust `indentation_linter` in `.lintr.R`);
3. zero regressions in `tools/check-nolint.R`; and
4. the local installation and `.github/workflows/lint.yaml` pinning plan.
