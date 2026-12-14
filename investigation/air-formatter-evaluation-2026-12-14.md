# Evaluate adopting Air as an R formatter

Investigated: 2026-12-14
Baseline SHA: `770529c3f22004e468f8de3f6c3c7a34ba6227de`

## Question and context

Issue #2069 asked whether to adopt Posit's `air` R formatter for local
development and/or CI formatting checks to eliminate manual edits for
mechanical style lints, motivated by #2065 (PR #2066), where 2,549 of 3,045
`lintr` findings across `tools/` were mechanical formatting violations
(`line_length_linter`: 1,271; `indentation_linter`: 883; `commas_linter`: 186;
`quotes_linter`: 100; `brace_linter`: 65; `infix_spaces_linter`: 43;
`spaces_left_parentheses_linter`: 1).

An earlier note, `investigation/lintr-scope-and-air.md` (2026-11-04), evaluated
Air 0.13.0 as a replacement for `lintr` and established that Air CLI selects
only `.R` and `.r` files (skipping `.qmd` and `.Rmd` chunks) and provides no
semantic lint interface. This evaluation examined Air strictly as a formatter
alongside `.lintr.R` and `jarl.toml`.

## Local environment and repository baseline

On 2026-12-14 on the macOS development environment at the baseline SHA:

- `air` was not installed (`command -v air` returned no match; absent from
  `/opt/homebrew/bin`, `~/.local/bin`, `/usr/local/bin`, and `~/.cargo/bin`).
- `jarl 0.6.0` was installed at `/opt/homebrew/bin/jarl`.
- `lintr 3.4.0` was installed in R, providing 26 default linters via
  `lintr::linters_with_defaults()`.
- `.lintr.R` ran `lintr::linters_with_defaults()` with one customization:
  `line_length_linter` exempted roxygen markdown reference definitions
  (`^\s*#' +\[[^]]+\]: +https://\S+$`, ADR 0023).
- `jarl.toml` set `extend-select = ["DPLYR", "expect_not"]` and
  `exclude = ["investigation/"]`.
- `.github/workflows/lint.yaml` ran `jarl` (`etiennebacher/setup-jarl@v0.1.1`,
  Jarl 0.6.0), `lintr::lint_package()`, `lintr::lint_dir("tools")`, and
  `tools/check-nolint.R`.

## Alignment with `.lintr.R` and `jarl.toml`

Primary sources read on 2026-12-14:
[Air configuration](https://posit-dev.github.io/air/configuration.html),
[Air CLI](https://posit-dev.github.io/air/cli.html),
[Air GitHub Actions](https://github.com/posit-dev/setup-air), and
`posit-dev/air#231` (quote style).

| Concern | `.lintr.R` / `jarl.toml` baseline | Air behavior and configuration | Gap / risk |
| --- | --- | --- | --- |
| Line width | `line_length_linter()` (80 chars), exempting roxygen reference definitions in `.lintr.R` | `line-width = 80` (default) | Air does not wrap long comments, roxygen lines, or string literals; `.lintr.R`'s exemption remains `lintr`-owned. |
| Indentation | `indentation_linter()` (2 spaces, `hanging_indent_style = "tidy"`, `assignment_as_infix = TRUE`); `whitespace_linter()` (spaces) | `indent-width = 2`, `indent-style = "space"` (defaults); block-indented multi-line layouts, no hanging indents | Documented friction: Air's block layout can trigger `lintr::indentation_linter()` on multi-line calls and expressions unless `indentation_linter` is relaxed or disabled. |
| Quotes | `quotes_linter()` (double quotes unless string contains `"`) | Preserves single and double quotes as written (`posit-dev/air#231`) | Does not fix `quotes_linter` violations (100 of the 2,549 mechanical findings in #2066). |
| Braces and spacing | `brace_linter`, `commas_linter`, `infix_spaces_linter`, `spaces_left_parentheses_linter`, `spaces_inside_linter`, `function_left_parentheses_linter`, `paren_body_linter`, `trailing_whitespace_linter`, `trailing_blank_lines_linter` | Autobracing and canonical whitespace formatting | Autobracing or line-wrapping can move trailing `# nolint` comments off the suppressed line, breaking `lintr` suppression and failing `tools/check-nolint.R`. |
| Pipes | `pipe_continuation_linter()`, `pipe_consistency_linter()` | Formats pipe continuations with `persistent-line-breaks = true` (default) | Does not rewrite `%>%` to `|>`. |
| Exclusions | `jarl.toml` sets `exclude = ["investigation/"]`; `lint_package()` ignores `investigation/` | `exclude = ["investigation/"]`, `default-exclude = true` | Must mirror `jarl.toml` so dated notes in `investigation/` are never reformatted. |
| Quarto / Rmd | `lint_package()` checks `vignettes/*.qmd`; `jarl` checks R chunks in `.qmd`/`.Rmd` | CLI `air format` selects `.R` and `.r` only (`investigation/lintr-scope-and-air.md`) | Vignettes and `README.qmd` remain outside CLI format checks. |
| Jarl interaction | `jarl.toml` runs semantic/bug checks (`DPLYR`, `expect_not`, defaults) | Formatting only; Jarl shares Air's Rust parser infrastructure | No rule overlap with `jarl.toml`. |

## Candidate `air.toml`

If Air is tested on this repository, the closest configuration to `.lintr.R`
and `jarl.toml` is:

```toml
[format]
line-width = 80
indent-width = 2
indent-style = "space"
line-ending = "lf"
persistent-line-breaks = true
default-exclude = true
exclude = ["investigation/"]
```

## Unmeasured items and verification prerequisites

Because `air` was not installed in the local environment on 2026-12-14 and the
sandbox had no network access to install it, no live `air format` run was
executed against `R/`, `tests/`, `tools/`, or `.github/scripts/`. In
particular, the following were not measured:

1. How many existing files across `R/`, `tests/`, and `tools/` `air format`
   would rewrite (one-time diff churn).
2. Whether `air`-formatted output produces zero `lintr` findings under the
   unmodified `.lintr.R` (`lintr::lint_package()` and `lintr::lint_dir("tools")`),
   especially for `indentation_linter` and `line_length_linter`.
3. Whether `air format` disturbs any existing `# nolint` marker verified by
   `tools/check-nolint.R`.

Any future adoption requires installing a pinned `air` binary locally, running
`air format` on a disposable copy of the repository with the candidate
`air.toml` above, verifying zero formatting lints under `.lintr.R` and
`tools/check-nolint.R`, and deciding whether to adjust `.lintr.R` (if
`indentation_linter` disagrees) and whether to add `posit-dev/setup-air` to
`.github/workflows/lint.yaml`.
