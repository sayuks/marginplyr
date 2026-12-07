# Remedies for a geometry Margin dimension every set holds

Investigated: 2026-12-07

#1933's Desired behavior named two remedies for a geometry Margin dimension that every
grouping set holds and that carries a non-missing Margin label: move it to
`.by`, or give it `NULL` / `NA_character_`.
Its Acceptance asked that each named remedy succeed when applied to the
refused call, and its Decision said every sf summary and expansion call it
refuses already failed. Review rounds 1 and 2 of PR #1949 measured both
premises false. These measurements were taken at main `5272f980` and at PR
#1949's `4ba58359` and `5b769c0f`, with sf 1.1.3 and dplyr 1.2.1.

## The remedies fail on tibble-backed and grouped sf

`summarize_with_margins()` fails inside sf with "internal error: can't find
`agr` columns" when the input is a tibble-backed sf or a grouped sf, a
geometry is a key of every grouping set, and some Margin label is
typed-missing. The other three Margin verbs return. Main fails on the same
calls in the same way. The failing call is sf's `rename()` method in
`rename_margin_branch_columns()`, on a branch whose stored attribute-geometry
relation names `NA`. The defect is #1954.

With `d` a data-frame-backed sf holding `g`, a constant `h`, `v`, `geometry`,
a second geometry `pt` and its text `pt_text <- sf::st_as_text(pt)`, and `st <- sf::st_as_sf(dplyr::as_tibble(d))`:

- The typed-missing remedy:
  `summarize_with_margins(st, n = sum(v), .grouping = grouping_sets(c(pt, g), c(pt)), .margin_label = NULL)`
  fails, and so does `NA_character_`.
- The `.by` remedy, when another dimension's label is typed-missing:
  `summarize_with_margins(st, n = sum(v), .by = pt, .grouping = rollup(g), .margin_label = list(g = NULL))`
  fails. Under the default label the same call returns.
- The groups remedy,
  `summarize_with_margins(dplyr::group_by(st, h, pt), n = sum(v), .grouping = rollup(g), .margin_label = list(g = NULL))`,
  fails. So does that remedy on a grouped data-frame-backed sf.
- A remedy that pairs `.by = geometry` with a typed-missing text column,
  `.grouping = grouping_sets(pt_text, c())` and
  `.margin_label = list(pt_text = NULL)`, fails on tibble-backed sf. It
  returns on data-frame-backed sf.

PR #1949 dropped the typed-missing remedy and named `.by`, or a grouped
input's groups. On these inputs those still failed when another dimension's
label was typed-missing. Making every named remedy succeed on them is #1954's
fix, outside #1933.

## Not every refused sf call failed before

An sf summary with one geometry in `.by` and another as a Margin dimension
returned on main, deparsing the second geometry to text, and is refused by
#1933. For example,
`summarize_with_margins(d, n = sum(v), .by = geometry, .grouping = rollup(g, pt))`
returned an sf whose `pt` held text such as `"c(9, 9)"` and `"Total"`. The
same holds for `.by = pt, .grouping = rollup(g, geometry)`, and on
tibble-backed sf. The
probe file `tools/hunt/sf-margin-label-probes.R` held no `.by` shape on that
date, so its sweep did not count these calls.
