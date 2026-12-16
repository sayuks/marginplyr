# Probes for `regression-sweep.R`: a summary whose call head the caller wrote
# parenthesized, `(base::as.integer)(2.7)` or a selection helper's
# `(dplyr::if_any)(...)` (#2024), beside the parenthesized shapes earlier
# decisions fixed (#1970, #1582, #1602, #1826), on DuckDB, SQLite, a local
# data frame, dtplyr and Arrow.
#
# `rows` is the collected Margin rows of one adapter: `rollup` is
# `rollup(g)` on the default adapter, `portable` the same call with `.id` and
# `.duplicates = "keep"`, and `by` `.by = g` alone. A `native` probe stops
# unless that call agrees with `dplyr::summarise()` on the same input at each
# grain, both returning the same rows or both failing, so an agreement shows
# as a repair or not at all.
suppressMessages(library(dplyr))

data <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4), w = c(10, 20, 40))
duck <- DBI::dbConnect(duckdb::duckdb())
lite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(duck, "d", data)
DBI::dbWriteTable(lite, "d", data)

inputs <- list(
  duckdb = function() tbl(duck, "d"),
  sqlite = function() tbl(lite, "d"),
  local = function() data,
  dtplyr = function() dtplyr::lazy_dt(data),
  arrow = function() arrow::arrow_table(data)
)

# Each case is the summary's arguments. `native = FALSE` marks one with no
# `dplyr::summarise()` counterpart, a Grouping helper or a share.
`%>%` <- magrittr::`%>%`
case <- function(..., native = TRUE) {
  list(dots = rlang::quos(...), native = native)
}
cases <- list(
  as_integer = case(s = sum(v, na.rm = TRUE) + (base::as.integer)(2.7)),
  round = case(s = sum(v, na.rm = TRUE) + (base::round)(2.5)),
  max = case(s = sum(v, na.rm = TRUE) + (base::max)(1, 2)),
  trunc = case(s = sum(v, na.rm = TRUE) * (base::trunc)(-2.5)),
  internal = case(s = sum(v, na.rm = TRUE) + (base:::as.integer)(2.7)),
  doubled = case(s = sum(v, na.rm = TRUE) + ((base::as.integer))(2.7)),
  share = case(
    s = sum(v, na.rm = TRUE) + (base::as.integer)(2.7),
    sh = share_of_total(s), native = FALSE
  ),
  sum_head = case(s = (base::sum)(v, na.rm = TRUE)),
  n_head = case(s = (dplyr::n)()),
  bare_round = case(s = sum(v, na.rm = TRUE) + (round)(2.5)),
  unparenthesized = case(s = sum(v, na.rm = TRUE) + base::as.integer(2.7)),
  literal_head = case(s = (function(x) sum(x, na.rm = TRUE))(v)),
  infix_sub = case(s = sum(w, na.rm = TRUE) - (sum(v, na.rm = TRUE) - 1)),
  infix_and = case(s = sum(if_else(g == "a" & (v > 1 | w > 30), w, 0),
                           na.rm = TRUE)),
  # Magrittr `%>%` is required here to probe parenthesized pipe RHS syntax.
  # nolint start: pipe_consistency_linter.
  pipe_exported = case(s = v %>% (base::sum)),
  pipe_literal = case(s = v %>% (function(x) sum(x))),
  # nolint end
  across_head = case((dplyr::across)(c(v, w), ~ sum(.x, na.rm = TRUE))),
  across_fns_list = case(across(c(v, w), (list(a = ~ sum(.x, na.rm = TRUE))))),
  across_fns_qualified = case(across(c(v, w), (base::sum),
                                     .names = "s_{.col}")),
  across_lambda_head = case(across(
    c(v, w), ~ sum(.x, na.rm = TRUE) + (base::as.integer)(2.7)
  )),
  grouping_id_head = case(
    s = sum(v, na.rm = TRUE) + (marginplyr::grouping_id)(), native = FALSE
  ),
  share_head = case(
    s = sum(v, na.rm = TRUE), sh = (marginplyr::share_of_total)(s),
    native = FALSE
  ),
  pick_head = case(s = nrow((dplyr::pick)(v))),
  bare_pick_head = case(s = nrow((pick)(v))),
  if_any_head = case(s = sum((dplyr::if_any)(c(v, w), ~ .x > 1))),
  bare_if_any_head = case(s = sum((if_any)(c(v, w), ~ .x > 1))),
  if_all_head = case(s = sum((dplyr::if_all)(c(v, w), ~ .x > 1))),
  bare_if_all_head = case(s = sum((if_all)(c(v, w), ~ .x > 1))),
  pick_column_head = case(s = sum((dplyr::pick)(v)$v)),
  bare_pick_column_head = case(s = sum((pick)(v)$v)),
  doubled_if_any_head = case(s = sum(((dplyr::if_any))(c(v, w), ~ .x > 1))),
  lambda_if_any_head = case(across(
    c(v, w), ~ sum((dplyr::if_any)(c(v, w), ~ .x > 1))
  )),
  if_else_if_all_head = case(
    s = sum(if_else((dplyr::if_all)(c(v, w), ~ .x > 1), 1, 0))
  ),
  c_across_head = case(s = sum((dplyr::c_across)(c(v, w)))),
  bare_across_head = case((across)(c(v, w), ~ sum(.x, na.rm = TRUE))),
  nested_across_head = case(n = ncol((across)(c(v, w), sum))),
  share_if_any_head = case(
    s = sum((dplyr::if_any)(c(v, w), ~ .x > 1)), sh = share_of_total(s),
    native = FALSE
  ),
  grouping_id_pick_head = case(
    s = nrow((dplyr::pick)(v)) + grouping_id(), native = FALSE
  ),
  n_distinct_head = case(s = (dplyr::n_distinct)(v)),
  first_head = case(s = (dplyr::first)(v)),
  cur_group_id_head = case(s = (dplyr::cur_group_id)()),
  row_number_head = case(s = max((dplyr::row_number)())),
  inline_share = case(
    sh = share_of_total(sum(v, na.rm = TRUE) + (base::as.integer)(2.7)),
    native = FALSE
  ),
  beside_grouping_id = case(
    s = sum(v, na.rm = TRUE) + (base::as.integer)(2.7) + grouping_id(),
    native = FALSE
  ),
  beside_key = case(s = paste0(g, (base::as.integer)(2.7)), native = FALSE)
)

# Rows with the Grand total last and the groups in order.
ordered <- function(rows) {
  rows <- as.data.frame(collect(rows))
  rows$set <- NULL
  rows <- rows[order(rows$g == "Total", rows$g), , drop = FALSE]
  rownames(rows) <- NULL
  rows
}

margin <- function(input, dots, mode) {
  # `g` is an NSE column name evaluated by `summarize_with_margins()`.
  # nolint start: object_usage_linter.
  switch(
    mode,
    rollup = summarize_with_margins(input, !!!dots, .grouping = rollup(g),
                                    .sort = "last"),
    portable = summarize_with_margins(input, !!!dots, .grouping = rollup(g),
                                      .sort = "last", .id = "set",
                                      .duplicates = "keep"),
    by = summarize_with_margins(input, !!!dots, .by = g)
  )
  # nolint end
}

# `dplyr::summarise()` at the grains `mode` returns.
native_rows <- function(input, dots, mode) {
  # `g` is an NSE column name evaluated by `dplyr::summarise()`.
  # nolint next: object_usage_linter.
  by_g <- ordered(summarise(input, !!!dots, .by = g))
  if (mode == "by") {
    return(by_g)
  }
  grand <- as.data.frame(collect(summarise(input, !!!dots)))
  ordered(rbind(by_g, cbind(g = "Total", grand)))
}

outcome <- function(code) {
  tryCatch(code, error = function(cnd) cnd)
}

probe_for <- function(input, name, mode, output) {
  force(input)
  force(name)
  force(mode)
  force(output)
  dots <- cases[[name]]$dots
  switch(
    output,
    rows = function() ordered(margin(inputs[[input]](), dots, mode)),
    native = function() {
      actual <- outcome(ordered(margin(inputs[[input]](), dots, mode)))
      expected <- outcome(native_rows(inputs[[input]](), dots, mode))
      agree <- if (inherits(expected, "error")) {
        inherits(actual, "error")
      } else {
        !inherits(actual, "error") && isTRUE(all.equal(actual, expected))
      }
      if (!agree) {
        stop("differs from dplyr::summarise()", call. = FALSE)
      }
      TRUE
    }
  )
}

probes <- list()
for (input in names(inputs)) {
  for (name in names(cases)) {
    for (mode in c("rollup", "portable", "by")) {
      outputs <- if (cases[[name]]$native) c("rows", "native") else "rows"
      for (output in outputs) {
        probes[[paste(input, name, mode, output, sep = "|")]] <-
          probe_for(input, name, mode, output)
      }
    }
  }
}
