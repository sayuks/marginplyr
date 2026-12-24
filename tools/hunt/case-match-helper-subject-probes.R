# Probes for `regression-sweep.R`: a Grouping helper as the subject of
# `case_match()` (#1973), beside the helper in every other position, on
# DuckDB, PostgreSQL, SQLite, a local data frame, dtplyr and Arrow.
#
# PostgreSQL is reached through the libpq environment variables (`PGHOST`,
# `PGPORT`, `PGUSER`, `PGDATABASE`); without a server its probes fail alike
# in both builds.
# `context` reports whether that connection succeeded, so a kept result is
# reused only for a run that did the same.
#
# `rows` is the collected Margin rows of one adapter over `rollup(a, b)`:
# `native` is the default adapter, `portable` the same call with `.id` and
# `.duplicates = "keep"`. `render` is the rendered query of an SQL input
# whether or not it collects. An `oracle` probe stops unless the input's rows
# equal the local data frame's, which computes each helper on the documented
# mask, so an agreement shows as a repair or not at all.
suppressMessages(library(dplyr))

data <- data.frame(a = c("x", "x", "y", "y"), b = c("p", "q", "p", "q"),
                   v = c(1, 2, 3, 4))
duck <- DBI::dbConnect(duckdb::duckdb())
lite <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(duck, "d", data)
DBI::dbWriteTable(lite, "d", data)
pg <- tryCatch({
  con <- DBI::dbConnect(RPostgres::Postgres())
  DBI::dbWriteTable(con, "case_match_helper_d", data, temporary = TRUE)
  con
}, error = function(cnd) cnd)
context <- c(postgres = !inherits(pg, "error"))

inputs <- list(
  duckdb = function() tbl(duck, "d"),
  postgres = function() {
    if (inherits(pg, "error")) stop(pg)
    tbl(pg, "case_match_helper_d")
  },
  sqlite = function() tbl(lite, "d"),
  local = function() data,
  dtplyr = function() dtplyr::lazy_dt(data),
  arrow = function() arrow::arrow_table(data)
)
sql_inputs <- c("duckdb", "postgres", "sqlite")

cases <- rlang::exprs(
  bit = case_match(grouping_bit(a), 0L ~ "kept", 1L ~ "omitted"),
  bit_named = case_match(.x = grouping_bit(a), 0L ~ "kept", 1L ~ "omitted"),
  bit_named_last = case_match(0L ~ "kept", 1L ~ "omitted",
                              .x = grouping_bit(b)),
  id = case_match(grouping_id(), 0L ~ "detail", .default = "margin"),
  id_ab = case_match(grouping_id(a, b), 0L ~ "both", 1L ~ "a",
                     3L ~ "none"),
  parenthesized = case_match((grouping_bit(a)), 0L ~ "kept", 1L ~ "omitted"),
  doubled = case_match(
    # jarl-ignore unnecessary_parentheses: Redundant pairs are the input.
    ((grouping_id(a, b))), 3L ~ "none", .default = "some"
  ),
  named_parenthesized = case_match(.x = (grouping_bit(b)), 0L ~ "kept",
                                   1L ~ "omitted"),
  outer_positional = (case_match(grouping_bit(a), 0L ~ "kept",
                                 1L ~ "omitted")),
  outer_named_last = (case_match(0L ~ "kept", 1L ~ "omitted",
                                 .x = grouping_bit(b))),
  outer_doubled = (
    # jarl-ignore unnecessary_parentheses: Redundant pairs are the input.
    (case_match(0L ~ "kept", 1L ~ "omitted", .x = grouping_bit(b)))
  ),
  outer_qualified = (dplyr::case_match(0L ~ "kept", 1L ~ "omitted",
                                       .x = marginplyr::grouping_bit(b))),
  outer_operand = 2L * (case_match(grouping_bit(a), 0L ~ 1L, 1L ~ 5L)),
  qualified = dplyr::case_match(marginplyr::grouping_bit(a), 0L ~ "kept",
                                1L ~ "omitted"),
  default_too = case_match(grouping_bit(b), 1L ~ "omitted",
                           .default = as.character(grouping_bit(b))),
  under_scalar = paste0(case_match(grouping_bit(b), 0L ~ "k", 1L ~ "o"), "!"),
  under_aggregate = max(v * case_match(grouping_bit(b), 0L ~ 1, 1L ~ -1)),
  across_lambda = across(v, ~ case_match(grouping_bit(b), 0L ~ "kept",
                                         1L ~ "omitted")),
  bare = grouping_bit(a),
  bare_id = grouping_id(a, b),
  arithmetic = grouping_bit(a) * 2L + grouping_bit(b),
  in_aggregate = sum(v * grouping_bit(b)),
  arm_right = case_match(as.integer(grouping_bit(a)), 0L ~ grouping_bit(b),
                         .default = 9L),
  in_default = case_match(as.integer(grouping_bit(a)), 1L ~ 9L,
                          .default = grouping_id(a, b)),
  wrapped_subject = case_match(as.integer(grouping_bit(a)), 0L ~ "kept",
                               1L ~ "omitted"),
  helper_in_subject_call = case_match(grouping_bit(a) + 0L, 0L ~ "kept",
                                      1L ~ "omitted"),
  case_when = case_when(grouping_bit(a) == 1L ~ "omitted", .default = "kept"),
  key_subject = case_match(a, "x" ~ "ex", "y" ~ "why", .default = "total"),
  named_last_no_helper = case_match(4 ~ "four", .default = "other",
                                    .x = max(v)),
  outer_named_last_no_helper = (case_match(4 ~ "four", .default = "other",
                                           .x = max(v))),
  outer_between_no_helper = (case_match(0L ~ "k", .x = max(v),
                                        .default = "o")),
  literal_subject = case_match(1L, 1L ~ "one", .default = "other"),
  literal_subject_beside = case_match(1L, 1L ~ "one", .default = "other") ==
    as.character(grouping_bit(a)),
  injected = case_match(!!rlang::quo(grouping_bit(a)), 0L ~ "kept",
                        1L ~ "omitted"),
  injected_named = case_match(.x = !!rlang::quo(grouping_bit(b)), 0L ~ "kept",
                              1L ~ "omitted"),
  injected_named_last = case_match(0L ~ "kept", 1L ~ "omitted",
                                   .x = !!rlang::quo(grouping_bit(b))),
  outer_injected = (case_match(!!rlang::quo(grouping_bit(a)), 0L ~ "kept",
                               1L ~ "omitted")),
  injected_nested = case_match(!!rlang::quo(!!rlang::quo(grouping_id(a, b))),
                               3L ~ "none", .default = "some"),
  injected_wrapped = case_match(!!rlang::quo(as.integer(grouping_bit(a))),
                                0L ~ "kept", 1L ~ "omitted"),
  injected_no_helper = case_match(!!rlang::quo(max(v)), 4 ~ "four",
                                  .default = "other"),
  injected_literal = case_match(!!rlang::quo(1L), 1L ~ "one",
                                .default = "other")
)

margin <- function(input, case, mode) {
  dots <- list(tot = quote(sum(v)), r = cases[[case]])
  if (identical(case, "across_lambda")) names(dots)[[2L]] <- ""
  # `a` and `b` are NSE column names evaluated by `summarize_with_margins()`.
  # nolint start: object_usage_linter.
  switch(
    mode,
    native = summarize_with_margins(input, !!!dots, .grouping = rollup(a, b),
                                    .margin_label = NULL),
    portable = summarize_with_margins(input, !!!dots, .grouping = rollup(a, b),
                                      .margin_label = NULL, .id = "set",
                                      .duplicates = "keep")
  )
  # nolint end
}

# Rows in a fixed order with the set id dropped, and each column a plain
# vector, so two inputs returning the same values in another order or class
# agree.
ordered <- function(rows) {
  rows <- as.data.frame(collect(rows))
  rows$set <- NULL
  rows[] <- lapply(rows, function(column) {
    if (inherits(column, "integer64")) as.numeric(column) else as.vector(column)
  })
  rows <- rows[do.call(order, c(unname(as.list(rows)), na.last = TRUE)), ,
               drop = FALSE]
  rownames(rows) <- NULL
  rows
}

# `code`'s value, or its error as a value, which `kept()` raises again.
attempt <- function(code) tryCatch(code, error = identity)
kept <- function(value) {
  if (inherits(value, "error")) stop(value)
  value
}

# One call, made and collected once for the outputs that read it.
call_group <- function(input, case, mode) {
  force(input)
  force(case)
  force(mode)
  outputs <- list(
    rows = function(call) kept(call$rows),
    oracle = function(call) {
      actual <- kept(call$rows)
      expected <- ordered(margin(data, case, mode))
      if (!isTRUE(all.equal(actual, expected, check.attributes = FALSE))) {
        stop("differs from the local data frame", call. = FALSE)
      }
      TRUE
    },
    render = function(call) as.character(dbplyr::sql_render(kept(call$built)))
  )
  outputs <- outputs[c(TRUE, input != "local", input %in% sql_inputs)]
  names(outputs) <- paste(input, case, mode, names(outputs), sep = "|")
  list(
    setup = function() {
      built <- attempt(margin(inputs[[input]](), case, mode))
      list(built = built, rows = attempt(ordered(kept(built))))
    },
    outputs = outputs
  )
}

probe_groups <- list()
for (input in names(inputs)) {
  for (case in names(cases)) {
    for (mode in c("native", "portable")) {
      probe_groups <- c(probe_groups, list(call_group(input, case, mode)))
    }
  }
}
