# dbplyr evaluates a call whose head is a parenthesized `pkg::fn` in R and
# translates the unparenthesized spelling to SQL, so a Margin summary keeps the
# caller's pair in the call-head position and returns what
# `dplyr::summarise()` returns at each grain (#1970). Expected values are
# native summaries over the same table, never another marginplyr path.

call_head_input <- function() {
  data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
}

# The native summary at `(g)` followed by the Grand total row, which is what
# `rollup(g)` returns at its two grains.
native_call_head_rollup <- function(source, cases) {
  by_g <- dplyr::collect(dplyr::summarise(
    source, !!!cases, .by = dplyr::all_of("g")
  ))
  grand <- dplyr::collect(dplyr::summarise(source, !!!cases))
  rows <- rbind(
    as.data.frame(by_g[order(by_g$g), , drop = FALSE]),
    cbind(g = "Total", as.data.frame(grand))
  )
  rownames(rows) <- NULL
  rows
}

call_head_rows <- function(query, columns) {
  result <- as.data.frame(dplyr::collect(query))
  result <- result[order(result$g == "Total", result$g), , drop = FALSE]
  rownames(result) <- NULL
  result[c("g", columns)]
}

expect_native_call_head <- function(source, cases) {
  expected <- native_call_head_rollup(source, cases)
  queries <- list(
    default = summarize_with_margins(
      source, !!!cases, .grouping = rollup(dplyr::all_of("g"))
    ),
    portable = summarize_with_margins(
      source, !!!cases, .grouping = rollup(dplyr::all_of("g")),
      .duplicates = "keep", .id = "set"
    ),
    by = summarize_with_margins(source, !!!cases, .by = dplyr::all_of("g"))
  )
  for (adapter in c("default", "portable")) {
    expect_equal(
      call_head_rows(queries[[adapter]], names(cases)), expected, info = adapter
    )
  }
  expect_equal(
    call_head_rows(queries$by, names(cases)), expected[expected$g != "Total", ]
  )
}

call_head_cases <- rlang::exprs(
  as_integer = sum(v, na.rm = TRUE) + (base::as.integer)(2.7),
  round = sum(v, na.rm = TRUE) + (base::round)(2.5),
  max = sum(v, na.rm = TRUE) + (base::max)(1, 2),
  trunc = sum(v, na.rm = TRUE) * (base::trunc)(-2.5)
)

test_that("DuckDB evaluates a parenthesized qualified head as native does", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, call_head_input(), "call_head_input")
  expect_native_call_head(source, call_head_cases)
})

test_that("SQLite evaluates a parenthesized qualified head as native does", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, call_head_input(), "call_head_input")
  expect_native_call_head(source, call_head_cases)
})

test_that("a share divides the values native evaluation gives", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, call_head_input(), "call_head_share")
  result <- call_head_rows(summarize_with_margins(
    source,
    s = sum(v, na.rm = TRUE) + (base::as.integer)(2.7),
    sh = share_of_total(s),
    .grouping = rollup(g)
  ), c("s", "sh"))
  # Native gives 5, 6 and 9 at the two grains.
  expect_equal(result$s, c(5, 6, 9))
  expect_equal(result$sh, c(5, 6, 9) / 9)
})

# The pair keeps these heads on dbplyr's R-evaluation path, where native
# dbplyr evaluates `sum(v)` and `n()` outside any data mask.
test_that("DuckDB refuses a parenthesized aggregate head as native does", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, call_head_input(), "call_head_refusal")
  expect_error(dplyr::collect(dplyr::summarise(
    source, s = (base::sum)(v, na.rm = TRUE), .by = g
  )))
  expect_error(
    dplyr::collect(summarize_with_margins(
      source, s = (base::sum)(v, na.rm = TRUE), .grouping = rollup(g)
    )),
    "(base::sum)(v, na.rm = TRUE)", fixed = TRUE
  )
  expect_error(
    dplyr::collect(summarize_with_margins(
      source, s = (dplyr::n)(), .grouping = rollup(g)
    )),
    "Must only be used inside data-masking verbs"
  )
})

test_that("SQLite refuses a parenthesized aggregate head as native does", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, call_head_input(), "call_head_refusal")
  expect_error(
    dplyr::collect(summarize_with_margins(
      source, s = (base::sum)(v, na.rm = TRUE), .by = g
    )),
    "(base::sum)(v, na.rm = TRUE)", fixed = TRUE
  )
  expect_error(
    dplyr::collect(summarize_with_margins(
      source, s = (dplyr::n)(), .grouping = rollup(g)
    )),
    "Must only be used inside data-masking verbs"
  )
})

test_that("dtplyr refuses a parenthesized dplyr::n() head as native does", {
  skip_if_suggest_absent("dtplyr")
  source <- dtplyr::lazy_dt(call_head_input())
  expect_error(
    dplyr::collect(dplyr::summarise(source, s = (dplyr::n)(), .by = g)),
    "Must only be used inside data-masking verbs"
  )
  expect_error(
    dplyr::collect(summarize_with_margins(
      source, s = (dplyr::n)(), .grouping = rollup(g)
    )),
    "Must only be used inside data-masking verbs"
  )
})
