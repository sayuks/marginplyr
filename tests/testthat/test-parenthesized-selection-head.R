# A selection helper whose head the caller parenthesized keeps that pair once
# its head is qualified, and the pair takes it off the static expansion each
# consumer gives an unparenthesized helper (#2024). Native `dplyr::summarise()`
# then refuses every case here at each grain, so the expected outcome is that
# refusal; on a local data frame the expected values are native's.

selection_head_input <- function() {
  data.frame(g = c("a", "a", "b"), v = c(1, 2, 4), w = c(10, 20, 40))
}

# A bare head is written by a caller who attached dplyr, so each case is a
# quosure whose environment binds these helpers as that caller's does. dtplyr
# evaluates in the environment `lazy_dt()` was called from rather than the
# quosure's, so its input is created here too.
selection_head_env <- list2env(
  mget(c("across", "if_all", "if_any", "pick"), asNamespace("dplyr")),
  parent = environment()
)

selection_head_cases <- lapply(list(
  pick = rlang::exprs(s = nrow((dplyr::pick)(v))),
  bare_pick = rlang::exprs(s = nrow((pick)(v))),
  if_any = rlang::exprs(s = sum((dplyr::if_any)(c(v, w), ~ .x > 1))),
  bare_if_any = rlang::exprs(s = sum((if_any)(c(v, w), ~ .x > 1))),
  if_all = rlang::exprs(s = sum((dplyr::if_all)(c(v, w), ~ .x > 1))),
  bare_if_all = rlang::exprs(s = sum((if_all)(c(v, w), ~ .x > 1))),
  pick_column = rlang::exprs(s = sum((dplyr::pick)(v)$v)),
  bare_pick_column = rlang::exprs(s = sum((pick)(v)$v)),
  doubled = rlang::exprs(s = sum(((dplyr::if_any))(c(v, w), ~ .x > 1))),
  lambda = rlang::exprs(across(
    c(v, w), ~ sum((dplyr::if_any)(c(v, w), ~ .x > 1))
  )),
  if_else = rlang::exprs(
    s = sum(dplyr::if_else((dplyr::if_all)(c(v, w), ~ .x > 1), 1, 0))
  )
), function(dots) lapply(dots, rlang::new_quosure, env = selection_head_env))

selection_head_refusal <- "Must only be used inside data-masking verbs"

# The Margin call under `.by` and under `rollup()` on both adapters.
selection_head_queries <- function(source, cases) {
  list(
    default = function() {
      summarize_with_margins(
        source, !!!cases, .grouping = rollup(dplyr::all_of("g"))
      )
    },
    portable = function() {
      summarize_with_margins(
        source, !!!cases, .grouping = rollup(dplyr::all_of("g")),
        .duplicates = "keep", .id = "set"
      )
    },
    by = function() {
      summarize_with_margins(source, !!!cases, .by = dplyr::all_of("g"))
    }
  )
}

expect_native_selection_head_refusal <- function(source, cases, label) {
  expect_error(
    dplyr::collect(dplyr::summarise(
      source, !!!cases, .by = dplyr::all_of("g")
    )),
    selection_head_refusal, info = label
  )
  expect_error(
    dplyr::collect(dplyr::summarise(source, !!!cases)),
    selection_head_refusal, info = label
  )
  queries <- selection_head_queries(source, cases)
  for (adapter in names(queries)) {
    expect_error(
      dplyr::collect(queries[[adapter]]()),
      selection_head_refusal, info = paste(label, adapter)
    )
  }
}

expect_native_selection_head_refusals <- function(source, omit = character()) {
  for (name in setdiff(names(selection_head_cases), omit)) {
    expect_native_selection_head_refusal(
      source, selection_head_cases[[name]], name
    )
  }
}

test_that("DuckDB refuses a parenthesized helper head as native does", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, selection_head_input(), "selection_head")
  expect_native_selection_head_refusals(source)
})

test_that("SQLite refuses a parenthesized helper head as native does", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, selection_head_input(), "selection_head")
  expect_native_selection_head_refusals(source)
})

test_that("dtplyr refuses a parenthesized helper head as native does", {
  skip_if_suggest_absent("dtplyr")
  # Native dtplyr refuses the lambda case with an error of its own, that `w`
  # refers to a variable created earlier in the summary.
  expect_native_selection_head_refusals(
    eval(quote(dtplyr::lazy_dt(selection_head_input())), selection_head_env),
    omit = "lambda"
  )
})

# The part of the summary outside the share or the Grouping helper is one
# native refuses, so the Margin call refuses it too.
test_that("a parenthesized helper head is refused beside a share", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, selection_head_input(), "selection_head")
  expect_error(
    dplyr::collect(summarize_with_margins(
      source,
      s = sum((dplyr::if_any)(c(v, w), ~ .x > 1)),
      sh = share_of_total(s),
      .grouping = rollup(g)
    )),
    selection_head_refusal
  )
})

test_that("dtplyr refuses a parenthesized helper head beside grouping_id()", {
  skip_if_suggest_absent("dtplyr")
  expect_error(
    dplyr::collect(summarize_with_margins(
      dtplyr::lazy_dt(selection_head_input()),
      s = nrow((dplyr::pick)(v)) + grouping_id(),
      .grouping = rollup(g)
    )),
    selection_head_refusal
  )
})

# On a local data frame the helpers run in a data mask either way, so the pair
# changes nothing and native returns these.
test_that("a local parenthesized helper head returns native's values", {
  source <- selection_head_input()
  for (name in names(selection_head_cases)) {
    cases <- selection_head_cases[[name]]
    by_g <- dplyr::summarise(source, !!!cases, .by = dplyr::all_of("g"))
    expected <- rbind(
      as.data.frame(by_g[order(by_g$g), , drop = FALSE]),
      cbind(g = "Total", as.data.frame(dplyr::summarise(source, !!!cases)))
    )
    rownames(expected) <- NULL
    queries <- selection_head_queries(source, cases)
    for (adapter in names(queries)) {
      result <- as.data.frame(queries[[adapter]]())
      result <- result[order(result$g == "Total", result$g), , drop = FALSE]
      rownames(result) <- NULL
      rows <- if (adapter == "by") expected$g != "Total" else TRUE
      expect_equal(
        result[names(expected)], expected[rows, , drop = FALSE],
        info = paste(name, adapter)
      )
    }
  }
})
