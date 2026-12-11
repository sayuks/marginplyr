test_that("a sql() fragment naming a Boolean-word column is refused", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, data.frame(
    g = c("a", "a", "b", "b"), v = 1:4, `TRUE` = c(10L, 20L, 30L, 40L),
    check.names = FALSE
  ), "boolean_fragment")
  inputs <- list(
    table = source,
    filter = dplyr::filter(source, v > 1L),
    select = dplyr::select(source, `TRUE`, g, v)
  )
  fragments <- c('"TRUE"', "TRUE", "`TRUE`", "[true]", 'SUM("TRUE")',
                 '"v" + "TRUE"')
  build <- function(input, fragment, grouping, sort, share) {
    testthat::local_mocked_bindings(
      dbSendQuery = function(...) stop("unexpected query"),
      .package = "DBI"
    )
    summary <- if (startsWith(fragment, "SUM")) {
      rlang::quo(dbplyr::sql(!!fragment))
    } else {
      rlang::quo(sum(dbplyr::sql(!!fragment)))
    }
    if (share) {
      summarize_with_margins(
        input, s = !!summary, p = share_of_total(s), .grouping = grouping,
        .sort = sort, .check_share_source = FALSE
      )
    } else {
      summarize_with_margins(input, s = !!summary, .grouping = grouping,
                             .sort = sort)
    }
  }
  for (input in inputs) {
    for (fragment in fragments) {
      # A Total share needs the Grand total set `rollup()` produces.
      plans <- list(list(grouping_set(g), FALSE), list(rollup(g), FALSE),
                    list(rollup(g), TRUE))
      for (plan in plans) {
        for (sort in c("none", "first", "last")) {
          expect_error(
            build(input, fragment, plan[[1L]], sort, plan[[2L]]),
            class = "marginplyr_sqlite_boolean_fragment"
          )
        }
      }
    }
  }
  expect_snapshot(
    summarize_with_margins(source, s = sum(dbplyr::sql('"TRUE"')),
                           .grouping = rollup(g)),
    error = TRUE
  )
})

test_that("a sql() fragment not naming a Boolean-word column still runs", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  data <- data.frame(
    g = c("a", "a", "b", "b"), v = 1:4, `TRUE` = c(10L, 20L, 30L, 40L),
    TRUEISH = c(5L, 6L, 7L, 8L), true_x = c(1L, 1L, 2L, 2L),
    check.names = FALSE
  )
  source <- dplyr::copy_to(con, data, "boolean_fragment_kept")
  plain <- dplyr::copy_to(con, data[c("g", "v")], "boolean_fragment_plain")
  margin <- function(input, summary) {
    dplyr::collect(summarize_with_margins(
      input, s = !!summary, .grouping = rollup(g), .sort = "last"
    ))[["s"]]
  }
  # Native dbplyr per-grain summaries on the same connection.
  native <- function(input, summary) {
    grouped <- dplyr::collect(dplyr::arrange(
      dplyr::summarise(input, s = !!summary, .by = g), g
    ))[["s"]]
    c(grouped, dplyr::collect(dplyr::summarise(input, s = !!summary))[["s"]])
  }
  summaries <- list(
    rlang::quo(sum(dbplyr::sql('"v"'))),
    rlang::quo(max(dbplyr::sql("'TRUE'"))),
    rlang::quo(sum(dbplyr::sql('"TRUEISH"'))),
    rlang::quo(sum(dbplyr::sql('"true_x"'))),
    rlang::quo(sum(`TRUE`)),
    rlang::quo(sum(.data$`TRUE`)),
    rlang::quo(sum(.data[["TRUE"]]))
  )
  for (summary in summaries) {
    expect_identical(margin(source, summary), native(source, summary))
  }
  expect_identical(margin(source, rlang::quo(sum(`TRUE`))), c(30L, 70L, 100L))
  literal <- rlang::quo(sum(dbplyr::sql("CASE WHEN TRUE THEN v END")))
  expect_identical(margin(plain, literal), native(plain, literal))

  # A grouping column read inside `sql()` stays left to the database.
  expect_no_error(summarize_with_margins(
    source, s = max(dbplyr::sql('"TRUE"')), .grouping = rollup(`TRUE`)
  ))
  expect_no_error(summarize_with_margins(
    source, s = max(dbplyr::sql('"TRUE"')), .by = `TRUE`,
    .grouping = rollup(g)
  ))
})

test_that("DuckDB reads a sql() fragment naming a Boolean-word column", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, data.frame(
    g = c("a", "a", "b", "b"), `TRUE` = c(10L, 20L, 30L, 40L),
    check.names = FALSE
  ), "boolean_fragment_duckdb")
  result <- dplyr::collect(summarize_with_margins(
    source, s = sum(dbplyr::sql('"TRUE"')), .grouping = rollup(g),
    .sort = "last"
  ))
  expect_equal(result[["s"]], c(30, 70, 100))
})
