# A summary that reads a grouping key outside an aggregate (#1930). The native
# adapter's one `GROUP BY GROUPING SETS` select list gives such a read the
# group's key where the set holds it and NULL where it omits it, and the
# portable `UNION ALL` adapter is brought to that: the same call on the same
# connection returns the same rows whichever adapter the options select.
# `.duplicates = "keep"` with `.id` selects the portable adapter on DuckDB, so
# the native rows are the reference and the portable rows are what is asserted.

key_read_input <- function() {
  data.frame(
    k = c("p", "q", "p", "q", "p"),
    d = c(10L, 9L, NA, 9L, 2L),
    g = c("a", "b", "a", NA, "b"),
    v = c(1L, 2L, 4L, 8L, 16L)
  )
}

# The first formal is `.source` because a summary named `s` would otherwise
# partially match `source`. The rows of a portable-adapter query, with the native rows of the same call
# for comparison. Dropping a duplicate set and keeping one differ only in the
# adapter, because the plan holds no duplicate set.
key_read_rows <- function(.source, ..., .by = NULL, .grouping) {
  summaries <- rlang::enquos(...)
  by <- rlang::enquo(.by)
  grouping <- rlang::enquo(.grouping)
  run <- function(...) {
    summarize_with_margins(
      .source, !!!summaries, .by = !!by, .grouping = !!grouping,
      .id = "sid", ...
    )
  }
  list(
    native = collected_row_bag(run()),
    portable = collected_row_bag(run(.duplicates = "keep"))
  )
}

expect_key_reads_agree <- function(.source, ..., .by = NULL, .grouping) {
  rows <- key_read_rows(
    .source, ..., .by = !!rlang::enquo(.by), .grouping = !!rlang::enquo(.grouping)
  )
  expect_identical(rows$portable, rows$native)
  invisible(rows)
}

test_that("a fixed key read outside an aggregate agrees across adapters on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  rows <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = paste0(k, "!"),
    .by = k, .grouping = rollup(g)
  )
  expect_identical(rows$portable$x, paste0(rows$portable$k, "!"))
  # Beside a helper, which is what switches this call to the portable adapter
  # without any option.
  helper <- summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = paste0(k, "!"),
    h = sum(grouping_bit(g) * v, na.rm = TRUE),
    .by = k, .grouping = rollup(g)
  )
  expect_identical(collected_row_bag(helper)$x, rows$portable$x)
})

test_that("a dimension read outside an aggregate is NA where the set omits it on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  rows <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = d * 2L, .grouping = rollup(d, g)
  )
  expect_identical(rows$portable$x[rows$portable$d %in% "Total"], NA_integer_)
  by_g <- expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = g, .grouping = rollup(d, g)
  )$portable
  expect_identical(unique(by_g$x[by_g$g %in% "Total"]), NA_character_)
  expect_key_reads_agree(
    source, s = sum(v, na.rm = TRUE), x = sum(v, na.rm = TRUE) + d,
    .grouping = rollup(d, g)
  )
})

test_that("a read inside an aggregate keeps the source column on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  rows <- expect_key_reads_agree(
    source, s = sum(v * d, na.rm = TRUE), .grouping = rollup(d, g)
  )
  # The Grand total sums the source rows, whichever set a row stands for.
  expect_equal(
    as.numeric(rows$portable$s[rows$portable$d %in% "Total"]),
    sum(key_read_input()$v * key_read_input()$d, na.rm = TRUE)
  )
})

test_that("a single set reads its grouped columns on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  result <- collected_row_bag(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = d * 2L,
    .grouping = grouping_set(c(d, g)), .id = "sid", .duplicates = "keep"
  ))
  expect_identical(result$x, as.integer(result$d) * 2L)
})

test_that("SQLite reads a key as the native adapters do", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, key_read_input(), "key_reads")

  fixed <- collected_row_bag(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = paste0(k, "!"),
    h = sum(grouping_bit(g) * v, na.rm = TRUE),
    .by = k, .grouping = rollup(g), .id = "sid"
  ))
  expect_identical(fixed$x, paste0(fixed$k, "!"))

  omitted <- collected_row_bag(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = d * 2L, y = g,
    .grouping = rollup(d, g), .id = "sid"
  ))
  # SQLite returns an arbitrary row's value for an ungrouped column, so only
  # the set that omits `d` decides what the Grand total's `x` is.
  expect_identical(omitted$x[omitted$d %in% "Total"], NA_integer_)
  expect_identical(unique(omitted$y[omitted$g %in% "Total"]), NA_character_)
  expect_identical(
    omitted$x[omitted$g %in% "a" & omitted$d %in% "10"], 20L
  )
})

test_that("the portable adapter's key read renders the held key or NULL", {
  source <- dbplyr::lazy_frame(
    k = "p", d = 1L, g = "a", v = 1, con = dbplyr::simulate_postgres()
  )
  query <- summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), x = d * 2L, y = sum(v * d, na.rm = TRUE),
    .grouping = rollup(d), .id = "sid", .duplicates = "keep"
  )
  sql <- as.character(dbplyr::sql_render(query))
  # The set holding `d` reads the grouped copy and the set omitting it a typed NULL;
  # the aggregate reads the source column in both.
  expect_match(sql, '"..marginplyr_key_1" * 2 AS "x"', fixed = TRUE)
  expect_match(sql, '"..marginplyr_type") * 2 AS "x"', fixed = TRUE)
  expect_match(sql, 'SUM("v" * "d") AS "y"', fixed = TRUE)
  expect_false(grepl('"d" * 2', sql, fixed = TRUE))
})
