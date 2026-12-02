# A typed read of a dynamic DuckDB PIVOT inside a transaction the caller
# holds. DuckDB 2.0 invalidates a transaction on the parser error that
# identifies the PIVOT, so these tests hold on every installed duckdb version
# only when that statement is not sent on the caller's connection (#1881).

duckdb_pivot_fixture <- function(env = parent.frame(), ...) {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection(...)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  if (!isTRUE(list(...)$read_only)) {
    pivot_fixture_tables(con)
  }
  con
}

pivot_fixture_tables <- function(con) {
  DBI::dbWriteTable(con, "t", data.frame(
    g = c("a", "b", "a", "b"), h = c("x", "x", "y", "y"),
    v = c(1, 2, 3, 4)
  ))
  DBI::dbWriteTable(con, "pivot_notes", data.frame(g = c("a", "b"), v = 1:2))
  DBI::dbExecute(con, "CREATE TABLE marker (k INTEGER)")
}

dynamic_pivot <- function(con) {
  dplyr::tbl(con, dbplyr::sql("PIVOT t ON h USING sum(v) GROUP BY g"))
}

# Each typed read a caller can make of the input. The symbols are columns of
# the PIVOT's result in the public data mask.
# nolint start: object_usage_linter.
typed_pivot_reads <- list(
  summarize = function(input) {
    summarize_with_margins(
      input, s = sum(x, na.rm = TRUE), .grouping = rollup(where(is.character))
    )
  },
  expand = function(input) {
    expand_with_margins(input, .grouping = rollup(where(is.character)))
  },
  inspect = function(input) {
    inspect_grouping(input, .grouping = grouping_set(where(is.numeric)))
  },
  by = function(input) {
    summarize_with_margins(
      input, s = sum(x, na.rm = TRUE), .by = where(is.character),
      .grouping = rollup(g)
    )
  }
)
# nolint end

expect_dynamic_pivot_refusal <- function(object) {
  expect_error(
    object, "Can't determine column metadata for a dynamic DuckDB PIVOT.",
    fixed = TRUE, class = "marginplyr_error"
  )
}

# The refusal's remedy. duckdb 2.0 warns "NAs introduced by coercion" on a
# native collect of a dynamic PIVOT, with or without marginplyr loaded.
collect_pivot_groups <- function(x) {
  sort(suppressWarnings(dplyr::collect(x))$g)
}

marker_count <- function(con) {
  DBI::dbGetQuery(con, "SELECT count(*) AS n FROM marker")$n
}

test_that("a refused dynamic PIVOT leaves the caller's transaction usable", {
  con <- duckdb_pivot_fixture()
  x <- dynamic_pivot(con)
  for (read in names(typed_pivot_reads)) {
    DBI::dbExecute(con, "DELETE FROM marker")
    DBI::dbBegin(con)
    DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
    expect_dynamic_pivot_refusal(typed_pivot_reads[[read]](x))
    expect_identical(DBI::dbGetQuery(con, "SELECT 1 AS z")$z, 1L, label = read)
    expect_identical(
      collect_pivot_groups(x), c("a", "b"), label = read
    )
    DBI::dbCommit(con)
    expect_identical(marker_count(con), 1, label = read)
  }
})

test_that("the refusal's remedy works inside dbWithTransaction()", {
  con <- duckdb_pivot_fixture()
  x <- dynamic_pivot(con)
  rows <- DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
    tryCatch(
      typed_pivot_reads$summarize(x),
      marginplyr_error = function(cnd) collect_pivot_groups(x)
    )
  })
  expect_identical(rows, c("a", "b"))
  expect_identical(marker_count(con), 1)
})

test_that("a dynamic PIVOT is identified on a private database", {
  con <- duckdb_pivot_fixture()
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  expect_dynamic_pivot_refusal(typed_pivot_reads$inspect(dynamic_pivot(con)))
  audit <- last_sent_queries(details = TRUE)
  expect_false("selection_proxy" %in% audit$purpose)
  probe <- audit[audit$purpose == "dynamic_pivot", ]
  expect_identical(probe$status, "errored")
  expect_identical(probe$conditions[[1L]]$handling, "handled")
  expect_match(probe$sql, "system.main.query(", fixed = TRUE)
})

test_that("a read-only database refuses the same way", {
  skip_if_suggest_absent("duckdb", "DBI")
  path <- withr::local_tempfile(fileext = ".duckdb")
  writer <- duckdb_test_connection(dbdir = path)
  pivot_fixture_tables(writer)
  DBI::dbDisconnect(writer, shutdown = TRUE)
  con <- duckdb_pivot_fixture(dbdir = path, read_only = TRUE)
  x <- dynamic_pivot(con)
  DBI::dbBegin(con)
  expect_dynamic_pivot_refusal(typed_pivot_reads$summarize(x))
  expect_identical(collect_pivot_groups(x), c("a", "b"))
  DBI::dbCommit(con)
})

test_that("other inputs read as before, and only PIVOT text opens a database", {
  con <- duckdb_pivot_fixture()
  opened <- 0L
  open <- open_private_duckdb
  local_mocked_bindings(open_private_duckdb = function() {
    opened <<- opened + 1L
    open()
  })
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  cases <- list(
    static = list(
      dplyr::tbl(con, dbplyr::sql(
        "PIVOT t ON h IN ('x', 'y') USING sum(v) GROUP BY g"
      )),
      "(x, y)", 1L
    ),
    named = list(dplyr::tbl(con, "pivot_notes"), "(v)", 1L),
    ordinary = list(dplyr::tbl(con, "t"), "(v)", 0L)
  )
  for (case in names(cases)) {
    opened <- 0L
    input <- cases[[case]]
    DBI::dbBegin(con)
    plan <- typed_pivot_reads$inspect(input[[1L]])
    expect_identical(plan$included, input[[2L]], label = case)
    expect_identical(opened, input[[3L]], label = case)
    audit <- last_sent_queries(details = TRUE)
    expect_identical(
      audit$status[audit$purpose == "selection_proxy"], "returned",
      label = case
    )
    # The empty database lacks each table these read.
    expect_identical(
      audit$status[audit$purpose == "dynamic_pivot"],
      rep("errored", input[[3L]]), label = case
    )
    expect_identical(
      audit$purpose[audit$purpose != "relation_catalog"],
      c(if (input[[3L]]) "dynamic_pivot", "selection_proxy"),
      label = case
    )
    DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
    DBI::dbCommit(con)
  }
  expect_identical(marker_count(con), 3)
})

test_that("a private database that cannot be restricted is closed", {
  con <- duckdb_pivot_fixture()
  private <- NULL
  connect <- DBI::dbConnect
  execute <- DBI::dbExecute
  local_mocked_bindings(
    dbConnect = function(drv, ...) {
      private <<- connect(drv, ...)
      private
    },
    dbExecute = function(conn, statement, ...) {
      if (identical(statement, "SET enable_external_access = false")) {
        stop("cannot restrict")
      }
      execute(conn, statement, ...)
    },
    .package = "DBI"
  )
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  expect_error(
    typed_pivot_reads$inspect(dynamic_pivot(con)), "cannot restrict",
    fixed = TRUE
  )
  expect_false(DBI::dbIsValid(private))
  expect_false(any(
    c("dynamic_pivot", "selection_proxy") %in%
      last_sent_queries(details = TRUE)$purpose
  ))
})

# DuckDB refuses a dynamic PIVOT in a view or a table macro, so no known input
# reaches the caller's read with one; the refusal there is the backstop for a
# probe that missed it.
test_that("the caller's read refuses a dynamic PIVOT the probe missed", {
  con <- duckdb_pivot_fixture()
  local_mocked_bindings(duckdb_dynamic_pivot_probe = function(query) NULL)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  expect_dynamic_pivot_refusal(typed_pivot_reads$inspect(dynamic_pivot(con)))
  audit <- last_sent_queries(details = TRUE)
  proxy <- audit[audit$purpose == "selection_proxy", ]
  expect_identical(proxy$status, "errored")
  expect_identical(proxy$conditions[[1L]]$handling, "handled")
})
