# A share request inside a transaction the caller holds on DuckDB. DuckDB 2.0
# invalidates a transaction on any binder error, which the dialect question
# raises by design, so these tests hold on every installed duckdb version only
# when the question is not sent on the caller's connection (#1877).

duckdb_share_probe_fixture <- function(env = parent.frame()) {
  skip_if_suggest_absent("duckdb")
  saved <- share_dialect_snapshot()
  withr::defer(restore_share_dialect_verdicts(saved), envir = env)
  empty_share_dialect_verdicts()
  con <- duckdb_test_connection()
  withr::defer(DBI::dbDisconnect(con), envir = env)
  DBI::dbWriteTable(con, "t", data.frame(
    g1 = c("a", "b", "a"), g2 = c("x", "x", "y"), v = c(1, 2, 3)
  ))
  DBI::dbExecute(con, "CREATE TABLE marker (k INTEGER)")
  con
}

# The symbols are columns and contextual-summary names in the public data mask.
# nolint start: object_usage_linter.
duckdb_total_share <- function(con) {
  dplyr::collect(summarize_with_margins(
    dplyr::tbl(con, "t"), s = sum(v), p = share_of_total(s),
    .grouping = rollup(g1, g2)
  ))
}

duckdb_parent_share <- function(con) {
  dplyr::collect(summarize_with_margins(
    dplyr::tbl(con, "t"), s = sum(v), p = share_of_parent(s),
    .grouping = rollup(g1, g2)
  ))
}
# nolint end

marker_rows <- function(con) {
  DBI::dbGetQuery(con, "SELECT count(*) AS n FROM marker")$n
}

test_that("a DuckDB share inside dbBegin() keeps the caller's transaction", {
  con <- duckdb_share_probe_fixture()
  DBI::dbBegin(con)
  DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
  result <- duckdb_total_share(con)
  expect_identical(nrow(result), 6L)
  expect_identical(marker_rows(con), 1)
  DBI::dbCommit(con)
  expect_identical(marker_rows(con), 1)
})

test_that("a DuckDB Parent share inside dbWithTransaction() keeps its work", {
  con <- duckdb_share_probe_fixture()
  result <- DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
    shares <- duckdb_parent_share(con)
    expect_identical(marker_rows(con), 1)
    shares
  })
  expect_identical(nrow(result), 6L)
  expect_identical(marker_rows(con), 1)
})

# Counts the connections opened and closed through DBI from here on, passing
# each call on to DuckDB.
count_duckdb_connections <- function(env = parent.frame()) {
  counts <- new.env(parent = emptyenv())
  counts$opened <- 0L
  counts$closed <- 0L
  connect <- DBI::dbConnect
  disconnect <- DBI::dbDisconnect
  local_mocked_bindings(
    dbConnect = function(drv, ...) {
      counts$opened <- counts$opened + 1L
      connect(drv, ...)
    },
    dbDisconnect = function(conn, ...) {
      counts$closed <- counts$closed + 1L
      disconnect(conn, ...)
    },
    .package = "DBI", .env = env
  )
  counts
}

test_that("a DuckDB dialect question closes the connection it opened", {
  con <- duckdb_share_probe_fixture()
  counts <- count_duckdb_connections()
  autocommit <- duckdb_total_share(con)
  expect_identical(c(counts$opened, counts$closed), c(1L, 1L))
  # A recorded answer opens nothing further.
  DBI::dbBegin(con)
  in_transaction <- duckdb_total_share(con)
  DBI::dbRollback(con)
  expect_identical(c(counts$opened, counts$closed), c(1L, 1L))
  expect_identical(
    dplyr::arrange(in_transaction, g1, g2),
    dplyr::arrange(autocommit, g1, g2)
  )
})

test_that("an unanswered DuckDB dialect question closes its connection", {
  con <- duckdb_share_probe_fixture()
  counts <- count_duckdb_connections()
  collect <- dplyr::collect
  local_mocked_bindings(
    collect = function(x, ...) {
      if (grepl("SELECT 1 AS z", dbplyr::sql_render(x), fixed = TRUE)) {
        stop("connection dropped")
      }
      collect(x, ...)
    },
    .package = "dplyr"
  )
  DBI::dbBegin(con)
  DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
  expect_error(
    summarize_with_margins(
      dplyr::tbl(con, "t"), s = sum(v), p = share_of_total(s),
      .grouping = rollup(g1)
    ),
    "could not be asked",
    class = "marginplyr_error"
  )
  expect_identical(c(counts$opened, counts$closed), c(1L, 1L))
  expect_identical(marker_rows(con), 1)
  DBI::dbCommit(con)
  # Nothing was recorded, so the next request asks again.
  expect_length(share_dialect_snapshot(), 0L)
})

test_that("a DuckDB connection that cannot open leaves the share unasked", {
  con <- duckdb_share_probe_fixture()
  local_mocked_bindings(
    dbConnect = function(drv, ...) stop("cannot open"),
    .package = "DBI"
  )
  expect_error(
    summarize_with_margins(
      dplyr::tbl(con, "t"), s = sum(v), p = share_of_total(s),
      .grouping = rollup(g1)
    ),
    "could not be asked",
    class = "marginplyr_error"
  )
  expect_length(share_dialect_snapshot(), 0L)
})

test_that("a read-only DuckDB file database is asked its dialect", {
  skip_if_suggest_absent("duckdb")
  saved <- share_dialect_snapshot()
  withr::defer(restore_share_dialect_verdicts(saved))
  empty_share_dialect_verdicts()
  path <- withr::local_tempfile(fileext = ".duckdb")
  writer <- duckdb_test_connection(dbdir = path)
  DBI::dbWriteTable(writer, "t", data.frame(g = c("a", "b"), v = c(1, 3)))
  DBI::dbDisconnect(writer, shutdown = TRUE)
  con <- duckdb_test_connection(dbdir = path, read_only = TRUE)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  result <- dplyr::collect(summarize_with_margins(
    dplyr::tbl(con, "t"), s = sum(v), p = share_of_total(s),
    .grouping = rollup(g)
  ))
  expect_identical(sort(result$p), c(0.25, 0.75, 1))
})

test_that("a time limit opening the private connection reaches the caller", {
  con <- duckdb_share_probe_fixture()
  # Opening runs inside the probe's suspension, so a limit there is one
  # `R_ProcessEvents()` delivers.
  local_mocked_bindings(
    dbConnect = function(drv, ...) stop(time_limit_message()),
    .package = "DBI"
  )
  raised <- tryCatch(duckdb_total_share(con), error = identity)
  expect_true(is_time_limit_error(raised))
  expect_length(share_dialect_snapshot(), 0L)
})

# A DuckDB connection whose dbplyr dialect is not the one the private
# connection carries, reached the two ways a caller can: an S4 subclass with
# its own translation, and `dbplyr::with_dialect()` on a plain connection.
# `converting` renders `sum(x)` as `SUM(TRY_CAST(x AS DOUBLE))`, which returns
# a number whatever `x` holds; otherwise the subclass carries DuckDB's own
# translation unchanged.
duckdb_dialect_connection <- function(route, converting = TRUE,
                                      env = parent.frame()) {
  con <- duckdb_share_probe_fixture(env = env)
  g <- c("a", "b", "a")
  DBI::dbWriteTable(con, "num", data.frame(g = g, x = c(1, 2, 0)))
  DBI::dbWriteTable(con, "str", data.frame(g = g, x = c("1", "2", "x")))
  variant <- dbplyr::sql_translation(con)
  translation <- function(con) {
    if (!converting) {
      return(variant)
    }
    dbplyr::sql_variant(
      variant$scalar,
      dbplyr::sql_translator(
        .parent = variant$aggregate,
        sum = function(x, ...) {
          dbplyr::sql_glue("SUM(TRY_CAST({x} AS DOUBLE))")
        }
      ),
      variant$window
    )
  }
  table <- asNamespace("dbplyr")$.__S3MethodsTable__.
  if (identical(route, "subclass")) {
    methods::setClass("MarginplyrDialectDuckDB", contains = "duckdb_connection")
    withr::defer(methods::removeClass("MarginplyrDialectDuckDB"), envir = env)
    registerS3method(
      "sql_translation", "MarginplyrDialectDuckDB", translation,
      envir = asNamespace("dbplyr")
    )
    withr::defer(
      rm(list = "sql_translation.MarginplyrDialectDuckDB", envir = table),
      envir = env
    )
    return(methods::new("MarginplyrDialectDuckDB", con))
  }
  dialect <- dbplyr::new_sql_dialect(
    "marginplyr_duckdb_test",
    quote_identifier = function(x) dbplyr::sql_quote(x, "\"")
  )
  registerS3method(
    "sql_translation", "sql_dialect_marginplyr_duckdb_test", translation,
    envir = asNamespace("dbplyr")
  )
  method <- "sql_translation.sql_dialect_marginplyr_duckdb_test"
  withr::defer(rm(list = method, envir = table), envir = env)
  dbplyr::with_dialect(con, dialect)
}

# The symbols are columns and contextual-summary names in the public data mask.
# nolint start: object_usage_linter.
duckdb_dialect_share <- function(con, table) {
  dplyr::collect(summarize_with_margins(
    dplyr::tbl(con, table), s = sum(x, na.rm = TRUE),
    p = share_of_total(s), .grouping = rollup(g)
  ))
}
# nolint end

for (route in c("subclass", "with_dialect")) {
  test_that(paste("a converting DuckDB dialect is refused via", route), {
    con <- duckdb_dialect_connection(route)
    for (table in c("num", "str")) {
      empty_share_dialect_verdicts()
      expect_error(
        duckdb_dialect_share(con, table),
        "converts",
        class = "marginplyr_error"
      )
      empty_share_dialect_verdicts()
      DBI::dbBegin(con)
      DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
      expect_error(
        duckdb_dialect_share(con, table),
        "converts",
        class = "marginplyr_error"
      )
      DBI::dbCommit(con)
    }
    expect_identical(marker_rows(con), 2)
    key <- paste(class(dbplyr::sql_dialect(con)), collapse = "\n")
    expect_identical(
      unlist(share_dialect_snapshot()), stats::setNames("converts", key)
    )
  })

  test_that(paste("the DuckDB question is in the dialect via", route), {
    con <- duckdb_dialect_connection(route)
    old <- options(marginplyr.audit_sql = TRUE)
    withr::defer(options(old))
    try(duckdb_dialect_share(con, "num"), silent = TRUE)
    record <- last_sent_queries()
    question <- record$sql[record$purpose == "share_dialect"]
    expect_length(question, 1L)
    expect_match(question, "TRY_CAST", fixed = TRUE)
  })

  test_that(paste("a non-converting DuckDB dialect calculates via", route), {
    con <- duckdb_dialect_connection(route, converting = FALSE)
    DBI::dbBegin(con)
    DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
    result <- duckdb_dialect_share(con, "num")
    DBI::dbCommit(con)
    expect_identical(sort(result$p), c(1 / 3, 2 / 3, 1))
    expect_identical(marker_rows(con), 1)
  })
}
