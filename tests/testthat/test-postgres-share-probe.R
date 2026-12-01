# Driver-boundary doubles exercise failure/cleanup paths without a server in
# CRAN checks. tools/postgres-share-transactions.R owns live transaction values.
postgres_probe_fixture <- function(active = TRUE, probe = "raises", control = 1,
                                   fail_command = NULL,
                                   fail_message = "transaction control failed",
                                   probe_warning = FALSE,
                                   probe_latency = function() NULL) {
  skip_if_suggest_absent("RPostgres")
  RPostgres::Postgres()
  con <- methods::new("PqConnection")
  scope <- parent.frame()
  state <- new.env(parent = emptyenv())
  state$statements <- character()
  state$aborted <- FALSE
  local_mocked_bindings(postgresIsTransacting = function(conn) {
    if (is.function(active)) active() else active
  }, .package = "RPostgres", .env = scope)
  local_mocked_bindings(
    dbIsValid = function(db_obj, ...) TRUE,
    dbGetInfo = function(db_obj, ...) list(serverVersion = "17.11"),
    dbQuoteIdentifier = function(conn, x, ...) DBI::SQL(paste0('"', x, '"')),
    dbExecute = function(conn, statement, ...) {
      state$statements <- c(state$statements, as.character(statement))
      if (!is.null(fail_command) && startsWith(statement, fail_command)) {
        stop(fail_message)
      }
      if (startsWith(statement, "ROLLBACK TO")) state$aborted <- FALSE
      0L
    },
    .package = "DBI", .env = scope
  )
  local_mocked_bindings(collect = function(x, ...) {
    if (grepl("SUM('x')", dbplyr::sql_render(x), fixed = TRUE)) {
      probe_latency()
      if (probe_warning) warning("probe warning", call. = FALSE)
      if (probe == "raises") {
        state$aborted <- isTRUE(active)
        stop("function sum(unknown) is not unique")
      }
      return(data.frame(p = if (probe == "converts") 0 else "unexpected"))
    }
    if (state$aborted) stop("current transaction is aborted")
    if (is.function(control)) return(control())
    data.frame(p = control)
  }, .package = "dplyr", .env = scope)
  empty_share_dialect_verdicts()
  state$source <- dbplyr::tbl_lazy(data.frame(g = "a", x = 2L), con = con)
  state
}

# The symbols are columns and contextual-summary names in the public data mask.
# nolint start: object_usage_linter.
postgres_probe_summary <- function(source) {
  summarize_with_margins(
    source, .grouping = rollup(g), amount = sum(x, na.rm = TRUE),
    parent = share_of_parent(amount), total = share_of_total(amount)
  )
}
# nolint end

test_that("PostgreSQL shares recover their probe before the control", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  fixture <- postgres_probe_fixture()
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  out <- postgres_probe_summary(fixture$source)
  expect_s3_class(out, "tbl_lazy")
  expect_false(fixture$aborted)
  expect_length(fixture$statements, 4L)
  expect_match(fixture$statements[[1L]], "^SAVEPOINT ")
  expect_match(fixture$statements[[2L]], "^ROLLBACK TO SAVEPOINT ")
  expect_match(fixture$statements[[4L]], "^RELEASE SAVEPOINT ")
  record <- last_sent_queries()
  expect_identical(record$purpose, c(
    "share_dialect_transaction", "share_dialect",
    "share_dialect_transaction", "share_dialect_control",
    "share_dialect_transaction", "share_dialect_transaction", "result"
  ))
  expect_identical(record$sql[record$purpose == "share_dialect_transaction"],
                   fixture$statements)
  postgres_probe_summary(fixture$source)
  expect_length(fixture$statements, 4L)
  expect_identical(last_sent_queries()$purpose, "result")
})

test_that("PostgreSQL autocommit needs no savepoint controls", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  fixture <- postgres_probe_fixture(active = FALSE)
  expect_s3_class(postgres_probe_summary(fixture$source), "tbl_lazy")
  expect_length(fixture$statements, 0L)
})

test_that("PostgreSQL probe outcomes release isolation", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  fixture <- postgres_probe_fixture(probe = "converts")
  expect_error(
    postgres_probe_summary(fixture$source), class = "marginplyr_error"
  )
  expect_length(fixture$statements, 3L)
  fixture <- postgres_probe_fixture(probe = "unexpected")
  expect_error(
    postgres_probe_summary(fixture$source), class = "marginplyr_error"
  )
  expect_length(fixture$statements, 3L)
  expect_length(ls(share_dialect_verdicts), 0L)
  fixture <- postgres_probe_fixture(control = function() stop("control failed"))
  expect_error(
    postgres_probe_summary(fixture$source), class = "marginplyr_error"
  )
  expect_length(fixture$statements, 4L)
  expect_false(fixture$aborted)
  expect_length(ls(share_dialect_verdicts), 0L)
})

test_that("PostgreSQL cannot probe without establishing its isolation", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  fixture <- postgres_probe_fixture(fail_command = "SAVEPOINT")
  expect_error(
    postgres_probe_summary(fixture$source), class = "marginplyr_error"
  )
  expect_length(fixture$statements, 1L)
  expect_length(ls(share_dialect_verdicts), 0L)
  fixture <- postgres_probe_fixture(
    active = function() stop("state unavailable")
  )
  expect_error(
    postgres_probe_summary(fixture$source), class = "marginplyr_error"
  )
  expect_length(fixture$statements, 0L)
})

test_that("a PostgreSQL cleanup failure cannot cache a measured answer", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  fixture <- postgres_probe_fixture(
    probe = "converts", fail_command = "RELEASE"
  )
  expect_error(
    postgres_probe_summary(fixture$source), "transaction control failed"
  )
  expect_length(ls(share_dialect_verdicts), 0L)
})

# A time limit is not the dialect's answer (#1782): it expires while the
# question is in flight, inside a caller transaction and in autocommit, and the
# call ends with an error. Inside the transaction the savepoint is rolled back
# and released; in autocommit no savepoint statement is sent. The question did
# raise and the control query did answer, so `"refuses"` is the one verdict
# that may be recorded, and only if the limit is delivered after the cache is
# written.
test_that("a PostgreSQL time limit during the question ends the call", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  for (active in c(TRUE, FALSE)) {
    fixture <- postgres_probe_fixture(
      active = active, probe_latency = expire_time_limit
    )
    expect_s3_class(
      catch_time_limited(postgres_probe_summary(fixture$source)),
      "error"
    )
    expect_false(fixture$aborted)
    if (active) {
      expect_match(fixture$statements[[1L]], "^SAVEPOINT ")
      expect_match(
        fixture$statements[[length(fixture$statements)]],
        "^RELEASE SAVEPOINT "
      )
    } else {
      expect_length(fixture$statements, 0L)
    }
    expect_in(as.character(as.list(share_dialect_verdicts)), "refuses")
  }
})


# A limit `R_ProcessEvents()` raises while the savepoint is established, inside
# the probe's suspension, is R's and not a failed isolation (`design/
# architecture.md`, *Exit actions and interrupt suspension*); a `stop()` with
# R's own message stands in for it.
test_that("a PostgreSQL limit raised establishing isolation is re-signalled", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  fixture <- postgres_probe_fixture(active = function() {
    stop(time_limit_message())
  })

  error <- tryCatch(
    postgres_probe_summary(fixture$source), error = identity
  )

  expect_true(is_time_limit_error(error))
  expect_length(ls(share_dialect_verdicts), 0L)
})

# The savepoint statement records what the probe did with a limit raised
# while it executes: passed it on, not handled it as a failed isolation.
test_that("a PostgreSQL limit raised by the savepoint is recorded propagated", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  fixture <- postgres_probe_fixture(
    fail_command = "SAVEPOINT", fail_message = time_limit_message()
  )

  error <- tryCatch(
    postgres_probe_summary(fixture$source), error = identity
  )

  expect_true(is_time_limit_error(error))
  expect_length(ls(share_dialect_verdicts), 0L)
  rows <- last_sent_queries(include_result = FALSE, details = TRUE)
  savepoint <- rows[rows$purpose == "share_dialect_transaction", ]
  expect_identical(nrow(savepoint), 1L)
  expect_identical(savepoint$conditions[[1L]]$handling, "propagated")
})

test_that("PostgreSQL controls retain their owned completion and conditions", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  fixture <- postgres_probe_fixture()
  postgres_probe_summary(fixture$source)
  rows <- last_sent_queries(FALSE, TRUE)
  expect_identical(rows$status, c(
    "returned", "errored", "returned", "returned", "returned", "returned"
  ))
  expect_identical(rows$source, c(
    "literal", "render", "literal", "render", "literal", "literal"
  ))
  expect_identical(rows$conditions[[2L]]$handling, "handled")
  expect_identical(rows$sql[rows$source == "literal"], fixture$statements)
  for (command in c("SAVEPOINT", "RELEASE")) {
    fixture <- postgres_probe_fixture(fail_command = command)
    if (command == "SAVEPOINT") {
      expect_error(postgres_probe_summary(fixture$source),
                   class = "marginplyr_error")
    } else {
      expect_error(postgres_probe_summary(fixture$source),
                   "transaction control failed")
    }
    rows <- last_sent_queries(FALSE, TRUE)
    failed <- rows[nrow(rows), ]
    expect_identical(failed$status, "errored")
    expect_identical(failed$source, "literal")
    expect_identical(failed$conditions[[1L]]$handling,
                     if (command == "SAVEPOINT") "handled" else "propagated")
  }
})


test_that("probe warning suppression retains conditions without delivery", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE, warn = 2)
  on.exit(options(old), add = TRUE)
  fixture <- postgres_probe_fixture(probe_warning = TRUE, control = function() {
    warning("control warning", call. = FALSE)
    data.frame(p = 1)
  })
  expect_s3_class(postgres_probe_summary(fixture$source), "tbl_lazy")
  rows <- last_sent_queries(FALSE, TRUE)
  probe <- rows$conditions[[2L]]
  expect_identical(probe$message, c(
    "probe warning", "function sum(unknown) is not unique"
  ))
  expect_identical(probe$handling, c("suppressed", "handled"))
  expect_identical(probe$phase, c("invocation", "invocation"))
  control <- rows$conditions[[4L]]
  expect_identical(control$message, "control warning")
  expect_identical(control$handling, "suppressed")
  expect_identical(control$phase, "invocation")
  expect_identical(rows$status[c(2L, 4L)], c("errored", "returned"))
  expect_identical(getOption("warn"), 2L)
})

test_that("cleanup interrupts retain the interrupted control", {
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  old <- options(marginplyr.audit_sql = TRUE)
  on.exit(options(old), add = TRUE)
  fixture <- postgres_probe_fixture(probe = "converts")
  leaf <- structure(list(message = "cleanup interrupted", call = NULL),
                    class = c("interrupt", "condition"))
  execute <- DBI::dbExecute
  testthat::local_mocked_bindings(dbExecute = function(conn, statement, ...) {
    if (startsWith(statement, "RELEASE")) stop(leaf)
    execute(conn, statement, ...)
  }, .package = "DBI")
  caught <- tryCatch(
    postgres_probe_summary(fixture$source), interrupt = identity
  )
  expect_identical(caught, leaf)
  rows <- last_sent_queries(FALSE, TRUE)
  expect_identical(rows$status, c(
    "returned", "returned", "returned", "interrupted"
  ))
  expect_identical(rows$source[[4L]], "literal")
  expect_identical(rows$conditions[[4L]], dplyr::tibble(
    classes = list(class(leaf)), message = "cleanup interrupted",
    phase = "invocation", handling = "propagated"
  ))
})

test_that("a cancellation pending at exit follows the savepoint release", {
  # The question leaves an interrupt pending as it returns, and the savepoint
  # controls and `suspendInterrupts()` deliver it on entry outside a
  # suspension, so the release is sent only if the probe's exit handler runs
  # inside one (`helper-pending-interrupt.R`).
  saved <- share_dialect_snapshot()
  on.exit(restore_share_dialect_verdicts(saved), add = TRUE)
  fixture <- postgres_probe_fixture(probe = "converts")
  shadow <- shadow_pending_interrupt(
    probe_share_dialect,
    pends = "probe_share_dialect_answer",
    polls = "execute_share_probe_control"
  )
  caught <- tryCatch({
    shadow$fn(dbplyr::remote_con(fixture$source))
    shadow$deliver()
  }, interrupt = identity)
  expect_s3_class(caught, "interrupt")
  expect_match(
    fixture$statements[[length(fixture$statements)]], "^RELEASE SAVEPOINT "
  )
})
