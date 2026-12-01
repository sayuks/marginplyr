# A catch-all handler whose guarded call runs code marginplyr does not choose
# re-signals R's time limit rather than reading it as its answer
# (`design/architecture.md`, *Exit actions and interrupt suspension*). The
# handlers sit below any verb a test could make slow at a chosen statement, so
# each is reached directly, with the limit expiring inside its guarded call:
# through `catch_time_limited()` where the site runs unsuspended, and, where
# it runs inside a suspension that already defers a polled limit, through a
# `stop()` with R's own message standing in for one `R_ProcessEvents()`
# delivers there.

# A specification whose `$` runs `read` on every access.
slow_spec <- function(read) {
  local_mocked_s3_method(
    "$", "marginplyr_test_slow_spec",
    function(x, name) read(),
    frame = parent.frame()
  )
  structure(
    list(),
    class = c("marginplyr_test_slow_spec", "margin_grouping_spec")
  )
}

time_limit_message <- function() {
  gettext("reached elapsed time limit", domain = "R")
}

test_that("a limit reading a specification's kind reaches the caller", {
  spec <- slow_spec(expire_time_limit)

  expect_true(is_time_limit_error(catch_time_limited(grouping_spec_kind(spec))))
})

test_that("a limit reading a specification's arguments reaches the caller", {
  spec <- slow_spec(expire_time_limit)

  expect_true(is_time_limit_error(catch_time_limited(
    grouping_spec_call(spec, "sets")
  )))
})

# The nested name is read as a binding only to ask whether it is also a
# specification; a binding that is slow to read is caller code.
test_that("a limit reading a nested name's binding reaches the caller", {
  caller <- rlang::env()
  makeActiveBinding("s", function() expire_time_limit(), caller)
  spec <- rlang::eval_bare(quote(grouping_sets(s)), caller)

  error <- catch_time_limited(
    compile_grouping_spec(
      spec, c("s", "key"),
      .duplicates = "keep", duplicates_choices = margin_duplicates_choices
    )
  )

  expect_true(is_time_limit_error(error))
})

test_that("a limit building a dtplyr join's proxies reaches the caller", {
  local_mocked_bindings(dtplyr_selection_proxy = function(...) {
    expire_time_limit()
  })
  step <- structure(list(parent = NULL, parent2 = NULL), class = "dtplyr_step")

  expect_true(is_time_limit_error(catch_time_limited(
    dtplyr_join_set_types_match(step, env = NULL)
  )))
})

test_that("a limit defining duckplyr's macros reaches the caller", {
  skip_if_suggest_absent("duckdb", "DBI")
  local_mocked_bindings(
    dbExecute = function(...) expire_time_limit(),
    .package = "DBI"
  )

  expect_true(is_time_limit_error(catch_time_limited(
    duckdb_stored_macros(c(m = "(x) AS x"))
  )))
})

# Makes `rlang::as_label()` run `slow` on its first call for the symbol
# `slow_label` and nothing else. The fallback labels a cut copy by calling it
# again, so only the first call is slow: a second limit would escape the
# handler on any commit.
local_slow_label <- function(slow, frame = parent.frame()) {
  as_label <- rlang::as_label
  first <- TRUE
  local_mocked_bindings(
    as_label = function(x) {
      if (identical(x, quote(slow_label)) && first) {
        first <<- FALSE
        slow()
      }
      as_label(x)
    },
    .package = "rlang", .env = frame
  )
}

test_that("a limit labelling an expression reaches the caller", {
  local_slow_label(expire_time_limit)

  expect_true(is_time_limit_error(catch_time_limited(
    summary_argument_labels(rlang::quos(slow_label))
  )))
})

test_that("a limit raised inside the auto-name suspension reaches the caller", {
  local_slow_label(function() stop(time_limit_message()))

  error <- tryCatch(dplyr_auto_name(quote(slow_label)), error = identity)

  expect_true(is_time_limit_error(error))
})

test_that("a limit formatting a recorded condition reaches the caller", {
  local_mocked_s3_method(
    "conditionMessage", "marginplyr_test_slow_condition",
    function(c) expire_time_limit()
  )
  cnd <- structure(
    list(message = "stored", call = NULL),
    class = c("marginplyr_test_slow_condition", "warning", "condition")
  )

  expect_true(is_time_limit_error(catch_time_limited(
    sent_query_condition_message(cnd)
  )))
})

test_that("a limit raised inside the dialect comparison reaches the caller", {
  local_mocked_s3_method(
    "==", "marginplyr_test_limited_number",
    function(e1, e2) stop(time_limit_message())
  )
  value <- structure(1, class = "marginplyr_test_limited_number")

  error <- tryCatch(
    suspendInterrupts(probe_share_dialect_holds(value, control = TRUE)),
    error = identity
  )

  expect_true(is_time_limit_error(error))
})

test_that("a limit raised inside an audited render is recorded propagated", {
  local_mocked_bindings(
    sql_render = function(...) stop(time_limit_message()),
    .package = "dbplyr"
  )
  record <- new.env(parent = emptyenv())
  record$rows <- dplyr::tibble(
    purpose = "test", sql = NA_character_, source = "render",
    status = "prepared", conditions = list(empty_sent_query_conditions())
  )

  error <- tryCatch(
    render_sent_query_sql(NULL, list(record = record, index = 1L)),
    error = identity
  )

  expect_true(is_time_limit_error(error))
  expect_identical(record$rows$conditions[[1L]]$handling, "propagated")
})

test_that("a limit raised probing a SQLite name is not read as resolving", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  local_mocked_bindings(
    dbGetQuery = function(...) stop(time_limit_message()),
    .package = "DBI"
  )

  error <- tryCatch(
    sqlite_compute_name_resolves(con, "t", conservative = TRUE),
    error = identity
  )

  expect_true(is_time_limit_error(error))
})

test_that("a limit raised probing SQLite virtual reads reaches the caller", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  local_mocked_bindings(
    dbGetQuery = function(...) stop(time_limit_message()),
    .package = "DBI"
  )

  error <- tryCatch(
    sqlite_virtual_sources_clear(con, "t", character()),
    error = identity
  )

  expect_true(is_time_limit_error(error))
})
