# A window clause in a summary's `sql()` fragment runs within each grouping
# set, as `dplyr::summarise()` runs it at each grain, so a native summary
# holding one on two or more sets takes the portable adapter (ADR 0009,
# #1976). Expected values are written out from the data: the sums of `v` are
# 1 + 2 = 3 for `a`, 4 + 8 = 12 for `b`, and 15 in total.

window_input <- function() {
  data.frame(g = c("a", "a", "b", "b"), h = c("x", "y", "x", "y"),
             v = c(1L, 2L, 4L, 8L))
}

window_rows <- function(query, keys = "g") {
  result <- as.data.frame(dplyr::collect(query))
  result <- result[do.call(order, unname(result[keys])), , drop = FALSE]
  rownames(result) <- NULL
  result
}

test_that("a window in sql() runs within each grouping set on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, window_input(), "window_share")

  share <- dbplyr::sql("SUM(v) * 1.0 / SUM(SUM(v)) OVER ()")
  result <- window_rows(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), p = share, .grouping = rollup(g)
  ))
  expect_equal(result$g, c("Total", "a", "b"))
  expect_equal(result$p, c(1, 0.2, 0.8))
})

test_that("rendered PostgreSQL SQL is portable only for a window in sql()", {
  source <- dbplyr::tbl_lazy(window_input(), con = dbplyr::simulate_postgres())
  rendered <- function(..., .grouping = rollup(g, h), .by = NULL) {
    as.character(dbplyr::sql_render(summarize_with_margins(
      source, ..., .by = {{ .by }}, .grouping = {{ .grouping }}
    )))
  }
  held <- dbplyr::sql("COUNT(*) OVER ()")
  portable <- list(
    held = rendered(n = held),
    inline = rendered(p = sum(v) / dbplyr::sql("SUM(SUM(v)) OVER ()")),
    lower = rendered(r = dbplyr::sql("rank() over (order by sum(v))")),
    bracket = rendered(p = dbplyr::sql("(ARRAY[COUNT(*) OVER ()])[1]")),
    by = rendered(n = held, .by = h, .grouping = rollup(g))
  )
  for (sql in portable) {
    expect_match(sql, "UNION ALL", fixed = TRUE)
    expect_no_match(sql, "GROUPING SETS", fixed = TRUE)
  }

  native <- list(
    no_window = rendered(p = dbplyr::sql("SUM(v) * 2")),
    key_read = rendered(k = dbplyr::sql("h || '!'"), .by = h,
                        .grouping = rollup(g)),
    literal = rendered(t = dbplyr::sql("MIN('game OVER ')")),
    comment = rendered(t = dbplyr::sql("/* OVER () */ SUM(v)")),
    identifier = rendered(t = dbplyr::sql('SUM("OVER")')),
    one_set = rendered(n = held, .grouping = grouping_set(g))
  )
  for (sql in native) {
    expect_match(sql, "GROUPING SETS", fixed = TRUE)
    expect_no_match(sql, "UNION ALL", fixed = TRUE)
  }
})

test_that("each grouping set is its own window frame under every option", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, window_input(), "window_options")
  share <- dbplyr::sql("SUM(v) * 1.0 / SUM(SUM(v)) OVER ()")

  # rollup(g, h) has four (g, h) rows, two (g) rows and one () row.
  counted <- window_rows(summarize_with_margins(
    source, n = dbplyr::sql("COUNT(*) OVER ()"), .grouping = rollup(g, h)
  ), c("g", "h"))
  expect_equal(counted$n, c(1, 2, 4, 4, 2, 4, 4))

  # Under `.by = h` the grains are (h, g) and (h), each totalling 15.
  by_h <- window_rows(summarize_with_margins(
    source, p = share, .by = h, .grouping = rollup(g)
  ), c("h", "g"))
  expect_equal(by_h$g, c("Total", "a", "b", "Total", "a", "b"))
  expect_equal(by_h$p * 15, c(5, 1, 4, 10, 2, 8))

  beside <- window_rows(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), p = share, q = share_of_total(s),
    .grouping = rollup(g)
  ))
  expect_equal(beside$p, c(1, 0.2, 0.8))
  expect_equal(beside$q, c(1, 0.2, 0.8))

  sorted <- as.data.frame(dplyr::collect(summarize_with_margins(
    source, p = share, .grouping = rollup(g), .id = "sid", .sort = "last"
  )))
  expect_equal(sorted$g, c("a", "b", "Total"))
  expect_equal(sorted$p, c(0.2, 0.8, 1))
  expect_equal(sorted$sid, c(1L, 1L, 2L))
})

test_that("a summary's warning is reported once when a window picks portable", {
  source <- dbplyr::tbl_lazy(window_input(), con = dbplyr::simulate_postgres())
  text <- "a"
  raised <- function(...) {
    warnings <- 0L
    withCallingHandlers(
      summarize_with_margins(source, ...),
      warning = function(cnd) {
        warnings <<- warnings + 1L
        invokeRestart("muffleWarning")
      }
    )
    warnings
  }
  coerced <- rlang::quo(sum(v, na.rm = TRUE) * local(as.numeric(text)))
  held <- dbplyr::sql("COUNT(*) OVER ()")

  # `dplyr::summarise()` raises the coercion warning once at one grain
  # (ADR 0021).
  expect_identical(raised(s = !!coerced, n = held, .grouping = rollup(g)), 1L)
  expect_identical(raised(s = !!coerced, .grouping = rollup(g)), 1L)
  expect_identical(
    raised(s = !!coerced, n = held, .grouping = grouping_set(g)), 1L
  )

  # A translation error after the warning still reports the warning once, and
  # the error with the caller's argument (ADR 0022).
  warnings <- 0L
  failure <- tryCatch(
    withCallingHandlers(
      summarize_with_margins(
        source, s = !!coerced, t = sum(v) + grouping_bit(g) + no_such_column,
        n = held, .grouping = rollup(g)
      ),
      warning = function(cnd) {
        warnings <<- warnings + 1L
        invokeRestart("muffleWarning")
      }
    ),
    error = identity
  )
  expect_identical(warnings, 1L)
  expect_match(conditionMessage(failure),
               "t = sum(v) + grouping_bit(g) + no_such_column", fixed = TRUE)
})

test_that("a window reports each distinct warning the evaluations raise", {
  source <- dbplyr::tbl_lazy(window_input(), con = dbplyr::simulate_postgres())
  held <- dbplyr::sql("COUNT(*) OVER ()")
  evaluated <- 0L
  warn_each <- function() {
    evaluated <<- evaluated + 1L
    warning("evaluation ", evaluated, call. = FALSE)
    1
  }
  warn_every <- function() {
    warning("raised by every evaluation", call. = FALSE)
    1
  }
  reported <- function(s) {
    evaluated <<- 0L
    messages <- character()
    withCallingHandlers(
      summarize_with_margins(source, s = {{ s }}, n = held,
                             .grouping = rollup(g)),
      warning = function(cnd) {
        messages <<- c(messages, conditionMessage(cnd))
        invokeRestart("muffleWarning")
      }
    )
    messages
  }

  # The translation that picks the adapter evaluates the summary once, and
  # each of rollup(g)'s two sets once more (ADR 0021).
  expect_identical(
    reported(sum(v) * local(warn_each())),
    paste("evaluation", 1:3)
  )
  expect_identical(evaluated, 3L)

  # The translation's report stands for the sets, without a count line.
  expect_identical(
    reported(sum(v) * local(warn_every())),
    "raised by every evaluation"
  )
})

test_that("the native adapter evaluates the caller's summaries once", {
  source <- dbplyr::tbl_lazy(window_input(), con = dbplyr::simulate_postgres())
  evaluated <- 0L
  count <- function() {
    evaluated <<- evaluated + 1L
    2
  }
  native <- function(.grouping) {
    evaluated <<- 0L
    summarize_with_margins(
      source, s = sum(v, na.rm = TRUE) * local(count()),
      .grouping = {{ .grouping }}
    )
    evaluated
  }

  expect_identical(native(rollup(g)), 1L)
  expect_identical(native(grouping_set(g)), 1L)
})

test_that("a native call reports its summaries' conditions as they arise", {
  source <- dbplyr::tbl_lazy(window_input(), con = dbplyr::simulate_postgres())
  call <- function(s, .grouping = rollup(g, h)) {
    summarize_with_margins(source, s = {{ s }}, .grouping = {{ .grouping }})
  }

  # The line a message ends with is the caller's: what follows it starts a
  # line of its own, as it does after `dplyr::summarise()`.
  informing <- rlang::quo(sum(v) * local({
    rlang::inform("informed")
    1
  }))
  for (grouping in list(quote(rollup(g, h)), quote(grouping_set(g)))) {
    printed <- utils::capture.output(type = "message", {
      call(!!informing, .grouping = !!grouping)
      message("after")
    })
    expect_identical(printed, c("informed", "after"))
  }

  # A warning raised before an interrupt is still reported (ADR 0035).
  interrupted <- rlang::quo(sum(v) * local({
    warning("before the interrupt", call. = FALSE)
    rlang::interrupt()
    1
  }))
  for (grouping in list(quote(rollup(g, h)), quote(grouping_set(g)))) {
    warnings <- 0L
    tryCatch(
      withCallingHandlers(
        call(!!interrupted, .grouping = !!grouping),
        warning = function(cnd) {
          warnings <<- warnings + 1L
          invokeRestart("muffleWarning")
        }
      ),
      interrupt = function(cnd) NULL
    )
    expect_identical(warnings, 1L)
  }
})

test_that("a window prints a message per set and a once-only condition once", {
  source <- dbplyr::tbl_lazy(window_input(), con = dbplyr::simulate_postgres())
  held <- dbplyr::sql("COUNT(*) OVER ()")
  counted <- function(s, class, .grouping = rollup(g)) {
    raised <- 0L
    withCallingHandlers(
      summarize_with_margins(source, s = {{ s }}, n = held,
                             .grouping = {{ .grouping }}),
      condition = function(cnd) {
        if (inherits(cnd, class)) {
          raised <<- raised + 1L
          rlang::cnd_muffle(cnd)
        }
      }
    )
    raised
  }
  # Each frequency key is new, so no earlier call has consumed it.
  key <- paste0("test-sql-window-fragment-", format(Sys.time(), "%OS6"))

  # As many as `dplyr::summarise()` prints at each grain: rollup(g) has two
  # sets and cube(g, h) four.
  informing <- rlang::quo(sum(v) * local({
    message("informed")
    1
  }))
  expect_identical(counted(!!informing, "message"), 2L)
  expect_identical(counted(!!informing, "message", cube(g, h)), 4L)
  expect_identical(counted(sum(v) * local({
    rlang::warn("once", .frequency = "once", .frequency_id = key)
    1
  }), "warning"), 1L)
  expect_identical(counted(sum(v) * local({
    rlang::inform("once", .frequency = "once",
                  .frequency_id = paste0(key, "-inform"))
    1
  }), "message"), 1L)
})
