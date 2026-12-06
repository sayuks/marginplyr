test_that("supported Arrow summaries preserve caller warning conditions", {
  skip_if_suggest_absent("arrow")
  data <- data.frame(k = "E", x = 1)
  inputs <- c(absorbing_arrow_inputs(data), refusing_arrow_inputs(data))
  messages <- c(
    "pulling data into R",
    "Pulling data into R",
    "the caller is not pulling data into R"
  )

  for (input in inputs) {
    for (message in messages) {
      for (custom in c(FALSE, TRUE)) {
        cnd <- if (custom) {
          rlang::warning_cnd(
            "caller_warning", message = message,
            parent = simpleWarning("caller cause"), token = new.env()
          )
        } else {
          simpleWarning(message)
        }
        offset <- function() {
          warning(cnd)
          1
        }
        observed <- list()
        capture <- function(warning) {
          observed[[length(observed) + 1L]] <<- warning
          invokeRestart("muffleWarning")
        }

        control <- withCallingHandlers(
          dplyr::summarize(input, total = sum(x) + offset()),
          warning = capture
        )
        expect_s3_class(control, "arrow_dplyr_query")
        expect_equal(dplyr::collect(control)$total, 2)
        expect_identical(observed, list(cnd))

        observed <- list()
        result <- withCallingHandlers(
          summarize_with_margins(
            input, total = sum(x) + offset(), .grouping = grouping_set()
          ),
          warning = capture
        )
        expect_s3_class(result, "arrow_dplyr_query")
        expect_identical(observed, list(cnd))
        expect_equal(dplyr::collect(result)$total, 2)
      }
    }
  }
})

test_that("Arrow caller warnings keep ordinary repetition and class identity", {
  skip_if_suggest_absent("arrow")
  input <- arrow::Table$create(data.frame(k = "E", x = 1))
  first_cnd <- rlang::warning_cnd(
    "first_caller_warning", message = "pulling data into R",
    parent = simpleWarning("caller cause"), token = new.env()
  )
  second_cnd <- rlang::warning_cnd(
    "second_caller_warning", message = "pulling data into R"
  )
  offset <- function() {
    warning(first_cnd)
    warning(second_cnd)
    1
  }
  observed <- list()
  result <- withCallingHandlers(
    summarize_with_margins(
      input, total = sum(x) + offset(), .grouping = rollup(k)
    ),
    warning = function(cnd) {
      observed[[length(observed) + 1L]] <<- cnd
      invokeRestart("muffleWarning")
    }
  )

  expect_s3_class(result, "arrow_dplyr_query")
  expect_equal(dplyr::collect(result)$total, c(2, 2))
  expect_length(observed, 2L)
  for (i in seq_along(observed)) {
    original <- list(first_cnd, second_cnd)[[i]]
    expect_identical(class(observed[[i]]), class(original))
    expect_identical(observed[[i]]$parent, original$parent)
    expect_identical(observed[[i]]$token, original$token)
    expect_match(conditionMessage(observed[[i]]), "pulling data into R")
    expect_match(
      conditionMessage(observed[[i]]),
      "1 further grouping set raised this warning.", fixed = TRUE
    )
  }
})

test_that("a caller handler can stop on an Arrow caller's rlang warning", {
  skip_if_suggest_absent("arrow")
  input <- arrow::Table$create(data.frame(x = 1))
  emitted <- NULL
  received <- NULL
  offset <- function() {
    withCallingHandlers(
      rlang::warn("Pulling data into R", class = "caller_warning"),
      warning = function(cnd) {
        emitted <<- cnd
      }
    )
    1
  }
  sentinel <- errorCondition("caller handler stopped", class = "caller_error")
  error <- tryCatch(
    withCallingHandlers(
      summarize_with_margins(
        input, total = sum(x) + offset(), .grouping = grouping_set()
      ),
      warning = function(cnd) {
        received <<- cnd
        stop(sentinel)
      }
    ),
    error = identity
  )

  expect_identical(received, emitted)
  expect_s3_class(received, "caller_warning")
  expect_identical(error, sentinel)
})

test_that("an Arrow caller warning repeated in a branch counts it once", {
  skip_if_suggest_absent("arrow")
  data <- data.frame(
    k = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 3), w = c(4, 5, 6)
  )
  input <- arrow::Table$create(data)
  f <- function() {
    warning("caller warning")
    2
  }
  further <- function(.data, grouping) {
    observed <- list()
    withCallingHandlers(
      summarize_with_margins(
        .data, a = sum(v) * f(), b = sum(w) * f(), .grouping = grouping
      ),
      warning = function(cnd) {
        observed[[length(observed) + 1L]] <<- cnd
        invokeRestart("muffleWarning")
      }
    )
    expect_length(observed, 1L)
    message <- conditionMessage(observed[[1L]])
    as.integer(sub(".*i ([0-9]+) further grouping sets? raised.*", "\\1",
                   message))
  }

  # Each branch raises the warning twice on Arrow, so the count is of
  # branches, never of occurrences: 2 sets for rollup(k), 4 for cube(k, h).
  expect_identical(further(input, rollup(k)), 1L)
  expect_identical(further(input, cube(k, h)), 3L)
  # The local data frame is the control.
  expect_identical(further(data, rollup(k)), 1L)
  expect_identical(further(data, cube(k, h)), 3L)
})

# Under `"quiet"` the evaluation scopes rlang's option to a value that signals,
# so that the handler can read Arrow's absorption warning, and muffles each
# `rlang::warn()` that reaches it and is not that warning (#1918). A caller's
# handler outside the verb receives no `rlang::warn()` under `"quiet"`; a base
# warning is not governed by the option.
test_that("Arrow caller warnings follow the caller's verbosity", {
  skip_if_suggest_absent("arrow")
  input <- arrow::Table$create(data.frame(k = "E", x = 1))
  rlang_offset <- function() {
    rlang::warn("caller rlang warning", class = "caller_rlang_warning")
    1
  }
  once_offset <- function() {
    rlang::warn(
      "caller once warning", .frequency = "once", .frequency_id = "#1918"
    )
    1
  }
  base_offset <- function() {
    warning("caller base warning", call. = FALSE)
    1
  }
  failing_offset <- function() stop("caller error", call. = FALSE)
  delivered <- function(offset, verbosity) {
    withr::local_options(rlib_warning_verbosity = verbosity)
    observed <- list()
    result <- withCallingHandlers(
      summarize_with_margins(
        input, total = sum(x) + offset(), .grouping = grouping_set()
      ),
      warning = function(cnd) {
        observed[[length(observed) + 1L]] <<- cnd
        invokeRestart("muffleWarning")
      }
    )
    expect_s3_class(result, "arrow_dplyr_query")
    expect_identical(getOption("rlib_warning_verbosity"), verbosity)
    observed
  }

  expect_length(delivered(rlang_offset, "quiet"), 0L)
  expect_length(delivered(once_offset, "quiet"), 0L)
  expect_length(delivered(base_offset, "quiet"), 1L)
  for (verbosity in c("default", "verbose")) {
    observed <- delivered(rlang_offset, verbosity)
    expect_length(observed, 1L)
    expect_s3_class(observed[[1L]], "caller_rlang_warning")
    expect_length(delivered(base_offset, verbosity), 1L)
  }

  # A `.frequency = "once"` warning muted under `"quiet"` is still due once
  # afterwards: the muting consumed none of its state.
  expect_length(delivered(once_offset, "default"), 1L)

  withr::local_options(rlib_warning_verbosity = "quiet")
  # Arrow turns an error in a caller's function into an absorption, so the
  # call ends in the refusal.
  expect_error(
    summarize_with_margins(
      input, total = sum(x) + failing_offset(), .grouping = grouping_set()
    ),
    class = "marginplyr_error"
  )
  expect_identical(getOption("rlib_warning_verbosity"), "quiet")
})

# A warning R raises from compiled code reaches a handler with no `warning()`
# frame above it, so it is not one `rlang::warn()` delegated.
test_that("a warning R raises itself is not read as an rlang warning", {
  seen <- NULL
  withCallingHandlers(
    as.integer("x"),
    warning = function(cnd) {
      seen <<- warning_via_rlang()
      invokeRestart("muffleWarning")
    }
  )
  expect_false(seen)
})

# The verb is evaluated once whatever the caller's verbosity (#1918), so a
# caller's function Arrow runs while translating is called once per grouping
# set and a stateful one computes the value it would at any other setting.
test_that("a caller's function runs once per grouping set under quiet", {
  skip_if_suggest_absent("arrow")
  data <- data.frame(k = c("a", "b"), x = c(3, 3))
  # Arrow evaluates `jitter()` inside its own mask, where an unqualified `+`
  # is Arrow's, so the count is kept with qualified base calls.
  counter <- new.env(parent = emptyenv())
  counter$calls <- 0L
  jitter <- function() {
    base::assign(
      "calls",
      base::`+`(base::get("calls", envir = counter), 1L),
      envir = counter
    )
    stats::runif(1)
  }
  run <- function(verbosity) {
    withr::local_options(rlib_warning_verbosity = verbosity)
    counter$calls <- 0L
    set.seed(1)
    result <- dplyr::collect(summarize_with_margins(
      arrow::Table$create(data),
      total = sum(x) + jitter(), .grouping = rollup(k), .sort = "last"
    ))
    list(calls = counter$calls, total = as.data.frame(result)$total)
  }
  default <- run(NULL)
  quiet <- run("quiet")
  # `rollup(k)` is two grouping sets, so the count is two and not twice that.
  expect_identical(default$calls, 2L)
  expect_identical(quiet$calls, default$calls)
  expect_identical(quiet$total, default$total)
})
