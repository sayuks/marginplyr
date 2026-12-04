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

# Under `"quiet"` a probe evaluation scopes rlang's option to a value that
# signals, so that the handler can read Arrow's absorption warning, and its
# result is discarded (#1918). A caller's `rlang::warn()` is what `"quiet"`
# asked to be silent; a base warning is not governed by it.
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

# A caller's own handler for a warning decides a value, so what the call
# computes must not depend on whether the package could read Arrow's warning
# (#1918): under `"quiet"` the caller's `rlang::warn()` signals nothing, locally
# and on Arrow alike.
test_that("a caller's handler of its own rlang warning decides the same value on Arrow", {
  skip_if_suggest_absent("arrow")
  data <- data.frame(k = c("a", "b"), x = c(3, 3))
  offset <- function() {
    tryCatch(
      {
        rlang::warn("inner")
        1
      },
      warning = function(cnd) 100
    )
  }
  withr::local_options(rlib_warning_verbosity = "quiet")
  run <- function(input) {
    dplyr::collect(summarize_with_margins(
      input, total = sum(x) + offset(), .grouping = rollup(k), .sort = "last"
    ))
  }
  expected <- run(data)
  expect_identical(expected$total, c(4, 4, 7))
  for (input in list(arrow::Table$create(data), arrow::record_batch(data))) {
    expect_equal(as.data.frame(run(input)), as.data.frame(expected))
  }
  expect_identical(getOption("rlib_warning_verbosity"), "quiet")
})
