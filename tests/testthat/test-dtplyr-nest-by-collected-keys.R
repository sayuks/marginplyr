# A raw or list-based key or dimension is one data.table cannot group, and
# nest_by_with_margins() on a dtplyr step collects such a step before nesting
# it, as its reference does (#1883).

test_that("dtplyr nest_by_with_margins() nests by a raw fixed key", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(
    z = as.raw(c(1, 2, 1)), g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5)
  )
  result <- nest_by_with_margins(dtplyr::lazy_dt(df), .by = z)
  expect_s3_class(result, "rowwise_df")
  expect_identical(result$z, as.raw(c(1, 2)))
  expect_identical(
    lapply(result$data, class),
    rep(list(c("data.table", "data.frame")), 2L)
  )
  expect_identical(lapply(result$data, `[[`, "v"), list(c(1.5, 3.5), 2.5))
  expect_identical(lapply(result$data, names), rep(list(c("g", "v")), 2L))
})

# The outer keys and cells the same call returns on the collected step, with
# each cell compared as a tibble; the dtplyr cells must be data.tables.
expect_collected_reference <- function(df, ...) {
  result <- nest_by_with_margins(dtplyr::lazy_dt(df), ...)
  reference <- nest_by_with_margins(dplyr::collect(dtplyr::lazy_dt(df)), ...)
  expect_true(all(vapply(
    result$data, inherits, logical(1), what = "data.table"
  )))
  cells <- function(x) {
    x <- tibble::as_tibble(dplyr::ungroup(x))
    x$data <- lapply(x$data, tibble::as_tibble)
    x
  }
  expect_identical(cells(result), cells(reference))
  invisible(result)
}

test_that("dtplyr nest_by_with_margins() nests by list-based fixed keys", {
  skip_if_suggest_absent("dtplyr")
  skip_if_suggest_absent("blob")
  keys <- list(
    numeric_version = numeric_version(c("1.0", "2.0", "1.0")),
    blob = blob::blob(as.raw(1L), as.raw(2L), as.raw(1L)),
    list = list(1L, "b", 1L)
  )
  for (type in names(keys)) {
    df <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5))
    df$k <- keys[[type]]
    result <- expect_collected_reference(df, .by = k)
    expect_identical(nrow(result), 2L, info = type)
    expect_identical(lapply(result$data, `[[`, "v"), list(c(1.5, 3.5), 2.5),
                     info = type)
  }
})

test_that("dtplyr nest_by_with_margins() nests a raw or list-based dimension", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5))
  df$z <- as.raw(c(1, 2, 1))
  result <- expect_collected_reference(df, .grouping = rollup(z))
  expect_identical(lapply(result$data, `[[`, "v"),
                   list(c(1.5, 3.5), 2.5, c(1.5, 2.5, 3.5)))

  df$z <- numeric_version(c("1.0", "2.0", "1.0"))
  result <- expect_collected_reference(df, .grouping = rollup(z))
  expect_identical(nrow(result), 3L)

  df$z <- list(1L, "b", 1L)
  result <- expect_collected_reference(
    df, .grouping = rollup(z), .margin_label = NULL
  )
  expect_identical(nrow(result), 3L)
})

test_that("a kept cube over a raw dimension keeps the cell order", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(
    z = as.raw(c(1, 2, 1)), h = c("x", "x", "y"), v = c(1.5, 2.5, 3.5)
  )
  result <- expect_collected_reference(
    df, .grouping = cube(z, h), .keep = TRUE, .id = "set"
  )
  expect_identical(names(result$data[[1L]]), c("z", "h", "v"))
})

test_that("dtplyr nest_with_margins() still refuses a raw key or dimension", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(z = as.raw(c(1, 2, 1)), v = c(1.5, 2.5, 3.5))
  expect_error(
    dplyr::collect(nest_with_margins(dtplyr::lazy_dt(df), .by = z)),
    "type 'raw'"
  )
  expect_error(
    dplyr::collect(
      nest_with_margins(dtplyr::lazy_dt(df), .grouping = rollup(z))
    ),
    "type 'raw'"
  )
})

test_that("dtplyr nest_with_margins() still refuses list-based keys", {
  skip_if_suggest_absent("dtplyr")
  skip_if_suggest_absent("blob")
  keys <- list(
    numeric_version = numeric_version(c("1.0", "2.0", "1.0")),
    blob = blob::blob(as.raw(1L), as.raw(2L), as.raw(1L)),
    list = list(1L, "b", 1L)
  )
  for (type in names(keys)) {
    df <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5))
    df$k <- keys[[type]]
    expect_error(
      dplyr::collect(nest_with_margins(dtplyr::lazy_dt(df), .by = k)),
      "type 'list'", info = type
    )
  }
})

test_that("dtplyr nest_with_margins() still refuses list-based dimensions", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5))
  df$z <- numeric_version(c("1.0", "2.0", "1.0"))
  df$L <- list(1L, "b", 1L)
  expect_error(
    dplyr::collect(
      nest_with_margins(dtplyr::lazy_dt(df), .grouping = rollup(z))
    ),
    "Invalid input", class = "rlang_error"
  )
  expect_error(
    dplyr::collect(nest_with_margins(
      dtplyr::lazy_dt(df), .grouping = rollup(L), .margin_label = NULL
    )),
    "Invalid input", class = "rlang_error"
  )
})

test_that("a raw key nests factor and labelled columns as the reference", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(z = as.raw(c(1, 2, 1, 2)), v = c(1.5, 2.5, 3.5, 4.5))
  df$f <- factor(c("a", NA, "b", "a"), levels = c("a", "b", NA),
                 exclude = NULL)
  df$p <- factor(c("x", "y", "x", "y"), levels = c("y", "x", "w"))
  attr(df$v, "label") <- "Value"
  result <- expect_collected_reference(df, .by = z)
  expect_identical(levels(result$data[[1L]]$f), c("a", "b", NA))
  expect_identical(attr(result$data[[1L]]$v, "label"), "Value")
  expect_collected_reference(df, .by = z, .grouping = rollup(f))
  result <- expect_collected_reference(
    df, .by = z, .grouping = rollup(p), .keep = TRUE
  )
  expect_identical(levels(result$p), c("y", "x", "w", "Total"))
})

test_that("a grouped dtplyr step with a raw group nests as the reference", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(
    z = as.raw(c(1, 2, 1)), p = c("x", "y", "y"), v = c(1.5, 2.5, 3.5)
  )
  result <- nest_by_with_margins(
    dplyr::group_by(dtplyr::lazy_dt(df), z), .grouping = rollup(p)
  )
  reference <- nest_by_with_margins(
    dplyr::group_by(df, z), .grouping = rollup(p)
  )
  expect_identical(result$z, reference$z)
  expect_identical(result$p, reference$p)
  expect_identical(
    lapply(result$data, `[[`, "v"), lapply(reference$data, `[[`, "v")
  )
})

test_that("a raw key does not admit a step whose metadata is unsafe", {
  skip_if_suggest_absent("dtplyr")
  calls <- 0L
  double_it <- function(x) {
    calls <<- calls + 1L
    x * 2
  }
  df <- data.frame(z = as.raw(c(1, 2, 1)), v = c(1.5, 2.5, 3.5))
  step <- dplyr::mutate(dtplyr::lazy_dt(df), w = double_it(v))
  expect_error(
    nest_by_with_margins(step, .by = z),
    "Can't safely determine column metadata", fixed = TRUE,
    class = "marginplyr_error"
  )
  expect_identical(calls, 0L)
})

test_that("a raw key with an empty payload nests as the deferred fold", {
  skip_if_suggest_absent("dtplyr")
  raw <- nest_by_with_margins(
    dtplyr::lazy_dt(data.frame(z = as.raw(c(1, 2, 1)))), .by = z
  )
  deferred <- nest_by_with_margins(
    dtplyr::lazy_dt(data.frame(z = c("x", "y", "x"))), .by = z
  )
  expect_identical(lapply(raw$data, dim), list(c(2L, 0L), c(1L, 0L)))
  expect_identical(raw$data, deferred$data)
})

# The step is collected for nesting, but a refusal its schema decides comes
# first, so the step never runs (#2007).
test_that("a schema refusal on a collected dtplyr step runs no step", {
  skip_if_suggest_absent("dtplyr")
  runs <- 0L
  counted <- function(v) {
    runs <<- runs + 1L
    v > 0
  }
  df <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5))
  df$l <- list(1L, "b", 1L)
  df$r <- as.raw(c(1, 2, 1))
  step <- dplyr::filter(dtplyr::lazy_dt(df), counted(v))
  expect_error(
    nest_by_with_margins(step, .grouping = rollup(g, l), .margin_label = "All"),
    "list-column Margin dimensions", class = "marginplyr_error"
  )
  expect_error(
    nest_by_with_margins(step, .grouping = rollup(g, r), .margin_label = NULL),
    "typed-missing", class = "marginplyr_error"
  )
  expect_identical(runs, 0L)
})
