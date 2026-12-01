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

test_that("dtplyr nest_with_margins() still refuses a raw key", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(z = as.raw(c(1, 2, 1)), v = c(1.5, 2.5, 3.5))
  expect_error(
    dplyr::collect(nest_with_margins(dtplyr::lazy_dt(df), .by = z)),
    "type 'raw'"
  )
})
