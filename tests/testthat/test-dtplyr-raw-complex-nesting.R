# A raw or complex column reaches the union of a dtplyr nesting call's
# expanded rows, which data.table's `funion()` refuses by type (#1879).

# Outer keys as a plain tibble and each cell as a tibble, so a dtplyr result
# and the local result compare as values; dtplyr cells are data.tables. Rows
# are put in key order: within a grouping set dtplyr returns keys sorted and
# the local path in order of appearance, which this issue does not concern.
nesting_values <- function(result) {
  result <- dplyr::collect(result)
  result <- tibble::as_tibble(dplyr::ungroup(result))
  result$data <- lapply(result$data, tibble::as_tibble)
  result[vctrs::vec_order(result[setdiff(names(result), "data")]), ]
}

raw_complex_payloads <- function() {
  list(
    raw = as.raw(1:3),
    complex = complex(real = 1:3, imaginary = 3:1)
  )
}

test_that("dtplyr nesting takes a raw or complex payload under two sets", {
  skip_if_suggest_absent("dtplyr")
  for (type in names(raw_complex_payloads())) {
    df <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5))
    df$z <- raw_complex_payloads()[[type]]
    for (verb in list(nest_with_margins, nest_by_with_margins)) {
      expect_identical(
        nesting_values(verb(dtplyr::lazy_dt(df), .grouping = rollup(g))),
        nesting_values(verb(df, .grouping = rollup(g))),
        info = type
      )
    }
  }
})

test_that("dtplyr nesting returns the issue's raw cells", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5), z = as.raw(1:3))
  result <- dplyr::collect(
    nest_with_margins(dtplyr::lazy_dt(df), .grouping = rollup(g))
  )
  expect_identical(result$g, c("a", "b", "Total"))
  expect_identical(
    lapply(result$data, function(cell) cell$z),
    list(as.raw(c(1L, 3L)), as.raw(2L), as.raw(1:3))
  )
})

test_that("dtplyr nesting takes a raw or complex payload under a kept cube", {
  skip_if_suggest_absent("dtplyr")
  for (type in names(raw_complex_payloads())) {
    df <- data.frame(
      g = c("a", "b", "a"), h = c("x", "x", "y"), v = c(1.5, 2.5, 3.5)
    )
    df$z <- raw_complex_payloads()[[type]]
    for (verb in list(nest_with_margins, nest_by_with_margins)) {
      expect_identical(
        nesting_values(
          verb(dtplyr::lazy_dt(df), .grouping = cube(g, h), .keep = TRUE)
        ),
        nesting_values(verb(df, .grouping = cube(g, h), .keep = TRUE)),
        info = type
      )
    }
  }
})

test_that("dtplyr nesting takes a complex dimension under the default label", {
  skip_if_suggest_absent("dtplyr")
  df <- data.frame(
    z = complex(real = 1:3), g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5)
  )
  for (verb in list(nest_with_margins, nest_by_with_margins)) {
    expect_identical(
      nesting_values(verb(dtplyr::lazy_dt(df), .grouping = rollup(z))),
      nesting_values(verb(df, .grouping = rollup(z)))
    )
  }
})

test_that("dtplyr nesting keeps the native union for other columns", {
  skip_if_suggest_absent("dtplyr")
  dt_call <- utils::getFromNamespace("dt_call", "dtplyr")
  rendered <- function(df) {
    step <- nest_with_margins(
      dtplyr::lazy_dt(df), .grouping = cube(g, h), .keep = TRUE
    )
    paste(deparse(dt_call(step)), collapse = "\n")
  }
  df <- data.frame(g = c("a", "b"), h = c("x", "y"), v = c(1.5, 2.5))
  expect_match(rendered(df), "funion(", fixed = TRUE)
  expect_no_match(rendered(df), "bind_dtplyr_margin_rows", fixed = TRUE)
  df$z <- complex(real = 1:2)
  expect_no_match(rendered(df), "funion(", fixed = TRUE)
})

# The whole generated call for an input with no raw or complex column, which
# joins its branches by `funion()`. dtplyr's session counter in the source name
# is normalized.
test_that("dtplyr nesting generates the native call for other columns", {
  skip_if_suggest_absent("dtplyr")
  dt_call <- utils::getFromNamespace("dt_call", "dtplyr")
  df <- data.frame(g = c("a", "b"), h = c("x", "y"), v = c(1.5, 2.5))
  step <- nest_with_margins(
    dtplyr::lazy_dt(df, "df"), .grouping = cube(g, h), .keep = TRUE
  )
  expect_snapshot(
    writeLines(deparse(dt_call(step), width.cutoff = 80L)),
    transform = function(lines) gsub("_DT[0-9]+_", "_DT_", lines)
  )
})

test_that("bound dtplyr branches still refuse disagreeing column classes", {
  # Disagreeing branches are a construction defect, so the check is exercised
  # on the replacement for `funion()` directly.
  skip_if_suggest_absent("dtplyr")
  x <- data.table::data.table(g = "a", z = as.raw(1))
  expect_error(
    bind_dtplyr_margin_rows(x, data.table::data.table(g = 1, z = as.raw(2))),
    "class of column `g`", fixed = TRUE
  )
  expect_error(
    bind_dtplyr_margin_rows(x, data.table::data.table(z = as.raw(2), g = "b")),
    "column names or order", fixed = TRUE
  )
  expect_identical(
    nrow(bind_dtplyr_margin_rows(
      data.table::data.table(g = factor("a"), n = 1L),
      data.table::data.table(g = "b", n = 2)
    )),
    2L
  )
})

test_that("dtplyr expansion keeps data.table's raw and complex refusal", {
  skip_if_suggest_absent("dtplyr")
  for (type in names(raw_complex_payloads())) {
    df <- data.frame(g = c("a", "b", "a"))
    df$z <- raw_complex_payloads()[[type]]
    expect_error(
      dplyr::collect(
        expand_with_margins(dtplyr::lazy_dt(df), .grouping = rollup(g))
      ),
      paste0("unsupported column type found in x or y: [", type, "]"),
      fixed = TRUE
    )
  }
})

test_that("bound dtplyr branches keep a dimension's evaluated label", {
  # The first grouping set omits `v2`, and `rbindlist()` keeps the first
  # branch's attributes as `funion()` does (#1906).
  skip_if_suggest_absent("dtplyr")
  for (type in names(raw_complex_payloads())) {
    dt <- data.table::data.table(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5))
    data.table::set(dt, j = "z", value = raw_complex_payloads()[[type]])
    data.table::setattr(dt$v, "label", "Value")
    input <- dplyr::mutate(dtplyr::lazy_dt(dt), v2 = v * 2)
    for (verb in list(nest_with_margins, nest_by_with_margins)) {
      for (label in list("Total", NULL, NA_character_)) {
        result <- dplyr::collect(verb(
          input, .grouping = grouping_sets(g, v2), .margin_label = label
        ))
        expect_identical(
          attr(result$v2, "label", exact = TRUE), "Value",
          info = paste(type, format(label))
        )
      }
    }
  }
})
