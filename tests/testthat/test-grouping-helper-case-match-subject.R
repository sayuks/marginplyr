# A Grouping helper is a call, which dbplyr's translation of `case_match()`
# accepts as its subject, so the value it compiles to is parenthesized there
# (#1973). `rollup(a, b)` over `subject_input()` gives four `(a, b)` rows, two
# `(a)` rows and the Grand total, and `subject_rows()` orders them so: the
# expected values are the documented mask's in that order.

subject_input <- function() {
  data.frame(a = c("x", "x", "y", "y"), b = c("p", "q", "p", "q"),
             v = c(1, 2, 3, 4))
}

subject_rows <- function(query) {
  result <- as.data.frame(dplyr::collect(query))
  result <- result[order(is.na(result$a) + is.na(result$b), result$a,
                         result$b), ]
  rownames(result) <- NULL
  result
}

# Each subject's values over the seven rows, `(a, b)` rows first.
expected_subjects <- list(
  bit = c(rep("kept", 6L), "omitted"),
  id = c(rep("detail", 4L), rep("margin", 3L)),
  id_ab = c(rep("both", 4L), "a", "a", "none")
)

# The subjects: positional, named, parenthesized by the caller, and
# `grouping_id()` with and without columns.
subject_dots <- rlang::quos(
  bit = dplyr::case_match(grouping_bit(a), 0L ~ "kept", 1L ~ "omitted"),
  named = dplyr::case_match(.x = grouping_bit(a), 0L ~ "kept",
                            1L ~ "omitted"),
  paren = dplyr::case_match((grouping_bit(a)), 0L ~ "kept", 1L ~ "omitted"),
  id = dplyr::case_match(grouping_id(), 0L ~ "detail", .default = "margin"),
  id_ab = dplyr::case_match(grouping_id(a, b), 0L ~ "both", 1L ~ "a",
                            3L ~ "none")
)

expect_helper_subjects <- function(query) {
  result <- subject_rows(query)
  expect_identical(result$bit, expected_subjects$bit)
  expect_identical(result$named, expected_subjects$bit)
  expect_identical(result$paren, expected_subjects$bit)
  expect_identical(result$id, expected_subjects$id)
  expect_identical(result$id_ab, expected_subjects$id_ab)
}

test_that("a helper subject of case_match() returns its mask value on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, subject_input(), "subjects")

  expect_helper_subjects(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), !!!subject_dots,
    .grouping = rollup(a, b), .margin_label = NULL
  ))
  expect_helper_subjects(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), !!!subject_dots,
    .grouping = rollup(a, b), .margin_label = NULL, .id = "sid",
    .duplicates = "keep"
  ))
})

test_that("a helper subject of case_match() returns its mask value on SQLite", {
  skip_if_suggest_absent("RSQLite", "DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  source <- dplyr::copy_to(con, subject_input(), "subjects")

  expect_helper_subjects(summarize_with_margins(
    source, s = sum(v, na.rm = TRUE), !!!subject_dots,
    .grouping = rollup(a, b), .margin_label = NULL
  ))
})

# The wrap follows the helper the caller wrote, not the value it compiles to:
# a literal subject beside a helper in the same `case_match()` is refused, as
# dbplyr refuses it.
test_that("a literal case_match() subject beside a helper is still refused", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, subject_input(), "subjects")

  for (duplicates in c("drop", "keep")) {
    expect_error(
      dplyr::collect(summarize_with_margins(
        source, s = sum(v, na.rm = TRUE),
        x = dplyr::case_match(1L, 0L ~ 0L, .default = grouping_bit(a)),
        .grouping = rollup(a, b), .id = "sid", .duplicates = duplicates
      )),
      "must be a variable or function call",
      info = duplicates
    )
  }
})

# A pair the caller wrote around the whole `case_match()` call, with a helper
# subject first or named after the arms, and with no helper at all.
test_that("a parenthesized case_match() call reads its subject on DuckDB", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, subject_input(), "subjects")
  dots <- rlang::quos(
    outer = (dplyr::case_match(grouping_bit(a), 0L ~ "kept", 1L ~ "omitted")),
    outer_named = (dplyr::case_match(0L ~ "kept", 1L ~ "omitted",
                                     .x = grouping_bit(a))),
    no_helper = (dplyr::case_match(4 ~ "four", .default = "other",
                                   .x = max(v)))
  )

  for (duplicates in c("drop", "keep")) {
    result <- subject_rows(summarize_with_margins(
      source, s = sum(v, na.rm = TRUE), !!!dots, .grouping = rollup(a, b),
      .margin_label = NULL, .id = "sid", .duplicates = duplicates
    ))
    expect_identical(result$outer, expected_subjects$bit, info = duplicates)
    expect_identical(result$outer_named, expected_subjects$bit,
                     info = duplicates)
    expect_identical(
      result$no_helper,
      c("other", "other", "other", "four", "other", "four", "four"),
      info = duplicates
    )
  }
})

# A helper subject injected as a quosure: directly, through `{{ }}` in a
# wrapper, and named after the arms.
test_that("an injected helper subject of case_match() returns its mask value", {
  skip_if_suggest_absent("duckdb", "DBI")
  con <- duckdb_test_connection()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  source <- dplyr::copy_to(con, subject_input(), "subjects")
  summarize_flag <- function(flag, ...) {
    summarize_with_margins(
      source, s = sum(v, na.rm = TRUE),
      wrapped = dplyr::case_match({{ flag }}, 0L ~ "kept", 1L ~ "omitted"),
      injected = dplyr::case_match(!!rlang::quo(grouping_bit(a)), 0L ~ "kept",
                                   1L ~ "omitted"),
      named_last = dplyr::case_match(0L ~ "kept", 1L ~ "omitted",
                                     .x = !!rlang::quo(grouping_bit(a))),
      .grouping = rollup(a, b), .margin_label = NULL, ...
    )
  }

  for (duplicates in c("drop", "keep")) {
    result <- subject_rows(summarize_flag(
      grouping_bit(a), .id = "sid", .duplicates = duplicates
    ))
    expect_identical(result$wrapped, expected_subjects$bit, info = duplicates)
    expect_identical(result$injected, expected_subjects$bit, info = duplicates)
    expect_identical(result$named_last, expected_subjects$bit,
                     info = duplicates)
  }
  result <- subject_rows(summarize_flag(grouping_bit(a)))
  expect_identical(result$wrapped, expected_subjects$bit)
  expect_identical(result$injected, expected_subjects$bit)
})
