# testthat's expectations of one value against another or against a constant,
# answering an identical pair before testthat prepares to print a difference.
# testthat prepares that for a passing comparison too.
#
# Only a pass is answered here: `waldo::compare()` finds no difference between
# values `identical()` accepts, unless an argument in `...`, or a `waldo_opts`
# attribute on a value, asks for more. Any other pair, and any call giving such
# an argument, goes to testthat's own function.
expect_identical <- function(
  object, expected, info = NULL, label = NULL,
  # testthat's argument name.
  expected.label = NULL, # nolint: object_name_linter.
  ...
) {
  expect_same_value(
    testthat::expect_identical, rlang::enquo(object), rlang::enquo(expected),
    info, label, expected.label, ...
  )
}

expect_equal <- function(object, expected, ..., info = NULL, label = NULL,
                         # testthat's argument name.
                         expected.label = NULL) { # nolint: object_name_linter.
  expect_same_value(
    testthat::expect_equal, rlang::enquo(object), rlang::enquo(expected),
    info, label, expected.label, ...
  )
}

expect_true <- function(object, info = NULL, label = NULL) {
  expect_constant(
    testthat::expect_true, TRUE, rlang::enquo(object), info, label
  )
}

expect_false <- function(object, info = NULL, label = NULL) {
  expect_constant(
    testthat::expect_false, FALSE, rlang::enquo(object), info, label
  )
}

expect_null <- function(object, info = NULL, label = NULL) {
  expect_constant(
    testthat::expect_null, NULL, rlang::enquo(object), info, label
  )
}

expect_same_value <- function(original, object, expected, info, label,
                              expected_label, ...) {
  actual <- testthat::quasi_label(object, label, arg = "object")
  wanted <- testthat::quasi_label(expected, expected_label, arg = "expected")
  if (...length() == 0L && identical(actual$val, wanted$val)) {
    testthat::succeed()
    return(invisible(actual$val))
  }
  original(
    actual$val, wanted$val, ..., info = info, label = actual$lab,
    expected.label = wanted$lab
  )
}

expect_constant <- function(original, constant, object, info, label) {
  actual <- testthat::quasi_label(object, label, arg = "object")
  if (identical(actual$val, constant)) {
    testthat::succeed()
    return(invisible(actual$val))
  }
  original(actual$val, info = info, label = actual$lab)
}
