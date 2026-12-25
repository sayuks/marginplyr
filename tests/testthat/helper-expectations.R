# testthat's expectations of one value against another or against a constant,
# answering an identical pair before testthat prepares to print a difference.
# testthat prepares that for a passing comparison too.
#
# Only a pass is answered here: `waldo::compare()` finds no difference between
# values `identical()` accepts, unless an argument in `...`, or a `waldo_opts`
# attribute on a value, asks for more. Any other pair, and any call giving such
# an argument, goes to testthat's own function, whose verdict and message stand.
# The pass is testthat's own signal, so the number of expectations does not
# change.
#
# An argument is captured and evaluated as testthat does it, so `!!` written in
# one is read in the same place, and it is evaluated once.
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
  actual <- expectation_value(object)
  wanted <- expectation_value(expected)
  if (...length() == 0L && identical(actual, wanted)) {
    testthat::succeed()
    return(invisible(actual))
  }
  original(
    actual, wanted, ..., info = info,
    label = expectation_label(object, label),
    expected.label = expectation_label(expected, expected_label)
  )
}

expect_constant <- function(original, constant, object, info, label) {
  actual <- expectation_value(object)
  if (identical(actual, constant)) {
    testthat::succeed()
    return(invisible(actual))
  }
  original(actual, info = info, label = expectation_label(object, label))
}

expectation_value <- function(quo) {
  rlang::eval_bare(rlang::quo_get_expr(quo), rlang::quo_get_env(quo))
}

# The words testthat's own function puts in its message for the argument `quo`
# captures. testthat exports no way to get them without evaluating it again.
expectation_label <- function(quo, label) {
  if (!is.null(label)) {
    return(label)
  }
  get("expr_label", envir = asNamespace("testthat"))(rlang::quo_get_expr(quo))
}
