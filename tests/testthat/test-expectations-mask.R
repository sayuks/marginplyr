# The message of the failure `code` signals, or "" where it passes.
failure_of <- function(code) {
  tryCatch({
    code
    ""
  }, expectation_failure = conditionMessage)
}

test_that("a masked expectation fails a differing pair as testthat does", {
  x <- c(a = 1)

  expect_match(failure_of(expect_identical(x, 2)), "identical")
  expect_identical(
    failure_of(expect_identical(x, 2)),
    failure_of(testthat::expect_identical(x, 2))
  )
  # Two values `all.equal()` takes for one.
  testthat::expect_failure(expect_identical(1, 1 + 1e-10))
  expect_identical(
    failure_of(expect_equal(sum(x), 2L, info = "note")),
    failure_of(testthat::expect_equal(sum(x), 2L, info = "note"))
  )
  expect_identical(
    failure_of(expect_equal("a", x, label = "this", expected.label = "that")),
    failure_of(testthat::expect_equal("a", x, label = "this",
                                      expected.label = "that"))
  )
  expect_identical(
    failure_of(expect_identical("a", x, info = "note", label = "this",
                                expected.label = "that")),
    failure_of(testthat::expect_identical("a", x, info = "note", label = "this",
                                          expected.label = "that"))
  )
  expect_identical(
    failure_of(expect_true(x[[1]] > 1)),
    failure_of(testthat::expect_true(x[[1]] > 1))
  )
  expect_identical(
    failure_of(expect_true(FALSE, info = "note", label = "this")),
    failure_of(testthat::expect_true(FALSE, info = "note", label = "this"))
  )
  expect_identical(
    failure_of(expect_false(TRUE, info = "note", label = "this")),
    failure_of(testthat::expect_false(TRUE, info = "note", label = "this"))
  )
  expect_identical(
    failure_of(expect_null(x)),
    failure_of(testthat::expect_null(x))
  )
  expect_identical(
    failure_of(expect_null(x, info = "note", label = "this")),
    failure_of(testthat::expect_null(x, info = "note", label = "this"))
  )
})

# `identical()` takes these two strings for one, and `ignore_encoding = FALSE`
# asks testthat to tell them apart.
test_that("a masked comparison passes an argument in `...` on to testthat", {
  utf8 <- "\u00e9"
  latin1 <- iconv(utf8, "UTF-8", "latin1")
  expect_true(identical(latin1, utf8))

  testthat::expect_failure(
    expect_identical(latin1, utf8, ignore_encoding = FALSE)
  )
  testthat::expect_failure(
    expect_equal(latin1, utf8, ignore_encoding = FALSE)
  )
})

test_that("a masked constant passes what testthat passes beyond identity", {
  testthat::expect_success(expect_true(c(a = TRUE)))
  testthat::expect_success(expect_false(structure(FALSE, class = "other")))
})

test_that("a masked expectation evaluates its argument once and returns it", {
  runs <- 0L
  next_run <- function() {
    runs <<- runs + 1L
    runs
  }
  wanted <- 2L

  expect_identical(withVisible(expect_identical(next_run(), 1L)),
                   list(value = 1L, visible = FALSE))
  testthat::expect_success(expect_true(TRUE))
  expect_identical(withVisible(expect_true(TRUE)),
                   list(value = TRUE, visible = FALSE))
  testthat::expect_failure(expect_equal(next_run(), 0))
  testthat::expect_failure(expect_true(next_run()))
  expect_identical(runs, 3L)
  testthat::expect_success(expect_identical(!!wanted, 2L))
})
