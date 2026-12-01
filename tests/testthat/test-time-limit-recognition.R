# `is_time_limit_error()` is asserted directly, below the verbs' seam, because
# what it recognises is a condition R raises in the session's language, which
# no verb lets a test choose. The probe's use of it is asserted through the
# verbs in `test-share-backends.R`.

test_that("a translated time limit is recognised", {
  skip_if_not(
    exists("Sys.setLanguage", envir = baseenv()),
    "Sys.setLanguage() needs R 4.2.0"
  )
  previous <- Sys.setLanguage("de")
  on.exit(Sys.setLanguage(previous), add = TRUE)
  skip_if_not(isTRUE(attr(previous, "ok")), "the language cannot be set")
  english <- "reached elapsed time limit"
  skip_if(
    identical(gettext(english, domain = "R"), english),
    "R has no translation of the time-limit message"
  )

  error <- catch_time_limited(expire_time_limit())

  expect_s3_class(error, "simpleError")
  expect_false(identical(conditionMessage(error), english))
  expect_true(is_time_limit_error(error))
})

test_that("a time limit is recognised as the parent of a wrapper", {
  limit <- simpleError(gettext("reached CPU time limit", domain = "R"))
  wrapper <- rlang::error_cnd(
    message = "Failed to collect lazy table.", parent = limit
  )

  expect_true(is_time_limit_error(wrapper))
})

test_that("an error only containing the time-limit message is not one", {
  error <- simpleError(paste(
    "driver:", gettext("reached elapsed time limit", domain = "R")
  ))

  expect_false(is_time_limit_error(error))
})

# The chain is read without dispatch: a wrapper's own `$` method, which a
# condition class is free to define, is code the predicate does not run.
test_that("a wrapper's `$` method is not run reading its chain", {
  local_mocked_s3_method(
    "$", "marginplyr_test_guarded_wrapper",
    function(x, name) stop("`$` was dispatched")
  )
  wrapper <- structure(
    list(
      message = "wrapper", call = NULL,
      parent = simpleError(gettext("reached elapsed time limit", domain = "R"))
    ),
    class = c("marginplyr_test_guarded_wrapper", "error", "condition")
  )

  expect_true(is_time_limit_error(wrapper))
})
