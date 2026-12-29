# `is_time_limit_error()` is asserted directly, below the verbs' seam, because
# what it recognises is a condition R raises in the session's language, which
# no verb lets a test choose. The probe's use of it is asserted through the
# verbs in `test-share-backends.R`.

test_that("a translated time limit is recognised", {
  skip_if_not(
    exists("Sys.setLanguage", envir = baseenv()),
    "Sys.setLanguage() needs R 4.2.0"
  )
  # gettext ignores LANGUAGE while LC_MESSAGES is a C locale, as on CI's
  # C.UTF-8 runners, which `Sys.setLanguage()`'s own check does not see. glibc
  # reads the locale and macOS's libintl the variable, so both are set before
  # `Sys.setLanguage()` flushes the catalogue cache.
  if (sub("[.].*$", "", Sys.getlocale("LC_MESSAGES")) %in% c("C", "POSIX")) {
    withr::local_envvar(LC_MESSAGES = "en_US.UTF-8")
    withr::local_locale(c(LC_MESSAGES = "en_US.UTF-8"))
  }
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
    "driver:", time_limit_message()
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
      parent = simpleError(time_limit_message())
    ),
    class = c("marginplyr_test_guarded_wrapper", "error", "condition")
  )

  expect_true(is_time_limit_error(wrapper))
})

# Options under the prefix that rlang does not read, so a failure of this test
# leaves nothing set that fails a later one (#2198).
test_that("a caught time limit puts rlang's options back", {
  clear <- list(
    "rlang:::marginplyr_kept" = NULL, "rlang:::marginplyr_new" = NULL
  )
  withr::defer(options(clear))
  options("rlang:::marginplyr_kept" = "before")

  error <- catch_time_limited({
    options(
      "rlang:::marginplyr_kept" = "changed", "rlang:::marginplyr_new" = TRUE
    )
    expire_time_limit()
  })

  expect_true(is_time_limit_error(error))
  expect_identical(getOption("rlang:::marginplyr_kept"), "before")
  expect_null(getOption("rlang:::marginplyr_new"))
})

# The limit has not expired when the code ends, because one that has can be
# delivered before the error is raised.
test_that("a time limit the caught code ends within is cleared", {
  error <- catch_time_limited({
    setTimeLimit(elapsed = 0.5, transient = TRUE)
    stop("ended first")
  })
  deadline <- proc.time()[["elapsed"]] + 0.7
  delivered <- tryCatch({
    while (proc.time()[["elapsed"]] < deadline) NULL
    for (i in seq_len(1e4)) NULL
  }, error = identity)

  expect_identical(conditionMessage(error), "ended first")
  expect_null(delivered)
})

test_that("an interrupt pending as the code ends does not skip the restore", {
  withr::defer(options("rlang:::marginplyr_new" = NULL))

  caught <- tryCatch({
    with_rlang_options_restored({
      options("rlang:::marginplyr_new" = TRUE)
      suspendInterrupts(rlang::interrupt())
    })
    # R may defer delivery until the next interrupt check.
    Sys.sleep(0.001)
  }, interrupt = identity)

  expect_s3_class(caught, "interrupt")
  expect_null(getOption("rlang:::marginplyr_new"))
})
