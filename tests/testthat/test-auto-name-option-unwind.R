# `dplyr_auto_name()` sets one of rlang's options for the label it reads, and
# a restore that a pending cancellation skips would change `rlang::as_label()`
# for the rest of the session. The shadows decide delivery
# (`helper-pending-interrupt.R`): the label leaves an interrupt pending as it
# returns, and `options()` and `suspendInterrupts()` deliver it on entry
# outside a suspension, so the option keeps its value only if the restore runs
# inside one.

test_that("a cancellation pending at exit follows the label option's restore", {
  withr::local_options(`rlang:::use_as_label_infix` = TRUE)
  shadow <- shadow_pending_interrupt(
    dplyr_auto_name, pends = "expression_label", polls = "options"
  )
  caught <- tryCatch({
    shadow$fn(quote(x + y))
    shadow$deliver()
  }, interrupt = identity)
  expect_s3_class(caught, "interrupt")
  expect_true(getOption("rlang:::use_as_label_infix"))
})
