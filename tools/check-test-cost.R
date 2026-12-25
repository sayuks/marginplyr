#!/usr/bin/env Rscript
# What does each `test_that()` of one test file cost? Run from the package root
# on a test file you changed:
#
#   Rscript tools/check-test-cost.R test-<name>.R
#
# It lists each call above `limit` with its expectations. The listing fails
# nothing.

# CPU seconds, set for a file run alone on an idle Mac. A loaded machine spends
# more on the same test, so it lists more.
limit <- 2

file <- sub("^tests/testthat/", "", commandArgs(trailingOnly = TRUE))
if (length(file) != 1L || !grepl("^test-[A-Za-z0-9_-]+[.]R$", file) ||
      !file.exists(file.path("tests", "testthat", file))) {
  stop("Name one test file of tests/testthat, as in `test-<name>.R`.",
       call. = FALSE)
}

# This process's and its finished children's; Windows reports no children's.
cpu_seconds <- function() sum(proc.time()[-3L], na.rm = TRUE)

# Keeps one line for each `test_that()` above `limit`. The calls still open are
# a stack, since testthat reports a nested one inside its parent.
cost_reporter <- R6::R6Class(
  "TestCostReporter", inherit = testthat::Reporter,
  public = list(
    open = list(),
    listed = character(),
    failed = FALSE,
    start_test = function(context, test) {
      self$open <- c(
        list(list(started = cpu_seconds(), expectations = 0L)), self$open
      )
    },
    add_result = function(context, test, result) {
      if (inherits(result, c("expectation_failure", "expectation_error"))) {
        self$failed <- TRUE
      }
      if (length(self$open) > 0L &&
            inherits(result, c("expectation_success", "expectation_failure"))) {
        self$open[[1L]]$expectations <- self$open[[1L]]$expectations + 1L
      }
    },
    end_test = function(context, test) {
      call <- self$open[[1L]]
      self$open <- self$open[-1L]
      seconds <- cpu_seconds() - call$started
      if (seconds > limit) {
        self$listed <- c(self$listed, sprintf(
          "  %.1f CPU seconds, %d expectation%s: %s", seconds,
          call$expectations, if (call$expectations == 1L) "" else "s", test
        ))
      }
    }
  )
)$new()

# The reporter times the tests in the process that runs them.
Sys.setenv(TESTTHAT_PARALLEL = "false")
invisible(testthat::test_local(
  ".", filter = paste0("^", sub("^test-(.*)[.]R$", "\\1", file), "$"),
  reporter = testthat::MultiReporter$new(
    list(testthat::SummaryReporter$new(max_reports = Inf), cost_reporter)
  ),
  stop_on_failure = FALSE, stop_on_warning = FALSE
))

if (length(cost_reporter$listed) == 0L) {
  cat("No test_that() in ", file, " took more than ", limit,
      " CPU seconds.\n", sep = "")
} else {
  writeLines(c(
    paste0("More than ", limit, " CPU seconds in ", file, ":"),
    cost_reporter$listed,
    "Make each cheaper, or give its reason in one line in the pull request.",
    "A cheaper form keeps every distinct call, input and comparison; dropping",
    "a combination is a separate decision that needs its own reason.",
    "Read *Test seams* in design/architecture.md, and ask:",
    paste0("- Does a reference or a result computed inside a loop depend on ",
           "that loop's variable? If not, compute it outside."),
    "- Is a cell an exact duplicate of another?",
    "- Is anything computed that no expectation reads?"
  ))
}
if (cost_reporter$failed) {
  quit(status = 1L)
}
