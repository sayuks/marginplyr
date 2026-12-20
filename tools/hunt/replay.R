#!/usr/bin/env Rscript
# Run test files and scripts against a hunt's private library, after an
# optional remedy patch applied in memory. `design/agents/bug-hunt.md` says
# when to run it.
#
#   Rscript tools/hunt/replay.R LIBRARY [--patch PATCH.R] FILE...
#
# PATCH.R is sourced once, before any FILE, in a child of the package
# namespace that binds `ns` to that namespace; it replaces a function with
# `utils::assignInNamespace("<name>", <function>, ns = ns)`. A FILE named
# `test-*.R` runs under testthat and is reported by counts; any other FILE is
# evaluated as `Rscript FILE` evaluates it. Each FILE starts without the names
# an earlier one bound. Exits 1 when a test failed or errored or a script
# raised.
#
# A script that calls `quit()` ends the run with its own status. testthat
# skips `skip_on_cran()` tests and snapshots unless the caller sets
# `NOT_CRAN=true`, under which a snapshot mismatch writes under `_snaps/`
# beside the test file.

# Everything runs inside `local()`: a name bound here would be read by the
# files (#2117).
local({
  args <- commandArgs(trailingOnly = TRUE)
  patch <- NULL
  if (length(args) >= 3L && args[[2L]] == "--patch") {
    patch <- normalizePath(args[[3L]], mustWork = TRUE)
    args <- args[-(2:3)]
  }
  if (length(args) < 2L) {
    stop(
      "Usage: Rscript tools/hunt/replay.R LIBRARY [--patch PATCH.R] FILE...",
      call. = FALSE
    )
  }
  library_path <- normalizePath(args[[1L]], mustWork = TRUE)
  # Absolute before anything runs, since testthat and a script may move the
  # working directory.
  files <- normalizePath(args[-1L], mustWork = TRUE)
  file_names <- basename(args[-1L])

  .libPaths(c(library_path, .libPaths()))
  # Loaded and not attached: `assignInNamespace()` leaves an attached copy of
  # an export as it was.
  ns <- loadNamespace("marginplyr")
  loaded <- normalizePath(getNamespaceInfo(ns, "path"))
  wanted <- file.path(library_path, "marginplyr")
  if (loaded != wanted) {
    stop("Loaded marginplyr from ", loaded, ", not from ", wanted,
         call. = FALSE)
  }
  if (!is.null(patch)) {
    sys.source(patch, envir = list2env(list(ns = ns), parent = ns))
  }

  before <- ls(globalenv(), all.names = TRUE)
  failed <- FALSE
  for (i in seq_along(files)) {
    if (grepl("^test-.*\\.R$", file_names[[i]])) {
      results <- try(testthat::test_file(
        files[[i]], package = "marginplyr", load_package = "installed",
        stop_on_failure = FALSE, reporter = "silent"
      ))
      if (inherits(results, "try-error")) {
        cat(file_names[[i]], ": did not run\n", sep = "")
        failed <- TRUE
      } else {
        results <- as.data.frame(results)
        bad <- results$failed > 0L | results$error
        cat(sprintf(
          "%s: %d tests, %d failed or errored, %d skipped\n",
          file_names[[i]], nrow(results), sum(bad), sum(results$skipped)
        ))
        for (test in results$test[bad]) {
          # testthat records an error raised outside `test_that()` unnamed.
          if (is.na(test)) test <- "(code outside `test_that()`)"
          cat("  FAILED: ", test, "\n", sep = "")
        }
        failed <- failed || any(bad)
      }
    } else {
      # Inside `local()` R would hold every warning until the last FILE ends.
      old <- options(warn = 1)
      outcome <- try(source(files[[i]], local = FALSE, print.eval = TRUE))
      options(old)
      failed <- failed || inherits(outcome, "try-error")
    }
    rm(
      list = setdiff(ls(globalenv(), all.names = TRUE), before),
      envir = globalenv()
    )
  }
  quit(status = as.integer(failed))
})
