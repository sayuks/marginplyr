# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On Arrow a missed absorption warning in a generated label mutation ends
# in a bare unbound-symbol error (#1917).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 2: when Arrow absorbs a generated Margin label transformation and the
# handler does not fire, Arrow re-evaluates mutate_margin_labels()'s call
# `dplyr::mutate(.data, !!!expressions)` in its own frame and fails on the unbound
# symbol `expressions`; the local-result guard (ADR 0025, #783 amendment) is never reached.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(arrow, warn.conflicts = FALSE)})
Sys.setenv(LANGUAGE = "en")

reads <- new.env(); reads$n <- 0L
invisible(suppressMessages(trace("collect", where = asNamespace("dplyr"),
  tracer = function() reads$n <- reads$n + 1L, print = FALSE)))
observe <- function(label, expr) {
  reads$n <- 0L
  r <- tryCatch(suppressWarnings(expr), error = identity)
  cat(sprintf("%-62s reads=%d -> %s\n", label, reads$n,
              if (inherits(r, "error")) paste0("<", paste(class(r), collapse = ","), ">: ",
                                               strsplit(conditionMessage(r), "\n")[[1]][1])
              else class(r)[1]))
  invisible(r)
}

# A Margin dimension named `.data`: Arrow cannot evaluate the generated
# `as.character()` label transformation and absorbs it (test-arrow-label-collection.R).
tab <- arrow_table(data.frame(.data = c("x", "y"), b = c("y", "z"), v = c(1, 2)))
spec <- rollup(all_of(c(".data", "b")))

cat("Expected (ADR 0025 #783 amendment): marginplyr_error 'Arrow cannot evaluate this Margin label transformation'\n\n")
cat("-- default verbosity: handler fires --\n")
observe("summarize_with_margins(tab, n = n(), .grouping = spec)", summarize_with_margins(tab, n = n(), .grouping = spec))
observe("expand_with_margins(tab, .grouping = spec)", expand_with_margins(tab, .grouping = spec))

cat("\n-- route 1: options(rlib_warning_verbosity = 'quiet') (rlang's documented option) --\n")
options(rlib_warning_verbosity = "quiet")
observe("summarize_with_margins(tab, n = n(), .grouping = spec)", summarize_with_margins(tab, n = n(), .grouping = spec))
observe("expand_with_margins(tab, .grouping = spec)", expand_with_margins(tab, .grouping = spec))
cat("control, same option, absorbed caller summary (run_summary injects since #1904):\n")
observe("summarize_with_margins(tab, j = paste(b, collapse=''), rollup(b))",
        summarize_with_margins(tab, j = paste(b, collapse = ""), .grouping = rollup(b)))
cat("native control, same option: Arrow's own mutate of the same two conversions (Arrow absorbs and answers):\n")
conv <- list(.data = quote(as.character(.data[[".data"]])), b = quote(as.character(.data[["b"]])))
nat <- observe("mutate(tab, !!!conv)  [.data then b converted]", mutate(tab, !!!conv))
print(nat)
options(rlib_warning_verbosity = NULL)

cat("\n-- route 2: the marker reworded, as #1904 simulated it --\n")
testthat::with_mocked_bindings(
  absorbing_warning_marker = function() "no Arrow warning is written with this text",
  .package = "marginplyr", {
    observe("summarize_with_margins(tab, n = n(), .grouping = spec)", summarize_with_margins(tab, n = n(), .grouping = spec))
    observe("expand_with_margins(tab, .grouping = spec)", expand_with_margins(tab, .grouping = spec))
  })

cat("\n-- a caller object named `expressions` is what Arrow's re-evaluation finds --\n")
options(rlib_warning_verbosity = "quiet")
expressions <- list(zzz = quote(stop("the caller's own `expressions` object was evaluated")))
observe("summarize_with_margins(tab, n = n(), .grouping = spec)", summarize_with_margins(tab, n = n(), .grouping = spec))
