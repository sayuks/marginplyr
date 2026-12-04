# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# With rlib_warning_verbosity = quiet an absorbed Arrow summary is read
# before the refusal (#1918).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 1: with rlang's documented `rlib_warning_verbosity = "quiet"` option set,
# an absorbed Arrow summary is read into R before the ADR 0025 refusal arrives.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(arrow, warn.conflicts = FALSE)})
Sys.setenv(LANGUAGE = "en")

# Count Arrow's reads of the input: abandon_ship() reads through dplyr::collect().
reads <- new.env(); reads$n <- 0L; reads$rows <- integer()
invisible(suppressMessages(trace("collect", where = asNamespace("dplyr"),
  tracer = function() reads$n <- reads$n + 1L,
  exit = function() reads$rows <- c(reads$rows, nrow(evalq(returnValue(), parent.frame()))),
  print = FALSE)))
observe <- function(label, expr) {
  reads$n <- 0L; reads$rows <- integer()
  r <- tryCatch(suppressWarnings(expr), error = identity)
  cat(sprintf("%-58s reads=%d rows=%s -> %s\n", label, reads$n,
              paste(reads$rows, collapse = ","),
              if (inherits(r, "error")) paste0("error <", class(r)[1], ">") else class(r)[1]))
  invisible(r)
}

tab <- arrow_table(data.frame(k = c("a", "a", "b"), s = c("x", "y", "z"),
                              v = c(1, 2, 3), wide = c("u", "u", "u")))

cat("Expected (ADR 0025): the refusal arrives 'before any row is read' -> reads=0, marginplyr_error\n\n")
cat("-- default verbosity --\n")
observe("native: summarise(tab, j = paste(s, collapse=','), .by=k)",
        summarise(tab, j = paste(s, collapse = ","), .by = k))
e0 <- observe("marginplyr: summarize_with_margins(..., rollup(k))",
        summarize_with_margins(tab, j = paste(s, collapse = ","), .grouping = rollup(k)))

options(rlib_warning_verbosity = "quiet")
cat("\n-- options(rlib_warning_verbosity = \"quiet\") --\n")
observe("native: summarise(tab, j = paste(s, collapse=','), .by=k)",
        summarise(tab, j = paste(s, collapse = ","), .by = k))
e1 <- observe("marginplyr: summarize_with_margins(..., rollup(k))",
        summarize_with_margins(tab, j = paste(s, collapse = ","), .grouping = rollup(k)))
cat("\nRefusal text under quiet (claims Arrow *would* read):\n", conditionMessage(e1), "\n")
options(rlib_warning_verbosity = NULL)

cat("\n-- options(warn = -1) does not have this effect (control) --\n")
options(warn = -1)
observe("marginplyr under warn = -1",
        summarize_with_margins(tab, j = paste(s, collapse = ","), .grouping = rollup(k)))
options(warn = 0)
