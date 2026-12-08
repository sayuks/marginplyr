# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A function that reads its argument's text sees one pair where the caller
# wrote two (rejected as a defect; #1975).
Sys.setenv(LANGUAGE = "en")
# Two pairs the caller wrote around one call come back as one after the
# summary walk rebuilds the call (ADR 0019: one pair goes back however many
# were read through), although nothing inside is rewritten. A function that
# reads its argument's syntax -- tibble()'s automatic column name,
# deparse(substitute()), stopifnot()'s message -- then returns a different
# value from dplyr::summarise() given the same expression.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
args <- commandArgs(TRUE)
if (length(args) == 0L) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (mode in c("data.frame", "tibble", "data.table", "dtplyr")) {
    cat("\n######## ", mode, "\n")
    out <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), mode), stdout = TRUE, stderr = TRUE)
    cat(grep("^OMP", out, value = TRUE, invert = TRUE), sep = "\n")
  }
  quit(status = 0)
}
d0 <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
d <- switch(args[1], data.frame = d0, tibble = tibble::as_tibble(d0),
            data.table = data.table::as.data.table(d0), dtplyr = dtplyr::lazy_dt(d0))
label_of <- function(x) deparse(substitute(x))
cases <- list(
  tibble_name = rlang::quo(sum(tibble::tibble(((v * 2)))[["((v * 2))"]])),
  substitute_label = rlang::quo(label_of(((v + 1)))),
  stopifnot_message = rlang::quo(tryCatch(stopifnot(((sum(v) < 0))), error = function(e) nchar(conditionMessage(e))))
)
for (nm in names(cases)) {
  q <- cases[[nm]]
  cat("\n== ", rlang::as_label(q), "\n")
  native <- tryCatch({
    by_g <- as.data.frame(collect(summarise(d, s = !!q, .by = g)))
    by_g <- by_g[order(by_g$g), ]
    grand <- as.data.frame(collect(summarise(d, s = !!q)))
    c(by_g$s, grand$s)
  }, error = function(e) paste("ERROR:", conditionMessage(e)))
  cat("expected (dplyr::summarise at (g) then ()):", native, "\n")
  got <- tryCatch(
    as.data.frame(collect(summarise_with_margins(d, s = !!q, .grouping = rollup(g), .sort = "last")))$s,
    error = function(e) paste("ERROR:", conditionMessage(e)))
  cat("observed summarise_with_margins(rollup(g)):  ", got, "\n")
}
