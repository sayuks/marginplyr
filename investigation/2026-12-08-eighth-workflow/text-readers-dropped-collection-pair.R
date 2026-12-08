# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A function that reads its argument's text sees c() without the caller's
# pair (rejected as a defect; #1975 corrects ADR 0019's sentence).
Sys.setenv(LANGUAGE = "en")
# A pair around a c()/list() call (one of ADR 0019's three dropped-pair
# exceptions) is removed from the caller's expression even though nothing in it
# is rewritten. A function that reads its argument's syntax -- tibble()'s and
# data.frame()'s automatic column names, deparse(substitute()) -- then returns
# a different value from dplyr::summarise() given the same expression.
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
  tibble_name = rlang::quo(sum(tibble::tibble((c(v)))[["(c(v))"]])),
  data_frame_name = rlang::quo(sum(data.frame((c(v)))[["X.c.v.."]])),
  substitute_label = rlang::quo(label_of((c(v))))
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
  got0 <- tryCatch(as.data.frame(collect(summarise_with_margins(d, s = !!q)))$s,
                   error = function(e) paste("ERROR:", conditionMessage(e)))
  cat("observed summarise_with_margins(.grouping = NULL):", got0, "\n")
}
