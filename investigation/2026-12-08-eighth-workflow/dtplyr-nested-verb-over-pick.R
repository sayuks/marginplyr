# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr a nested dplyr verb over the enclosing pick() is refused with
# dplyr's pick() stub error (#1974).
if (!all(nzchar(vapply(c("dtplyr", "data.table"), function(p) system.file(package = p), "")))) { cat("dtplyr, data.table not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# On a dtplyr step, a summary that passes the enclosing summary's pick() as the
# input of a nested dplyr data-mask verb is refused with dplyr's pick() stub
# error, where dtplyr's own summarise() returns the value. The same summary on
# a data frame or an eager data.table returns the native value.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
`%>%` <- magrittr::`%>%`
args <- commandArgs(TRUE)
if (length(args) == 0L) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (mode in c("dtplyr", "data.table", "data.frame")) {
    cat("\n######## ", mode, "\n")
    out <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), mode), stdout = TRUE, stderr = TRUE)
    cat(grep("^OMP", out, value = TRUE, invert = TRUE), sep = "\n")
  }
  quit(status = 0)
}
d0 <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
d <- switch(args[1], dtplyr = dtplyr::lazy_dt(d0),
            data.table = data.table::as.data.table(d0), data.frame = d0)
cases <- list(
  filter_prefix = rlang::quo(nrow(dplyr::filter(pick(v), v > 1))),
  filter_magrittr = rlang::quo(nrow(pick(v) %>% dplyr::filter(v > 1))),
  rewritten_pick_unshielded = rlang::quo(nrow(dplyr::filter(dplyr::pick(dplyr::all_of("v")), v > 1))),
  # native dtplyr refuses this one alike (control, not counted)
  summarise_inner = rlang::quo(dplyr::summarise(pick(v), m = max(v))$m)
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
  cat("expected (native summarise at (g) then ()):", native, "\n")
  got <- tryCatch(
    as.data.frame(collect(summarise_with_margins(d, s = !!q, .grouping = rollup(g), .sort = "last")))$s,
    error = function(e) paste("ERROR:", class(e)[1], "/", gsub("\n", " ", conditionMessage(e))))
  cat("observed summarise_with_margins(rollup(g)):", got, "\n")
  got_by <- tryCatch(
    as.data.frame(collect(summarise_with_margins(d, s = !!q, .by = g)))$s,
    error = function(e) paste("ERROR:", class(e)[1], "/", gsub("\n", " ", conditionMessage(e))))
  cat("observed summarise_with_margins(.by = g):", got_by, "\n")
}
if (identical(args[1], "dtplyr")) {
  cat("\n-- native dtplyr translation (dplyr::show_query):\n")
  print(dplyr::show_query(summarise(d, s = nrow(dplyr::filter(pick(v), v > 1)), .by = g)))
  built <- tryCatch(summarise_with_margins(d, s = nrow(dplyr::filter(pick(v), v > 1)), .by = g),
                    error = function(e) e)
  cat("\n-- marginplyr: error raised at", if (inherits(built, "error")) "construction" else "collect", "\n")
  if (!inherits(built, "error")) print(tryCatch(dplyr::show_query(built), error = function(e) conditionMessage(e)))
}
