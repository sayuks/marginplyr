# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A grouped Arrow input whose select() dropped a grouping column fails with
# Arrow's own error and no Package condition (#2108).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
# An Arrow query grouped by y and k whose select() leaves k out of names().
# Arrow keeps k as a group (group_vars() reports it, its own summarise() and
# collect() use it), as dplyr's select() on a grouped frame re-adds a grouping
# column. The Margin verbs read names() for the input's columns and reach an
# internal backstop, a bare stop(), for a documented call.
suppressPackageStartupMessages(library(dplyr))
d <- tibble(y = c(1, 1, 2, 2), k = c("p", "q", "p", "q"), r = c("E", "W", "E", "W"), v = c(1, 2, 3, 4))
p <- tempfile(); dir.create(p); arrow::write_parquet(d, file.path(p, "a.parquet"))
inputs <- list(
  table = function() arrow::arrow_table(d),
  dataset = function() arrow::open_dataset(p))
shapes <- list(
  select_positive = function(a) a |> group_by(y, k) |> select(y, r, v),
  select_negative = function(a) a |> group_by(y, k) |> select(-k),
  select_other = function(a) a |> group_by(k) |> select(r, v))
dims <- list(select_positive = quote(rollup(r)), select_negative = quote(rollup(r)),
             select_other = quote(rollup(r)))
show <- function(e) tryCatch(paste(capture.output(print(as.data.frame(e))), collapse = "\n"),
  error = function(c) paste0("ERROR [", class(c)[1], "] ", conditionMessage(c)))
for (i in names(inputs)) for (s in names(shapes)) {
  up <- shapes[[s]](inputs[[i]]())
  cat("\n==", i, s, "| group_vars:", group_vars(up), "| names:", names(up), "\n")
  cat("native collect names:", names(collect(up)), "\n")
  cat("summarize_with_margins: ", show(collect(rlang::inject(summarize_with_margins(up, z = n(), .grouping = !!dims[[s]])))), "\n")
  cat("expand_with_margins: ", show(names(collect(rlang::inject(expand_with_margins(up, .grouping = !!dims[[s]]))))), "\n")
}
