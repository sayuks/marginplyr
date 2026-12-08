# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On a dtplyr step a held grouping key read outside an aggregate returns one
# row per input row of the group (#1969).
if (!all(nzchar(vapply(c("dtplyr", "data.table"), function(p) system.file(package = p), "")))) { cat("dtplyr, data.table not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
# On dtplyr, a summary that reads a grouping key outside an aggregate, in a
# grouping set that holds that key, returns one row per input row of the group
# instead of one row per group. Each branch groups by private copies of the
# keys, so the caller's own `g` is the ungrouped column inside data.table's `j`;
# the SQL branches resolve such a read to the grouped value (#1930), dtplyr's
# do not, and data.table recycles the group's other summaries silently.
suppressPackageStartupMessages(library(dplyr))
show <- function(label, expr) {
  r <- tryCatch(as.data.frame(collect(expr)),
                error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e))))
  cat("--", label, "\n"); print(r); invisible(r)
}
d <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 4))
dt <- dtplyr::lazy_dt(d)

cat("EXPECTED: one row per group in every set that holds g -- either the group's value\n")
cat("  (native dtplyr summarise(), ADR 0044's reference; #1930's rule on SQL) or a refusal\n")
cat("  (local frame). ?summarize_with_margins: 'Each summary must return one value per group'.\n")
cat("  .by = g -> 2 rows (a: s=3, b: s=4); .by = g + rollup(h) -> 5 rows; rollup(g) -> a, b once each.\n\n")

nat <- show("NATIVE CONTROL: dtplyr summarise(.by = g)",
            summarise(dt, s = sum(v), x = paste0(g, "!"), .by = g))
show("NATIVE CONTROL: dtplyr summarise(.by = c(g, h))",
     summarise(dt, s = sum(v), x = paste0(g, "!"), .by = c(g, h)))
show("NATIVE CONTROL: dtplyr summarise(group_by(g))",
     summarise(group_by(dt, g), s = sum(v), x = paste0(g, "!")))
obs <- show("OBSERVED: fixed key, .by = g",
            summarize_with_margins(dt, s = sum(v), x = paste0(g, "!"), .by = g))
obs2 <- show("OBSERVED: fixed key + rollup(h)",
             summarize_with_margins(dt, s = sum(v), x = paste0(g, "!"), .by = g,
                                    .grouping = rollup(h)))
obs3 <- show("OBSERVED: held dimension, rollup(g) (the (g) grain rows; Total rows are the omitted-dimension grain)",
             summarize_with_margins(dt, s = sum(v), x = paste0(g, "!"), .grouping = rollup(g)))
show("OBSERVED: grouped dtplyr input, no .by",
     summarize_with_margins(group_by(dt, g), s = sum(v), x = paste0(g, "!")))
show("OBSERVED: formula in an if_else() arm, .by = g + rollup(h)",
     summarize_with_margins(dt, k = if_else(g == "a", sum(v) - (nchar(g) - 1), -(sum(v) - 1)),
                            .by = g, .grouping = rollup(h)))
cat("\nrows: native .by", nrow(nat), "| margin .by", nrow(obs), "| margin .by+rollup(h)", nrow(obs2),
    "| margin rollup(g) non-Total", sum(obs3$g != "Total"), "(expected 2, 5, 2)\n")
cat("sum(s) over the .by result: native", sum(nat$s), "| margin", sum(obs$s), "\n\n")

cat("COUNTEREVIDENCE: a non-scalar summary the caller wrote is multi-row natively too\n")
show("native dtplyr x = v", summarise(dt, x = v, .by = g))
show("margin dtplyr x = v", summarize_with_margins(dt, x = v, .by = g))
show("native dtplyr at the grand grain (no by): paste0(g)",
     summarise(dt, s = sum(v), x = paste0(g, "!")))

con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
tb <- copy_to(con, d, "d")
show("SAME CALL ON DUCKDB (.by = g + rollup(h)), default and portable adapter",
     summarize_with_margins(tb, s = sum(v, na.rm = TRUE), x = paste0(g, "!"), .by = g, .grouping = rollup(h)))
show("DUCKDB portable (.duplicates = 'keep', .id)",
     summarize_with_margins(tb, s = sum(v, na.rm = TRUE), x = paste0(g, "!"), .by = g,
                            .grouping = rollup(h), .duplicates = "keep", .id = "sid"))
DBI::dbDisconnect(con, shutdown = TRUE)
show("SAME CALL ON A LOCAL DATA FRAME (refused)",
     summarize_with_margins(d, s = sum(v), x = paste0(g, "!"), .by = g))
