# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A share across() whose .names yields .by or .groups fails with a bare error
# on SQLite and dtplyr (#1892).
if (!all(nzchar(vapply(c("dtplyr", "data.table", "RSQLite", "duckdb", "dbplyr"), function(p) system.file(package = p), "")))) { cat("dtplyr, data.table, RSQLite, duckdb, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
df <- data.frame(g = c("a","a","b","b"), h = c("x","y","x","y"), v = c(1,2,3,4))
con_s <- DBI::dbConnect(RSQLite::SQLite(), ":memory:"); DBI::dbWriteTable(con_s, "t", df)
con_d <- DBI::dbConnect(duckdb::duckdb()); DBI::dbWriteTable(con_d, "t", df)
inputs <- list(df = df, dtplyr = dtplyr::lazy_dt(df), sqlite = tbl(con_s, "t"), duckdb = tbl(con_d, "t"))
e <- function(x) tryCatch(x, error = function(e) paste0("ERROR[", class(e)[1], "]: ", substr(gsub("\n", " ", conditionMessage(e)), 1, 140)))
for (b in names(inputs)) {
  d <- inputs[[b]]
  cat("\n==", b, "\n")
  cat("-- share across(), .names = '.groups':\n")
  print(e(as.data.frame(collect(summarize_with_margins(d, total = sum(v), across(total, share_of_total, .names = ".groups"), .grouping = rollup(g), .check_share_source = FALSE)))))
  cat("-- control: ordinary across(), .names = '.groups' (same backend):\n")
  print(e(as.data.frame(collect(summarize_with_margins(d, across(v, sum, .names = ".groups"), .grouping = rollup(g))))))
  cat("-- control: share across(), .names = '.by' (same backend):\n")
  print(e(as.data.frame(collect(summarize_with_margins(d, total = sum(v), across(total, share_of_total, .names = ".by"), .grouping = rollup(g), .check_share_source = FALSE)))))
}
cat("\n== native dplyr control: dynamic .groups output on each backend\n")
for (b in c("df","dtplyr","sqlite","duckdb")) {
  cat(b, ": "); print(e(names(as.data.frame(collect(summarise(inputs[[b]], total = sum(v), across(total, ~ .x / 10, .names = ".groups")))))))
}
