# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On PostgreSQL grouping_id(a, b) / 2L differs between the native and the
# portable path (rejected: ADR 0033).
if (!all(nzchar(vapply(c("RPostgres"), function(p) system.file(package = p), "")))) { cat("RPostgres not installed; nothing run.\n"); quit(status = 0L) }
if (!nzchar(Sys.getenv("PGHOST"))) { cat("PGHOST is not set; nothing run. Set PGHOST, PGPORT, PGUSER and PGDATABASE for a PostgreSQL server.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
dat <- data.frame(a = c("x", "x", "y", "y"), b = c("p", "q", "p", "q"), v = 1:4 + 0)
# rollup(a, b) masks, last argument least significant: 0 (a,b), 1 (a), 3 (grand total).
# Oracle: R arithmetic on the mask. Row order below is (a,b) x4, (a) x2, grand total.
cat("expected grouping_id(a, b) / 2L (R arithmetic on masks 0,0,0,0,1,1,3):", paste(c(0, 0, 0, 0, 0.5, 0.5, 1.5), collapse = ","), "\n")
pg <- DBI::dbConnect(RPostgres::Postgres())
DBI::dbExecute(pg, "CREATE TEMP TABLE cand2 (a text, b text, v double precision)")
DBI::dbWriteTable(pg, "cand2", dat, append = TRUE)
tp <- tbl(pg, "cand2")
one <- function(label, ...) {
  q <- summarize_with_margins(tp, tot = sum(v), half = grouping_id(a, b) / 2L, mask = grouping_id(a, b),
                              .grouping = rollup(a, b), .margin_label = NULL, ...)
  sql <- paste(as.character(dbplyr::sql_render(q)), collapse = "\n")
  r <- suppressWarnings(collect(q)); r <- r[order(r$mask, r$a, r$b), ]
  form <- regmatches(sql, regexpr("[^\n]*AS \"half\"", sql))
  cat(sprintf("%-42s half = %-22s | SQL: %s\n", label, paste(r$half, collapse = ","), trimws(form)))
}
one("native GROUPING SETS (default)")
one(".duplicates = 'keep' (portable)", .duplicates = "keep")
cat("\nSame call, a different summary decides the path: an unrelated sum(v * grouping_bit(a)) beside it\n")
q2 <- summarize_with_margins(tp, tot = sum(v), tv = sum(v * grouping_bit(a)), half = grouping_id(a, b) / 2L,
                             mask = grouping_id(a, b), .grouping = rollup(a, b), .margin_label = NULL)
r2 <- suppressWarnings(collect(q2)); r2 <- r2[order(r2$mask, r2$a, r2$b), ]
cat("half =", paste(r2$half, collapse = ","), "\n")
cat("\nNative control, PostgreSQL's own two-argument GROUPING() (int4) on the same connection and table:\n")
print(DBI::dbGetQuery(pg, "SELECT a, b, GROUPING(a, b) AS mask, GROUPING(a, b) / 2 AS half FROM cand2 GROUP BY GROUPING SETS ((a, b), (a), ()) ORDER BY 3, 1, 2"))
DBI::dbDisconnect(pg)
