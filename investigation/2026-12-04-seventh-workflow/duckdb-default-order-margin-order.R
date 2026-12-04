# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On DuckDB SET default_order = 'desc' reverses the Margin order; rejected,
# native arrange() of the documented key flips alike.
if (!all(nzchar(vapply(c("duckdb", "dbplyr"), function(p) system.file(package = p), "")))) { cat("duckdb, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(DBI)})
options(warn = -1)
con <- dbConnect(duckdb::duckdb(shared_home = FALSE))
dbExecute(con, "CREATE TABLE o AS SELECT * FROM (VALUES ('x','b',1.0),('x','a',2.0),('y','c',4.0),('y',NULL,8.0),('y','a',16.0)) AS t(k,d,v)") |> invisible()
tb <- tbl(con, "o")
f <- function(x) paste(ifelse(is.na(x), "NA", x), collapse = ",")
for (setting in c("default_order = 'asc'", "default_order = 'desc'", "default_null_order = 'nulls_first'")) {
  if (setting == "default_null_order = 'nulls_first'") dbExecute(con, "SET default_order = 'asc'") |> invisible()
  dbExecute(con, paste("SET", setting)) |> invisible()
  cat("==", setting, "\n")
  for (srt in c("last", "first")) {
    r <- summarize_with_margins(tb, s = sum(v, na.rm = TRUE), .by = k, .grouping = rollup(d), .sort = srt, .id = "id") |> collect()
    cat(sprintf("  .sort=%-5s k=%s d=%s id=%s\n", srt, f(r$k), f(r$d), f(r$id)))
  }
  e <- expand_with_margins(tb, .by = k, .grouping = rollup(d), .margin_label = NULL, .sort = "last", .id = "id") |> collect()
  cat(sprintf("  expand NULL .sort=last k=%s id=%s\n", f(e$k), f(e$id)))
  n1 <- tb |> group_by(k, d) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop") |> arrange(k, d) |> collect()
  n2 <- tb |> group_by(k, d) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop") |> arrange(is.na(k), k, is.na(d), d) |> collect()
  cat(sprintf("  native arrange(k, d)                     k=%s d=%s\n", f(n1$k), f(n1$d)))
  cat(sprintf("  native arrange(is.na(k), k, is.na(d), d) k=%s d=%s\n", f(n2$k), f(n2$d)))
}
cat("Expected for .sort = 'last' (contract): k=x,x,x,y,y,y,y d=a,b,Total,a,c,NA,Total; 'first' puts each Total row ahead of its rows\n")
dbDisconnect(con, shutdown = TRUE)
