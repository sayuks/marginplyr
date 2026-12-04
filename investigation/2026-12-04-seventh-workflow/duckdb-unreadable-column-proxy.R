# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On DuckDB a column R cannot receive fails every Margin verb, named or not
# (#1921).
if (!all(nzchar(vapply(c("duckdb", "dbplyr"), function(p) system.file(package = p), "")))) { cat("duckdb, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(DBI)})
options(warn = -1)
con <- dbConnect(duckdb::duckdb(shared_home = FALSE))
dbExecute(con, "CREATE TABLE u AS SELECT 1 AS g, '0101'::BIT AS x, 10.0 AS v UNION ALL SELECT 2, '0110'::BIT, 20.0") |> invisible()
out <- function(label, expr) { r <- tryCatch(expr, error = function(e) paste("ERROR:", class(e)[1], gsub("\n", " / ", substr(conditionMessage(e), 1, 140)))); cat(sprintf("%-46s %s\n", label, if (is.character(r)) r else paste(capture.output(print(as.data.frame(r))), collapse = " | "))) }
out("native tbl(con, 'u')", tbl(con, "u"))
# the caller states the columns, so no field query is sent and x is never read
tb <- tbl(con, "u", vars = c("g", "x", "v"))
cat("rendered:", gsub("\n", " ", as.character(dbplyr::sql_render(tb))), "\n")
out("native group_by(g) |> summarise(sum(v))", tb |> group_by(g) |> summarise(s = sum(v, na.rm = TRUE)) |> collect())
out("summarize_with_margins(rollup(g))", summarize_with_margins(tb, s = sum(v, na.rm = TRUE), .grouping = rollup(g)) |> collect())
out("select(g, v) then summarize_with_margins", tb |> select(g, v) |> summarize_with_margins(s = sum(v, na.rm = TRUE), .grouping = rollup(g)) |> collect())
out("native after select(g, v)", tb |> select(g, v) |> group_by(g) |> summarise(s = sum(v, na.rm = TRUE)) |> collect())
out("expand_with_margins (carries x)", expand_with_margins(tb, .grouping = rollup(g)) |> collect())
