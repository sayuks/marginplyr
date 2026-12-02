# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On DuckDB the share dialect question is rendered in the private
# connection's dialect (#1889). An argument 2.0.0 or 1.5.6 selects a duckdb
# library from the package cache directory.
if (!all(nzchar(vapply(c("duckdb", "dbplyr"), function(p) system.file(package = p), "")))) { cat("duckdb, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
# cand-1: on a dbplyr dialect that subclasses duckdb_connection, the share
# dialect question is asked on `DBI::dbConnect(con@driver)`, a plain
# duckdb_connection carrying a different dialect, and the answer is recorded
# under the caller's dialect. A converting dialect's share is then calculated.
#
# Rscript cand-1.R [installed|2.0.0|1.5.6]
args <- commandArgs(TRUE)
ver <- if (length(args) >= 1) args[[1]] else "installed"
if (ver != "installed") .libPaths(c(file.path(tools::R_user_dir("marginplyr", "cache"), "duckdb-2-compatibility", ver), .libPaths()))
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(dplyr); library(duckdb)})
cat("duckdb", format(packageVersion("duckdb")), " dbplyr", format(packageVersion("dbplyr")), "\n")
options(marginplyr.audit_sql = TRUE)

# A dbplyr backend that extends duckdb's connection class and translates sum()
# so that it converts its argument to a number (the dbplyr-backend pattern:
# subclass the connection, register a sql_translation method).
setClass("my_duck", contains = "duckdb_connection")
registerS3method("sql_translation", "my_duck", function(con) {
  base <- NextMethod()
  agg <- base$aggregate
  agg$sum <- function(x, na.rm = FALSE) dbplyr::sql_expr(SUM(TRY_CAST(!!x %AS% DOUBLE)))
  dbplyr::sql_variant(base$scalar, agg, base$window)
}, envir = asNamespace("dbplyr"))

con <- new("my_duck", DBI::dbConnect(duckdb::duckdb(shared_home = FALSE)))
DBI::dbWriteTable(con, "t", data.frame(g = c("a", "b", "a"), w = c("1", "2", "x")))

sibling <- DBI::dbConnect(con@driver)  # what probe_share_dialect() opens
cat("\nDialect of the caller's connection:  ", class(dbplyr::sql_dialect(con)), "\n")
cat("Dialect of DBI::dbConnect(con@driver):", class(dbplyr::sql_dialect(sibling)), "\n")
DBI::dbDisconnect(sibling)

cat("\n-- Native control 1: the share question in the caller's dialect, on the caller's connection\n")
nq <- summarise(tbl(con, dbplyr::sql("SELECT 1 AS z"), vars = "z"), p = sum("x", na.rm = TRUE))
print(dbplyr::sql_render(nq))
print(tryCatch(collect(nq), error = function(e) paste("raised:", conditionMessage(e))))
cat("-> the dialect converts (a number came back, no error)\n")

cat("\n-- Native control 2: the source summary over a string column in the caller's dialect\n")
print(collect(arrange(summarise(tbl(con, "t"), s = sum(w, na.rm = TRUE), .by = g), g)))
cat("-> strings converted, 'x' silently dropped; no error\n")

cat("\n-- Expected (CONTEXT.md, Converting dialect): the share is refused unless .check_share_source = FALSE\n")
cat("-- Observed:\n")
r <- tryCatch(
  collect(summarise_with_margins(tbl(con, "t"), s = sum(w, na.rm = TRUE),
                                 p = share_of_total(s), .grouping = rollup(g))),
  error = function(e) paste("REFUSED:", class(e)[1], conditionMessage(e)))
print(r)
rec <- last_sent_queries(include_result = FALSE, details = TRUE)
print(as.data.frame(rec[rec$purpose %in% c("share_dialect", "share_dialect_control"), c("purpose", "status", "sql")]))
cat("-> the question was asked as SUM('x') (duckdb_connection's translation), not SUM(TRY_CAST('x' AS DOUBLE))\n")
DBI::dbDisconnect(con)
