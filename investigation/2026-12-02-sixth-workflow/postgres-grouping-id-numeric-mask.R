# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On PostgreSQL's native grouping sets grouping_id() of two columns is
# numeric, so a bit operator on it is refused (#1897).
if (!all(nzchar(vapply(c("RPostgres", "dbplyr"), function(p) system.file(package = p), "")))) { cat("RPostgres, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
if (!nzchar(Sys.getenv("PGHOST"))) { cat("PGHOST is not set; nothing run. Set PGHOST, PGPORT, PGUSER and PGDATABASE for a PostgreSQL server.\n"); quit(status = 0L) }
# cand-1: grouping_id() reaches PostgreSQL as GROUPING(a) * 2.0 + GROUPING(b), a numeric, so bitwAnd() on it is refused by the database
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
schema <- paste0("hunt_r2ratio_cand", Sys.getpid())
con <- DBI::dbConnect(RPostgres::Postgres())
DBI::dbExecute(con, paste0("DROP SCHEMA IF EXISTS ", schema, " CASCADE"))
DBI::dbExecute(con, paste0("CREATE SCHEMA ", schema))
DBI::dbExecute(con, paste0("SET search_path = ", schema, ", pg_catalog"))
# a top-level on.exit() does not run under Rscript, so the schema is dropped from a finalizer at exit
reg.finalizer(globalenv(), function(e) {
  try(DBI::dbExecute(con, "RESET search_path"), silent = TRUE)
  try(DBI::dbExecute(con, paste0("DROP SCHEMA IF EXISTS ", schema, " CASCADE")), silent = TRUE)
  cat("schema remaining:", DBI::dbGetQuery(con, sprintf("select count(*) n from pg_namespace where nspname = '%s'", schema))$n, "\n")
  DBI::dbDisconnect(con)
}, onexit = TRUE)
df <- data.frame(a = c("x", "x", "y"), b = c("p", "q", "p"), v = c(1, 2, 3))
DBI::dbWriteTable(con, "t", df)
tb <- tbl(con, "t")
cat("expected (local data frame, same call):\n")
print(as.data.frame(summarize_with_margins(df, n = sum(v), low = bitwAnd(grouping_id(a, b), 1L), txt = as.character(grouping_id(a, b)), .grouping = rollup(a, b))))
cat("\nobserved on PostgreSQL:\n")
q <- summarize_with_margins(tb, n = sum(v, na.rm = TRUE), low = bitwAnd(grouping_id(a, b), 1L), .grouping = rollup(a, b))
print(tryCatch(as.data.frame(collect(q)), error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e)))))
q2 <- summarize_with_margins(tb, n = sum(v, na.rm = TRUE), txt = as.character(grouping_id(a, b)), btxt = as.character(grouping_bit(a)), .grouping = rollup(a, b))
print(as.data.frame(collect(q2)))
cat("\nrendered fragment:\n"); print(grep("GROUPING\\(\"a\"\\) \\*", strsplit(as.character(dbplyr::sql_render(q)), "\n")[[1]], value = TRUE))
cat("\nnative control, same connection, the same mask written with integer weights:\n")
print(DBI::dbGetQuery(con, 'SELECT (GROUPING("a") * 2 + GROUPING("b")) & 1 AS low FROM t GROUP BY GROUPING SETS (("a","b"),("a"),())'))
cat("native control with the package's weight text:\n")
print(tryCatch(DBI::dbGetQuery(con, 'SELECT (GROUPING("a") * 2.0 + GROUPING("b")) & 1 AS low FROM t GROUP BY GROUPING SETS (("a","b"),("a"),())'), error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e)))))
