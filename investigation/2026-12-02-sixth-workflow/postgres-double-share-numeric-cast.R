# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On PostgreSQL a share over a double precision summary is divided as NUMERIC
# (#1898, not planned).
if (!all(nzchar(vapply(c("RPostgres", "duckdb", "dbplyr"), function(p) system.file(package = p), "")))) { cat("RPostgres, duckdb, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
if (!nzchar(Sys.getenv("PGHOST"))) { cat("PGHOST is not set; nothing run. Set PGHOST, PGPORT, PGUSER and PGDATABASE for a PostgreSQL server.\n"); quit(status = 0L) }
# cand-2: PostgreSQL double precision shares divide 15-significant-digit NUMERIC casts, not the doubles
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
DBI::dbExecute(con, "CREATE TABLE t (a text, v double precision)")
DBI::dbExecute(con, "INSERT INTO t VALUES ('x', 1.000000000000004), ('y', 1), ('z', 12345678.123456789)")
tb <- tbl(con, "t")
q <- summarize_with_margins(tb, m = max(v), p = share_of_parent(m), tt = share_of_total(m), .grouping = rollup(a))
out <- as.data.frame(collect(q))
per <- as.data.frame(collect(summarise(group_by(tb, a), m = max(v, na.rm = TRUE))))
per <- per[order(per$a), ]
tot <- as.numeric(collect(summarise(tb, m = max(v, na.rm = TRUE)))$m)
cat("per-group collected doubles:\n"); print(per, digits = 17)
cat("\nexpected share_of_total = m / total (R double division of the collected values):\n"); print(setNames(per$m / tot, per$a), digits = 17)
cat("\nobserved share_of_total on PostgreSQL:\n"); print(setNames(out$tt[match(per$a, out$a)], per$a), digits = 17)
cat("\nrelative difference:\n"); print(setNames(out$tt[match(per$a, out$a)] / (per$m / tot) - 1, per$a), digits = 3)
cat("\nnative control, same connection: CAST(double precision AS NUMERIC) keeps 15 digits:\n")
print(DBI::dbGetQuery(con, "SELECT CAST(v AS NUMERIC)::text AS numeric_text, CAST(v AS double precision)::text AS float_text FROM t ORDER BY a"))
cat("\nnative control: double precision division itself:\n")
print(DBI::dbGetQuery(con, "SELECT a, v / (SELECT max(v) FROM t) AS p FROM t ORDER BY a"), digits = 17)
cat("\nsame call on DuckDB DOUBLE (control, exact):\n")
dcon <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
DBI::dbWriteTable(dcon, "t", data.frame(a = c("x", "y", "z"), v = c(1.000000000000004, 1, 12345678.123456789)))
d <- as.data.frame(collect(summarize_with_margins(tbl(dcon, "t"), m = max(v), tt = share_of_total(m), .grouping = rollup(a))))
print(setNames(d$tt[match(per$a, d$a)], per$a), digits = 17)
