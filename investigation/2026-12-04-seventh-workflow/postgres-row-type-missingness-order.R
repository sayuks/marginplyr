# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On PostgreSQL's native path a labelled row-typed dimension's missingness
# term reads the pre-label column (#1923).
if (!all(nzchar(vapply(c("RPostgres", "dbplyr"), function(p) system.file(package = p), "")))) { cat("RPostgres, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
if (!nzchar(Sys.getenv("PGHOST"))) { cat("PGHOST is not set; nothing run. Set PGHOST, PGPORT, PGUSER and PGDATABASE for a PostgreSQL server.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 2 (lane pgtypes2): on PostgreSQL's native GROUPING SETS path, the
# Margin order's missingness term is folded into the labelling SELECT, where
# PostgreSQL binds a name inside an ORDER BY expression to the FROM-clause
# (pre-label) column. A composite value whose fields are all NULL is `IS NULL`
# there, so its detail row "(,)" sorts as a missing value, while the same call
# under the portable adapter, and the documented key over the displayed text,
# sort it as the non-missing string it is.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
con <- DBI::dbConnect(RPostgres::Postgres())
sch <- "hunt_pgtypes2_cand2"
ex <- function(s) invisible(DBI::dbExecute(con, s))
tryCatch({
  ex(paste0("DROP SCHEMA IF EXISTS ", sch, " CASCADE")); ex(paste0("CREATE SCHEMA ", sch)); ex(paste0("SET search_path = ", sch))
  ex("CREATE TYPE comp AS (a int, b text)")
  ex("CREATE TABLE t (comp comp, v int)")
  ex("INSERT INTO t VALUES (ROW(1,'x'), 1), (ROW(NULL,NULL), 2), (ROW(2,NULL), 4), (NULL, 8)")
  tb <- tbl(con, "t")
  print(DBI::dbGetQuery(con, "SELECT CAST(ROW(NULL,NULL)::comp AS TEXT) AS displayed, ROW(NULL,NULL)::comp IS NULL AS value_is_null, CAST(ROW(NULL,NULL)::comp AS TEXT) IS NULL AS displayed_is_null"))
  drop <- tb |> summarize_with_margins(s = sum(v, na.rm = TRUE), .grouping = rollup(comp), .sort = "last") |> collect()
  keep <- tb |> summarize_with_margins(s = sum(v, na.rm = TRUE), .grouping = rollup(comp), .sort = "last", .duplicates = "keep") |> collect()
  cat("\nmarginplyr native path  (.duplicates = 'drop'):", paste(drop$comp, collapse = " | "), "\n")
  cat("marginplyr portable path (.duplicates = 'keep'):", paste(keep$comp, collapse = " | "), "\n")
  cat("\n-- native control: per-grain group_by(), as.character(), union_all(), arrange() by the documented key; no marginplyr\n")
  g1 <- tb |> group_by(comp) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop") |> mutate(comp = as.character(comp), bit = 0L)
  g2 <- tb |> summarise(s = sum(v, na.rm = TRUE)) |> mutate(comp = "Total", bit = 1L)
  nat <- union_all(g1, g2) |> arrange(bit, as.integer(is.na(comp)), comp) |> collect()
  cat("native documented key                        :", paste(nat$comp, collapse = " | "), "\n")
  cat("\nEXPECTED (key over the result's own text column; '(,)' is not missing):", paste(nat$comp, collapse = " | "), "\n")
  cat("OBSERVED native path:", paste(drop$comp, collapse = " | "), "  identical to expected:", identical(drop$comp, nat$comp), "\n")
  cat("\n-- the rendered ORDER BY of the native path (the IS NULL term sits in the SELECT that computes the label)\n")
  cat(dbplyr::sql_render(tb |> summarize_with_margins(s = sum(v, na.rm = TRUE), .grouping = rollup(comp), .sort = "last")), "\n")
}, error = function(e) print(e), finally = { ex(paste0("DROP SCHEMA IF EXISTS ", sch, " CASCADE")); DBI::dbDisconnect(con) })
invisible(0)
