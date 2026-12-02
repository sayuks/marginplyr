# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# Rejected: an aggregate or operator the session defines ahead of pg_catalog
# changes labels and shares; dbplyr's own SQL is captured alike.
if (!all(nzchar(vapply(c("RPostgres", "dbplyr"), function(p) system.file(package = p), "")))) { cat("RPostgres, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
if (!nzchar(Sys.getenv("PGHOST"))) { cat("PGHOST is not set; nothing run. Set PGHOST, PGPORT, PGUSER and PGDATABASE for a PostgreSQL server.\n"); quit(status = 0L) }
# Candidate 2: on PostgreSQL, a caller function or operator reachable before
# pg_catalog on search_path replaces one the package writes unqualified into
# its own SQL (MAX for share denominators, * in the share numerator, = on the
# GROUPING() flag), and shares and Margin labels change with no condition,
# while the caller wrote only sum() and native dbplyr is unaffected.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
con <- DBI::dbConnect(RPostgres::Postgres())
sch <- "hunt_pgtypes_cand2"
ex <- function(s) invisible(DBI::dbExecute(con, s))
call_mp <- function(tb) tb |> summarize_with_margins(s = sum(v, na.rm = TRUE), p = share_of_parent(s), .grouping = rollup(g, h)) |> collect() |> arrange(g, h)
call_native <- function(tb) {
  leaf <- tb |> group_by(g, h) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop")
  sub <- tb |> group_by(g) |> summarise(sp = sum(v, na.rm = TRUE), .groups = "drop")
  # per-grain summaries on the same session, hand division in R
  left_join(leaf, sub, by = "g") |> collect() |> mutate(p = as.numeric(s) / as.numeric(sp)) |> arrange(g, h)
}
run <- function() {
  ex(paste0("DROP SCHEMA IF EXISTS ", sch, " CASCADE")); ex(paste0("CREATE SCHEMA ", sch)); ex(paste0("SET search_path = ", sch, ", public"))
  ex("CREATE TABLE t (g text, h text, v integer)")
  ex("INSERT INTO t VALUES ('a','x',1), ('a','y',3), ('b','x',4)")
  tb <- tbl(con, "t")
  cat("== default search_path: marginplyr\n"); print(as.data.frame(call_mp(tb)))

  # A caller aggregate max(bigint) (here: pg_catalog's max plus 100), with
  # pg_catalog listed explicitly after the caller's schema.
  ex(paste0("CREATE FUNCTION ", sch, ".plus100(bigint) RETURNS bigint LANGUAGE sql IMMUTABLE AS 'SELECT $1 OPERATOR(pg_catalog.+) 100'"))
  ex(paste0("CREATE AGGREGATE ", sch, ".max(bigint) (sfunc = int8larger, stype = bigint, finalfunc = ", sch, ".plus100)"))
  ex(paste0("SET search_path = ", sch, ", pg_catalog, public"))
  cat("\nsearch_path:", DBI::dbGetQuery(con, "SHOW search_path")[[1]], "\n")
  cat("\n== shadowed max(bigint): marginplyr (the call writes only sum())\n"); mp <- call_mp(tb); print(as.data.frame(mp))
  cat("\n== same session: native dbplyr per-grain summaries and the caller's own division\n"); nat <- call_native(tb); print(as.data.frame(nat))
  cat("\nEXPECTED Parent share of single child b/x: 1; a/x: 0.25\n")
  cat("OBSERVED b/x:", mp$p[mp$g == "b" & mp$h == "x"], " a/x:", mp$p[mp$g == "a" & mp$h == "x"], "\n")
  cat("NATIVE   b/x:", nat$p[nat$g == "b" & nat$h == "x"], " a/x:", nat$p[nat$g == "a" & nat$h == "x"], "\n")
  ex(paste0("SET search_path = ", sch, ", public"))
  ex(paste0("DROP AGGREGATE ", sch, ".max(bigint)")); ex(paste0("DROP FUNCTION ", sch, ".plus100(bigint)"))

  # A caller operator =(integer, integer): the GROUPING() flag test in the
  # label CASE goes through it, so no row is labelled.
  ex(paste0("CREATE FUNCTION ", sch, ".alwaysfalse(integer, integer) RETURNS boolean LANGUAGE sql IMMUTABLE AS 'SELECT false'"))
  ex(paste0("CREATE OPERATOR ", sch, ".= (leftarg = integer, rightarg = integer, function = ", sch, ".alwaysfalse)"))
  ex(paste0("SET search_path = ", sch, ", pg_catalog, public"))
  cat("\n== shadowed =(integer, integer): marginplyr summary, default label\n")
  r <- tb |> summarize_with_margins(s = sum(v, na.rm = TRUE), .grouping = rollup(g, h)) |> collect()
  print(as.data.frame(r))
  cat("== same session: native per-grain summaries\n")
  print(as.data.frame(tb |> group_by(g, h) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop") |> collect()))
  print(as.data.frame(tb |> group_by(g) |> summarise(s = sum(v, na.rm = TRUE), .groups = "drop") |> collect()))
  cat("EXPECTED margin rows labelled 'Total'; OBSERVED labels in h:", paste(r$h, collapse = ","), "\n")
  ex(paste0("SET search_path = ", sch, ", public"))
}
tryCatch(run(), error = function(e) print(e), finally = {
  DBI::dbExecute(con, "SET search_path = \"$user\", public")
  DBI::dbExecute(con, paste0("DROP SCHEMA IF EXISTS ", sch, " CASCADE"))
  DBI::dbDisconnect(con)
})
