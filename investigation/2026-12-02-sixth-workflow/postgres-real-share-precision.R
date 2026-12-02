# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On PostgreSQL a share over a real summary divides a double-precision
# numerator by a real denominator (#1887).
if (!all(nzchar(vapply(c("RPostgres", "dbplyr"), function(p) system.file(package = p), "")))) { cat("RPostgres, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
if (!nzchar(Sys.getenv("PGHOST"))) { cat("PGHOST is not set; nothing run. Set PGHOST, PGPORT, PGUSER and PGDATABASE for a PostgreSQL server.\n"); quit(status = 0L) }
# Candidate 1: on PostgreSQL, a share whose source summary is `real` (float4)
# is computed from a numerator and a denominator rounded differently, so a
# single-child Parent share is 1.000001 instead of 1.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
options(digits = 17, pillar.sigfig = 17)
con <- DBI::dbConnect(RPostgres::Postgres())
sch <- "hunt_pgtypes_cand1"
run <- function() {
  ex <- function(s) invisible(DBI::dbExecute(con, s))
  ex(paste0("DROP SCHEMA IF EXISTS ", sch, " CASCADE"))
  ex(paste0("CREATE SCHEMA ", sch))
  ex(paste0("SET search_path = ", sch, ", public"))
  ex("CREATE TABLE t (g text, h text, r real, d double precision)")
  # group 'b' has a single child, so its Parent share is x / x = 1 by definition
  ex("INSERT INTO t VALUES ('a','x',1000001,1000001), ('a','y',3,3), ('b','x',1000001,1000001)")
  tb <- tbl(con, "t")
  cat("server:", DBI::dbGetQuery(con, "SELECT version()")[[1]], "\n")
  cat("pg_typeof(sum(r)) =", DBI::dbGetQuery(con, "SELECT pg_typeof(sum(r))::text FROM t")[[1]],
      "; pg_typeof(sum(r) * 1) =", DBI::dbGetQuery(con, "SELECT pg_typeof(sum(r) * 1)::text FROM t")[[1]], "\n")
  print(DBI::dbGetQuery(con, "SELECT CAST(CAST(1000001 AS real) * 1 AS NUMERIC) AS numerator_cast, CAST(CAST(1000001 AS real) AS NUMERIC) AS denominator_cast"))

  cat("\n== marginplyr, real source, default .duplicates\n")
  mp <- tb |> summarize_with_margins(s = sum(r, na.rm = TRUE), p = share_of_parent(s), .grouping = rollup(g, h)) |> collect()
  print(as.data.frame(mp))
  cat("\n== marginplyr, real source, .duplicates = 'keep'\n")
  mpk <- tb |> summarize_with_margins(s = sum(r, na.rm = TRUE), p = share_of_parent(s), .grouping = rollup(g, h), .duplicates = "keep") |> collect()
  print(as.data.frame(mpk))
  cat("\n== marginplyr, real source, share_of_total within .by = g\n")
  mpt <- tb |> summarize_with_margins(s = sum(r, na.rm = TRUE), q = share_of_total(s), .by = g, .grouping = rollup(h)) |> collect()
  print(as.data.frame(mpt))
  cat("\n== marginplyr, double precision source (control column)\n")
  mpd <- tb |> summarize_with_margins(s = sum(d, na.rm = TRUE), p = share_of_parent(s), .grouping = rollup(g, h)) |> collect()
  print(as.data.frame(mpd))

  cat("\n== native oracle 1: per-grain dbplyr summaries, hand division in R\n")
  leaf <- tb |> group_by(g, h) |> summarise(s = sum(r, na.rm = TRUE), .groups = "drop") |> collect()
  sub <- tb |> group_by(g) |> summarise(sp = sum(r, na.rm = TRUE), .groups = "drop") |> collect()
  o <- left_join(leaf, sub, by = "g") |> mutate(p_hand = s / sp)
  print(as.data.frame(o))
  cat("\n== native control 2: the division done by PostgreSQL in native dbplyr (caller's own s / sp)\n")
  nat <- tb |> group_by(g, h) |> summarise(s = sum(r, na.rm = TRUE), .groups = "drop") |>
    left_join(tb |> group_by(g) |> summarise(sp = sum(r, na.rm = TRUE), .groups = "drop"), by = "g") |>
    mutate(p = s / sp) |> collect()
  print(as.data.frame(nat))
  cat("\n== counterevidence: dbplyr's own as.double() on PostgreSQL is CAST AS NUMERIC\n")
  nat_cast <- tb |> group_by(g, h) |> summarise(s = sum(r, na.rm = TRUE), .groups = "drop") |>
    left_join(tb |> group_by(g) |> summarise(sp = sum(r, na.rm = TRUE), .groups = "drop"), by = "g") |>
    mutate(p = as.double(s * 1L) / as.double(sp))
  cat(dbplyr::sql_render(nat_cast), "\n")
  print(as.data.frame(collect(nat_cast)))

  b_mp <- mp$p[mp$g == "b" & mp$h == "x"]
  cat("\nEXPECTED share_of_parent for the single child b/x: 1 (x / x)\n")
  cat("OBSERVED:", format(b_mp, digits = 17), "\n")
  cat("OBSERVED (.duplicates = 'keep'):", format(mpk$p[mpk$g == "b" & mpk$h == "x"], digits = 17), "\n")
  cat("OBSERVED share_of_total b/x within .by = g:", format(mpt$q[mpt$g == "b" & mpt$h == "x"], digits = 17), "\n")
  cat("OBSERVED a/x:", format(mp$p[mp$g == "a" & mp$h == "x"], digits = 17), " hand:", format(o$p_hand[o$g == "a" & o$h == "x"], digits = 17), "\n")
  cat("double precision column b/x:", format(mpd$p[mpd$g == "b" & mpd$h == "x"], digits = 17), "\n")
}
tryCatch(run(), error = function(e) print(e), finally = {
  DBI::dbExecute(con, paste0("DROP SCHEMA IF EXISTS ", sch, " CASCADE"))
  DBI::dbDisconnect(con)
})
