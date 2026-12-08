# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A caller's window clause in a sql() fragment is evaluated over every
# grouping set at once on the native GROUP BY GROUPING SETS adapter and per
# grouping set on the portable adapter (#1976). The PostgreSQL arm runs only
# when PGHOST is set.
if (!all(nzchar(vapply(c("duckdb", "RSQLite"), function(p) system.file(package = p), "")))) { cat("duckdb, RSQLite not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# a caller's window fragment (OVER ()) in a summary is evaluated
# over every grouping set at once on the native GROUPING SETS adapter, but per
# grouping set on the portable adapter and in a native per-grain summarise().
# Modes (re-invoked in fresh processes): duckdb, pg, sqlite.
mode <- commandArgs(TRUE)
if (length(mode) == 0L) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (m in c("duckdb", if (nzchar(Sys.getenv("PGHOST")) && nzchar(system.file(package = "RPostgres"))) "pg", "sqlite")) {
    out <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), m),
                   stdout = TRUE, stderr = TRUE)
    out <- out[!grepl("Missing values are always removed|na.rm = TRUE|displayed once every|^警告|^Warning message", out)]
    cat(out, sep = "\n")
  }
  quit(status = 0)
}
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
sql <- dbplyr::sql

d <- data.frame(g = c("a", "a", "b", "b"), h = c("x", "y", "x", "y"),
                v = c(1L, 2L, 4L, 8L))
schema <- NULL
if (mode == "duckdb") {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  DBI::dbWriteTable(con, "tb", d)
  tb <- tbl(con, "tb")
  engine <- paste("duckdb", packageVersion("duckdb"))
} else if (mode == "pg") {
  con <- DBI::dbConnect(RPostgres::Postgres())
  schema <- paste0("hunt_r2sqlfrag_c1_", Sys.getpid())
  DBI::dbExecute(con, paste0("CREATE SCHEMA ", schema))
  # Drop the schema even if a later step errors.
  options(error = function() {
    try(DBI::dbExecute(con, paste0("DROP SCHEMA IF EXISTS ", schema, " CASCADE")), silent = TRUE)
    quit(status = 0)
  })
  DBI::dbWriteTable(con, DBI::Id(schema = schema, table = "tb"), d)
  tb <- tbl(con, I(paste0(schema, ".tb")))
  engine <- paste("PostgreSQL", DBI::dbGetQuery(con, "SHOW server_version")[[1]])
} else {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "tb", d)
  tb <- tbl(con, "tb")
  engine <- paste("SQLite", RSQLite::rsqliteVersion()[[2]])
}
cat("\n=====", engine, "=====\n")
show <- function(x) {
  r <- tryCatch(as.data.frame(collect(x)),
                error = function(e) paste("ERROR:", conditionMessage(e)))
  if (is.data.frame(r)) {
    r <- r[order(r$g == "Total", r$g), , drop = FALSE]
    rownames(r) <- NULL
  }
  print(r)
}
# A hand-written share of the grand total: the grain's sum over the sum of
# every row the grain's query groups.
w <- sql("SUM(v) * 1.0 / SUM(SUM(v)) OVER ()")

cat("Expected (independent): within each grain the shares sum to 1:\n",
    "  g = a 3/15 = 0.2, b 12/15 = 0.8, Total 15/15 = 1\n")

cat("\nNative control: dplyr::summarise() at each explicit grain, union_all():\n")
show(union_all(
  summarise(group_by(tb, g), s = sum(v, na.rm = TRUE), p = w),
  mutate(summarise(tb, s = sum(v, na.rm = TRUE), p = w), g = "Total")
))

cat("\nObserved: summarize_with_margins(.grouping = rollup(g)) (default adapter):\n")
r1 <- summarize_with_margins(tb, s = sum(v, na.rm = TRUE), p = w,
                             .grouping = rollup(g))
show(r1)
cat("Adapter in the rendered SQL: ",
    if (grepl("GROUPING SETS", dbplyr::sql_render(r1))) "native GROUPING SETS" else "portable UNION ALL", "\n")

cat("\nSame call, .duplicates = 'keep', .id = 'sid' (portable adapter on DuckDB/PostgreSQL):\n")
r2 <- summarize_with_margins(tb, s = sum(v, na.rm = TRUE), p = w,
                             .grouping = rollup(g), .duplicates = "keep", .id = "sid")
show(r2)

cat("\nNeighbour: COUNT(*) OVER () under rollup(g, h) (number of rows in the grain):\n")
cat("  expected per grain: (g,h) 4, (g) 2, () 1\n")
r3 <- summarize_with_margins(tb, s = sum(v, na.rm = TRUE), n = sql("COUNT(*) OVER ()"),
                             .grouping = rollup(g, h))
print(tryCatch(as.data.frame(collect(r3)), error = function(e) conditionMessage(e)))
  cat("  native per-grain n (beside s = sum(v)):",
    paste(collect(summarise(group_by(tb, g, h), s = sum(v, na.rm = TRUE), n = sql("COUNT(*) OVER ()"), .groups = "drop"))$n, collapse = " "), "|",
    paste(collect(summarise(group_by(tb, g), s = sum(v, na.rm = TRUE), n = sql("COUNT(*) OVER ()")))$n, collapse = " "), "|",
    paste(collect(summarise(tb, s = sum(v, na.rm = TRUE), n = sql("COUNT(*) OVER ()")))$n, collapse = " "), "\n")

cat("\nNeighbour: .by = h with rollup(g):\n")
r4 <- summarize_with_margins(tb, s = sum(v, na.rm = TRUE), p = w, .by = h,
                             .grouping = rollup(g))
print(tryCatch(arrange(as.data.frame(collect(r4)), h, g), error = function(e) conditionMessage(e)))

if (mode != "sqlite") {
  cat("\nOpposing control: hand-written GROUP BY GROUPING SETS with the same fragment:\n")
  tbl_name <- if (is.null(schema)) "tb" else paste0(schema, ".tb")
  print(DBI::dbGetQuery(con, paste0(
    "SELECT g, SUM(v) AS s, SUM(v) * 1.0 / SUM(SUM(v)) OVER () AS p FROM ",
    tbl_name, " GROUP BY GROUPING SETS ((g), ()) ORDER BY g NULLS LAST")))
}
if (mode == "pg") {
  DBI::dbExecute(con, paste0("DROP SCHEMA ", schema, " CASCADE"))
  left <- DBI::dbGetQuery(con, "SELECT nspname FROM pg_namespace WHERE nspname LIKE 'hunt_r2sqlfrag%'")
  cat("\nRemaining hunt_r2sqlfrag schemas after drop:", nrow(left), "\n")
  DBI::dbDisconnect(con)
} else {
  DBI::dbDisconnect(con)
}
