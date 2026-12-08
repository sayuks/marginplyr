# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A sql() fragment naming the source relation's row identifier or table
# qualifier is refused on the portable adapter, whose key-copy derived table
# hides both (#1977). The PostgreSQL arm runs only when PGHOST is set.
if (!all(nzchar(vapply(c("duckdb", "RSQLite"), function(p) system.file(package = p), "")))) { cat("duckdb, RSQLite not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# the portable adapter's key-copy derived table
# (`SELECT *, g AS ..marginplyr_key_1 FROM tb`) hides the source relation's
# row identifier pseudo-column (SQLite/DuckDB `rowid`, PostgreSQL `ctid`) and
# its table qualifier from a caller's sql() fragment, so a summary that a
# native per-grain summarise() and the native GROUPING SETS adapter both
# compute is refused by the database.
# Modes (re-invoked in fresh processes): sqlite, duckdb, pg.
mode <- commandArgs(TRUE)
if (length(mode) == 0L) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (m in c("sqlite", "duckdb", if (nzchar(Sys.getenv("PGHOST")) && nzchar(system.file(package = "RPostgres"))) "pg")) {
    out <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), m),
                   stdout = TRUE, stderr = TRUE)
    out <- out[!grepl("Missing values are always removed|na.rm = TRUE|displayed once every|^警告|^Warning message", out)]
    cat(out, sep = "\n")
  }
  quit(status = 0)
}
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
options(dplyr.summarise.inform = FALSE)
sql <- dbplyr::sql

d <- data.frame(g = c("a", "a", "b", "b"), v = c(1L, 2L, 4L, 8L))
schema <- NULL
if (mode == "duckdb") {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  DBI::dbWriteTable(con, "tb", d)
  tb <- tbl(con, "tb")
  rid <- "rowid"
  qual <- "tb.v"
  engine <- paste("duckdb", packageVersion("duckdb"))
} else if (mode == "pg") {
  con <- DBI::dbConnect(RPostgres::Postgres())
  schema <- paste0("hunt_r2sqlfrag_c2_", Sys.getpid())
  .drop <- function() try({DBI::dbExecute(con, paste0("DROP SCHEMA IF EXISTS ", schema, " CASCADE"))}, silent = TRUE)
  options(error = function() { .drop(); quit(status = 0) })
  DBI::dbExecute(con, paste0("CREATE SCHEMA ", schema))
  DBI::dbWriteTable(con, DBI::Id(schema = schema, table = "tb"), d)
  tb <- tbl(con, I(paste0(schema, ".tb")))
  rid <- "(ctid::text::point)[1]" # the tuple offset within its page (1..4 here)
  qual <- "tb.v"
  engine <- paste("PostgreSQL", DBI::dbGetQuery(con, "SHOW server_version")[[1]])
} else {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "tb", d)
  tb <- tbl(con, "tb")
  rid <- "rowid"
  qual <- "tb.v"
  engine <- paste("SQLite", RSQLite::rsqliteVersion()[[2]])
}
cat("\n=====", engine, "=====\n")
show <- function(x) {
  r <- tryCatch(as.data.frame(collect(x)),
                error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e))))
  if (is.data.frame(r) && "g" %in% names(r)) {
    r <- r[order(r$g == "Total", r$g), , drop = FALSE]
    rownames(r) <- NULL
  }
  print(r)
}
for (frag in c(paste0("MIN(", rid, ")"), paste0("SUM(", qual, ")"))) {
  f <- sql(frag)
  cat("\n## fragment:", frag, "\n")
  cat("Native control: dplyr::summarise() at each explicit grain, union_all():\n")
  show(union_all(
    summarise(group_by(tb, g), s = sum(v, na.rm = TRUE), r = f),
    mutate(summarise(tb, s = sum(v, na.rm = TRUE), r = f), g = "Total")
  ))
  cat("Observed: summarize_with_margins(.grouping = rollup(g)):\n")
  r1 <- summarize_with_margins(tb, s = sum(v, na.rm = TRUE), r = f, .grouping = rollup(g))
  show(r1)
  cat("  adapter:", if (grepl("GROUPING SETS", dbplyr::sql_render(r1))) "native" else "portable", "\n")
  cat("Same call, .duplicates = 'keep', .id = 'sid':\n")
  show(summarize_with_margins(tb, s = sum(v, na.rm = TRUE), r = f, .grouping = rollup(g),
                              .duplicates = "keep", .id = "sid"))
  cat("Same fragment, .grouping = NULL (no key copies):\n")
  show(summarize_with_margins(tb, s = sum(v, na.rm = TRUE), r = f, .grouping = NULL))
  cat("Same fragment, .by = g, .grouping = NULL (one grouping set, one key copy):\n")
  show(summarize_with_margins(tb, s = sum(v, na.rm = TRUE), r = f, .by = g, .grouping = NULL))
  cat("Same-composition control (a step the caller did NOT write): mutate(k = g) |> summarise(.by = k):\n")
  show(rename(summarise(mutate(tb, k = g), s = sum(v, na.rm = TRUE), r = f, .by = k), g = k))
}
if (mode == "pg") {
  DBI::dbExecute(con, paste0("DROP SCHEMA ", schema, " CASCADE"))
  left <- DBI::dbGetQuery(con, "SELECT nspname FROM pg_namespace WHERE nspname LIKE 'hunt_r2sqlfrag%'")
  cat("\nRemaining hunt_r2sqlfrag schemas after drop:", nrow(left), "\n")
}
DBI::dbDisconnect(con)
