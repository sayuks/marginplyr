# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On DuckDB a Total share's missing-Grand-total refusal arrives after the
# metadata statements (#1894, not planned). Starts one child process per arm;
# the PostgreSQL arm runs when PGHOST is set.
if (!all(nzchar(vapply(c("duckdb", "RSQLite", "dbplyr"), function(p) system.file(package = p), "")))) { cat("duckdb, RSQLite, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
# A share_of_total() whose .grouping, written with bare names, has no Grand
# total set: on DuckDB the refusal follows the catalog query and the zero-row
# read; on a dropped relation DuckDB's catalog error replaces the refusal.
# Controls: refusals decided from the same .grouping alone send nothing.
# Each case runs in its own fresh process (the script re-invokes itself).
cases <- list(
  no_grand_total = quote(summarize_with_margins(d, n = sum(x, na.rm = TRUE), s = share_of_total(n),
    .grouping = grouping_sets(a, b))),
  ctrl_parent_cube = quote(summarize_with_margins(d, n = sum(x, na.rm = TRUE), s = share_of_parent(n),
    .grouping = cube(a, b))),
  ctrl_duplicate_sets = quote(summarize_with_margins(d, n = sum(x, na.rm = TRUE),
    .grouping = grouping_sets(a, a))),
  ctrl_by_overlap = quote(summarize_with_margins(d, n = sum(x, na.rm = TRUE), .by = a,
    .grouping = rollup(a, b))),
  decided_unknown_source = quote(summarize_with_margins(d, n = sum(x, na.rm = TRUE), s = share_of_total(nope),
    .grouping = rollup(a, b))),
  ok_with_grand_total = quote(summarize_with_margins(d, n = sum(x, na.rm = TRUE), s = share_of_total(n),
    .grouping = grouping_sets(a, b, grouping_set())))
)
args <- commandArgs(TRUE)
if (length(args) == 0L) {
  self <- sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))
  cat("Expected (ADR 0005): every refusal below that is decided by `.grouping` alone is raised",
      "before any statement, as on SQLite/PostgreSQL; on a dropped relation the refusal itself arrives.\n\n")
  runs <- c(
    paste("duckdb", names(cases), "live"),
    paste("duckdb", names(cases), "dropped"),
    "sqlite no_grand_total live", if (nzchar(Sys.getenv("PGHOST"))) "postgres no_grand_total live"
  )
  for (run in runs) {
    out <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), strsplit(run, " ")[[1]]),
                   stdout = TRUE, stderr = TRUE)
    cat(grep("^\\[|^   ", out, value = TRUE), sep = "\n")
  }
  quit(status = 0)
}
bk <- args[[1]]; cs <- args[[2]]; state <- args[[3]]
df <- data.frame(p = c("P", "Q"), a = c("x", "y"), b = c("u", "v"), x = c(1, 2))
schema <- "hunt_shareplans_cand1"
con <- switch(bk,
  duckdb = DBI::dbConnect(duckdb::duckdb(shared_home = FALSE)),
  sqlite = DBI::dbConnect(RSQLite::SQLite(), ":memory:"),
  postgres = DBI::dbConnect(RPostgres::Postgres()))
if (bk == "postgres") {
  DBI::dbExecute(con, paste0("DROP SCHEMA IF EXISTS ", schema, " CASCADE"))
  DBI::dbExecute(con, paste0("CREATE SCHEMA ", schema))
  DBI::dbWriteTable(con, DBI::Id(schema = schema, table = "t"), df)
  d <- dplyr::tbl(con, I(paste0(schema, ".t")))
} else {
  DBI::dbWriteTable(con, "t", df)
  d <- dplyr::tbl(con, "t")
}
if (state == "dropped") invisible(DBI::dbExecute(con, "DROP TABLE t"))
options(marginplyr.audit_sql = TRUE)
res <- tryCatch({ eval(cases[[cs]]); "returned a lazy result" },
  error = function(e) paste0("<", class(e)[1], "> ", substr(gsub("\n", " | ", conditionMessage(e)), 1, 150)))
sq <- tryCatch(last_sent_queries(include_result = FALSE), error = function(e) conditionMessage(e))
cat(sprintf("[%s %s %s] %s\n   statements recorded before the outcome: %s\n", bk, cs, state, res,
  if (is.character(sq)) sq else if (nrow(sq) == 0L) "none" else paste(sq$purpose, collapse = ", ")))
if (bk == "postgres") {
  DBI::dbExecute(con, paste0("DROP SCHEMA ", schema, " CASCADE"))
  left <- DBI::dbGetQuery(con, "select count(*) as n from pg_namespace where nspname like 'hunt_shareplans%'")$n
  cat("   PostgreSQL schemas of this lane left:", left, "\n")
  DBI::dbDisconnect(con)
} else if (bk == "duckdb") {
  DBI::dbDisconnect(con, shutdown = TRUE)
} else {
  DBI::dbDisconnect(con)
}
