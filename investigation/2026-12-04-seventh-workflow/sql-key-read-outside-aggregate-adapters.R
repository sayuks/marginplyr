# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On SQL a summary that reads a grouping key outside an aggregate differs
# between the native and the portable adapter (#1930). The PostgreSQL arm
# runs only when PGHOST is set.
if (!all(nzchar(vapply(c("duckdb", "dbplyr"), function(p) system.file(package = p), "")))) { cat("duckdb, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 1 (lane r2adapters): a summary that reads a Margin dimension outside
# an aggregate returns NA on margin rows from the native GROUPING SETS adapter,
# while the portable adapter for the same call (.duplicates = "keep") and the
# local path refuse it. Runs DuckDB always; PostgreSQL when its socket answers.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))

df <- data.frame(d = c(10L, 9L, NA, 9L, 2L), g = c("a", "b", "a", NA, "b"),
                 v = c(1L, 2L, 4L, 8L, 16L))
attempt <- function(expr) {
  tryCatch(as.data.frame(collect(expr)),
           error = function(e) paste("ERROR:", gsub("\\s+", " ", substr(conditionMessage(e), 1, 260))))
}
arm <- function(con, label) {
  cat("\n########", label, "\n")
  tb <- tbl(con, "t")
  call_native <- summarize_with_margins(tb, s = sum(v, na.rm = TRUE), x = d * 2L,
                                        .grouping = rollup(d, g), .sort = "last", .id = "sid")
  call_keep <- summarize_with_margins(tb, s = sum(v, na.rm = TRUE), x = d * 2L,
                                      .grouping = rollup(d, g), .sort = "last",
                                      .duplicates = "keep", .id = "sid")
  cat("adapter of default call:  ",
      if (grepl("GROUPING SETS", paste(dbplyr::sql_render(call_native), collapse = " "))) "GROUPING SETS" else "UNION ALL", "\n")
  cat("adapter of .duplicates = 'keep':",
      if (grepl("GROUPING SETS", paste(dbplyr::sql_render(call_keep), collapse = " "))) "GROUPING SETS" else "UNION ALL", "\n")
  cat("\n-- observed, default call (native adapter):\n"); print(attempt(call_native))
  cat("\n-- observed, same call with .duplicates = 'keep' (portable: .id plus 'keep' numbers occurrences; the plan has no duplicate set):\n")
  print(attempt(call_keep))
  cat("\n-- native control: plain dbplyr at each grain of rollup(d, g) on the same connection\n")
  cat("grain (d, g):\n"); print(attempt(tb |> group_by(d, g) |> summarise(s = sum(v, na.rm = TRUE), x = d * 2L, .groups = "drop")))
  cat("grain (d):\n"); print(attempt(tb |> group_by(d) |> summarise(s = sum(v, na.rm = TRUE), x = d * 2L)))
  cat("grain ():\n"); print(attempt(tb |> summarise(s = sum(v, na.rm = TRUE), x = d * 2L)))
}

cat("Expected (?summarize_with_margins: 'Each summary must return one value per group';",
    "?margin_verbs: the portable query has 'the same result'): the default call and the",
    ".duplicates = 'keep' call agree -- both refuse at the grain () where `d` is not a group,",
    "as the local path and per-grain dbplyr do.\n")
cat("\n-- local data frame, same call:\n")
print(tryCatch(summarize_with_margins(df, s = sum(v, na.rm = TRUE), x = d * 2L,
                                      .grouping = rollup(d, g), .sort = "last"),
               error = function(e) paste("ERROR:", gsub("\\s+", " ", substr(conditionMessage(e), 1, 200)))))

con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "t", df)
arm(con, paste("DuckDB", packageVersion("duckdb")))
DBI::dbDisconnect(con, shutdown = TRUE)

pg <- if (nzchar(Sys.getenv("PGHOST")) && nzchar(system.file(package = "RPostgres"))) tryCatch(DBI::dbConnect(RPostgres::Postgres()), error = function(e) NULL)
if (!is.null(pg)) {
  sch <- "hunt_r2adapters_cand1"
  DBI::dbExecute(pg, sprintf("DROP SCHEMA IF EXISTS %s CASCADE", sch))
  DBI::dbExecute(pg, sprintf("CREATE SCHEMA %s", sch))
  DBI::dbExecute(pg, sprintf("SET search_path TO %s", sch))
  DBI::dbWriteTable(pg, "t", df)
  try(arm(pg, "PostgreSQL"))
  DBI::dbExecute(pg, sprintf("DROP SCHEMA %s CASCADE", sch))
  print(DBI::dbGetQuery(pg, "select nspname from pg_namespace where nspname like 'hunt_r2adapters%'"))
  DBI::dbDisconnect(pg)
} else cat("\n(PostgreSQL socket not reachable; PostgreSQL arm skipped)\n")
invisible(0)
