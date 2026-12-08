# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On SQL a Grouping helper as the subject of case_match() is refused by
# dbplyr's name-or-call check (#1973).
if (!all(nzchar(vapply(c("duckdb", "RSQLite", "dtplyr", "arrow"), function(p) system.file(package = p), "")))) { cat("duckdb, RSQLite, dtplyr, arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
dat <- data.frame(a = c("x", "x", "y", "y"), b = c("p", "q", "p", "q"), v = 1:4 + 0)
# Oracle: a rollup(a, b) result has the sets (a, b), (a), (); a is omitted only in the grand total.
# grouping_bit(a) is 0 for the first six rows and 1 for the Grand total.
expected <- c("kept", "kept", "kept", "kept", "kept", "kept", "omitted")
show <- function(label, thunk) {
  r <- tryCatch(thunk(), error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e))))
  cat(sprintf("%-46s %s\n", label, paste(if (is.data.frame(r)) r$r else r, collapse = ",")))
}
run <- function(src, expr, ...) {
  cl <- bquote(summarize_with_margins(src, tot = sum(v), r = .(expr), .grouping = rollup(a, b), .margin_label = NULL))
  cl <- as.call(c(as.list(cl), list(...)))
  collect(eval(cl))
}
subject <- quote(case_match(grouping_bit(a), 0L ~ "kept", 1L ~ "omitted"))
wrapped <- quote(case_match(as.integer(grouping_bit(a)), 0L ~ "kept", 1L ~ "omitted"))
cat("expected r:", paste(expected, collapse = ","), "\n")
show("local data frame", function() run(dat, subject))
con_d <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
td <- copy_to(con_d, dat, "d")
show("DuckDB native GROUPING SETS", function() run(td, subject))
show("DuckDB .duplicates='keep' (portable literal)", function() run(td, subject, .duplicates = "keep", .id = "id"))
show("DuckDB, helper wrapped in as.integer() (control)", function() run(td, wrapped))
con_s <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
ts <- copy_to(con_s, dat, "d")
show("SQLite portable", function() run(ts, subject))
show("SQLite, helper wrapped in as.integer() (control)", function() run(ts, wrapped))
pg <- if (nzchar(Sys.getenv("PGHOST")) && nzchar(system.file(package = "RPostgres"))) DBI::dbConnect(RPostgres::Postgres())
if (!is.null(pg)) {
  DBI::dbExecute(pg, "CREATE TEMP TABLE cand1 (a text, b text, v double precision)")
  DBI::dbWriteTable(pg, "cand1", dat, append = TRUE)
  tp <- tbl(pg, "cand1")
  show("PostgreSQL native GROUPING SETS", function() run(tp, subject))
  show("PostgreSQL, helper wrapped in as.integer() (control)", function() run(tp, wrapped))
  DBI::dbDisconnect(pg)
}
cat("\nNeighbour in the same package: an omitted dimension (a key read) as the case_match() subject works,\n",
    "because the rewrite parenthesises it for case_match() (R/grouping-adapter-union.R, resolve_sql_key_reads):\n", sep = "")
show("DuckDB: case_match(a, ...) on the omitted dim", function() {
  summarize_with_margins(td, tot = sum(v), r = case_match(a, "x" ~ "ex", "y" ~ "why", .default = "total"),
                         .grouping = rollup(a, b), .margin_label = NULL) |> collect()
})
cat("\nNative control: native dbplyr refuses a constant subject too, but accepts a call, which is what the helper is as written.\n")
show("DuckDB native: case_match(max(v), ...)", function() summarise(td, r = case_match(max(v), 4 ~ "four", .default = "other")) |> collect())
show("DuckDB native: case_match(1L, ...)", function() summarise(td, r = case_match(1L, 1L ~ "one", .default = "other")) |> collect())
