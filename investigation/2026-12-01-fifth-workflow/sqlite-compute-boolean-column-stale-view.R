# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# SQLite compute() of a result with a `true` or `false` column is refused when
# the connection holds an unresolvable view (#1882).
if (!all(vapply(c("RSQLite", "DBI"), requireNamespace, logical(1), quietly = TRUE))) { cat("RSQLite, DBI not installed; nothing run.\n"); quit(status = 0L) }
# Candidate 2: SQLite compute() of a Margin result with a Boolean-word column
# (`true`/`false`) fails when the destination's schema holds any stale view
# (a view whose table was dropped, which SQLite allows), because marginplyr's
# second step, ALTER TABLE ... RENAME COLUMN, revalidates every view in the schema.
# Native compute() writes in one CREATE TABLE AS and succeeds.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(dbplyr)})
one <- function(x) substr(gsub("\\s+", " ", x), 1, 120)
setup <- function(stale) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "t", data.frame(g = c("a", "b", "a"), v = c(1, 2, 3)))
  if (stale == "main") {
    DBI::dbExecute(con, "CREATE TABLE old (z INT)"); DBI::dbExecute(con, "CREATE VIEW old_v AS SELECT z FROM old")
    DBI::dbExecute(con, "DROP TABLE old")   # SQLite allows this and keeps old_v
  } else if (stale == "temp") {
    DBI::dbExecute(con, "CREATE TEMP TABLE old (z INT)"); DBI::dbExecute(con, "CREATE TEMP VIEW old_v AS SELECT z FROM old")
    DBI::dbExecute(con, "DROP TABLE temp.old")
  }
  con
}
run <- function(label, stale, f) {
  con <- setup(stale)
  r <- tryCatch({o <- f(con); d <- collect(o); paste0("ok cols [", toString(names(d)), "] values [", toString(format(d[[2]])), "]")},
                error = function(e) paste("ERROR:", one(conditionMessage(e))))
  left <- toString(grep("^sqlite_stat", c(DBI::dbGetQuery(con, "SELECT name FROM sqlite_master WHERE type='table'")$name,
                                         DBI::dbGetQuery(con, "SELECT name FROM sqlite_temp_master WHERE type='table'")$name), value = TRUE, invert = TRUE))
  cat(sprintf("%-50s stale view: %-4s | %s | tables after: [%s]\n", label, stale, r, left))
  DBI::dbDisconnect(con)
}
cat("EXPECTED: every arm returns g = a, b, Total with true = 4, 2, 6 (the lazy result's rows);\n",
    "a stale view the result never reads does not change that.\n\n")
mp <- function(con, nm = "true") summarise_with_margins(tbl(con, "t"), !!nm := sum(v, na.rm = TRUE), .grouping = rollup(g))
for (stale in c("none", "main", "temp")) {
  run("marginplyr collect()", stale, function(con) mp(con))
  run("marginplyr compute(name = 'o', temporary = FALSE)", stale, function(con) compute(mp(con), name = "o", temporary = FALSE))
  run("marginplyr compute() (default, temporary)", stale, function(con) compute(mp(con)))
  run("marginplyr compute() of derived mutate()", stale, function(con) compute(mutate(mp(con), w = 1)))
  run("control: Margin column 's', persistent compute", stale, function(con) compute(mp(con, "s"), name = "o", temporary = FALSE))
  run("native per-grain compute, persistent", stale, function(con) compute(summarise(tbl(con, "t"), true = sum(v, na.rm = TRUE), .by = g), name = "o", temporary = FALSE))
  run("native union_all compute, persistent", stale, function(con) {
    s <- tbl(con, "t")
    compute(union_all(summarise(s, true = sum(v, na.rm = TRUE), .by = g),
                      select(mutate(summarise(s, true = sum(v, na.rm = TRUE)), g = "Total"), g, true)), name = "o", temporary = FALSE)
  })
  run("native union_all compute, temporary", stale, function(con) {
    s <- tbl(con, "t")
    compute(union_all(summarise(s, true = sum(v, na.rm = TRUE), .by = g),
                      select(mutate(summarise(s, true = sum(v, na.rm = TRUE)), g = "Total"), g, true)))
  })
  cat("\n")
}
cat("RSQLite", as.character(packageVersion("RSQLite")), "SQLite", RSQLite::rsqliteVersion()[[2]], "\n")
