# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On SQLite and DuckDB the observed Margin-label check fails with dbplyr's
# raw error when a dimension named sum or as.character comes before another
# (#1915).
if (!all(nzchar(vapply(c("RSQLite", "duckdb", "dbplyr"), function(p) system.file(package = p), "")))) { cat("RSQLite, duckdb, dbplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 1: on a dbplyr input, `.check_margin_label = TRUE` fails with
# dbplyr's "variable created in the same summarise()" error when a Margin
# dimension is named `sum` (or `as.character`) and another labelled dimension
# follows it, although no value collides and the caller wrote no summarise.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
options(marginplyr.audit_sql = TRUE)
suppressPackageStartupMessages({library(dplyr); library(dbplyr)})
outcome <- function(expr) {
  tryCatch({ force(expr); "admitted" }, error = function(e) {
    paste0("ERROR <", paste(class(e), collapse = "/"), ">: ", gsub("\n", " | ", conditionMessage(e)))
  })
}
df <- data.frame(sum = c("p", "q", "q"), w = c("u", "v", "u"), v = 1:3)
cons <- list(
  sqlite = DBI::dbConnect(RSQLite::SQLite(), ":memory:"),
  duckdb = DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
)
for (b in names(cons)) {
  con <- cons[[b]]
  DBI::dbWriteTable(con, "t", df)
  t <- tbl(con, "t")
  cat("=====", b, "\n")
  # Independent oracle: does any value of either dimension equal "Total"?
  cat("oracle collisions (native count, as.character(dim) == 'Total'): sum =",
      collect(count(filter(t, as.character(sum) == "Total")))$n, ", w =",
      collect(count(filter(t, as.character(w) == "Total")))$n, "\n")
  cat("EXPECTED: admitted (no value equals the label)\n")
  cat("OBSERVED  summarize, cube(sum, w), check TRUE :",
      outcome(summarize_with_margins(t, n = n(), .grouping = cube(sum, w), .check_margin_label = TRUE)), "\n")
  cat("  statements recorded before the failure:", nrow(last_sent_queries(include_result = FALSE)), "\n")
  cat("OBSERVED  expand, cube(sum, w), check TRUE    :",
      outcome(expand_with_margins(t, .grouping = cube(sum, w), .check_margin_label = TRUE)), "\n")
  cat("controls:\n")
  cat("  same call, check FALSE                      :",
      outcome(collect(summarize_with_margins(t, n = n(), .grouping = cube(sum, w), .check_margin_label = FALSE))), "\n")
  cat("  same call, dimensions reordered cube(w, sum):",
      outcome(collect(summarize_with_margins(t, n = n(), .grouping = cube(w, sum), .check_margin_label = TRUE))), "\n")
  cat("  same call on the collected data frame       :",
      outcome(summarize_with_margins(collect(t), n = n(), .grouping = cube(sum, w), .check_margin_label = TRUE)), "\n")
  cat("  native dbplyr check written by a caller     :",
      outcome(collect(summarise(t, a = sum(as.character(sum) == "Total", na.rm = TRUE), b = sum(as.character(w) == "Total", na.rm = TRUE)))), "\n")
  cat("  native dbplyr, SAME output names marginplyr generates (sum =, w =) -- the step the caller did not write:\n   ",
      outcome(collect(summarise(t, sum = sum(as.character(sum) == "Total", na.rm = TRUE), w = sum(as.character(w) == "Total", na.rm = TRUE)))), "\n")
  cat("  a real collision in w is reported?          :",
      outcome(summarize_with_margins(t, n = n(), .grouping = cube(sum, w), .margin_label = "u", .check_margin_label = TRUE)), "\n")
  names2 <- df; names(names2)[1] <- "as.character"
  DBI::dbWriteTable(con, "t2", names2)
  cat("  dimension named as.character, check TRUE    :",
      outcome(summarize_with_margins(tbl(con, "t2"), n = n(), .grouping = cube(`as.character`, w), .check_margin_label = TRUE)), "\n")
  DBI::dbDisconnect(con)
}
