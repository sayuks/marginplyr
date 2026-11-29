# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# The share dialect answer is measured on one connection and recorded for its
# dialect (#1857, closed as not planned). Shown on two in-memory DuckDB
# databases; the hunt measured the same on PostgreSQL 17 with an aggregate
# sum(text) on the search path.
if (!length(commandArgs(TRUE))) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (order in c("macro-first", "plain-first")) {
    cat("=====", order, "=====\n")
    writeLines(system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), order), stdout = TRUE, stderr = FALSE))
  }
  quit(status = 0L)
}
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
if (!requireNamespace("duckdb", quietly = TRUE)) { cat("duckdb is not installed; nothing run.\n"); quit(status = 0L) }
open <- function(macro) {
  con <- DBI::dbConnect(duckdb::duckdb())
  DBI::dbWriteTable(con, "t", data.frame(g = c("a", "a", "b"), x = c(1, 2, 3)))
  if (macro) DBI::dbExecute(con, "CREATE MACRO sum(v) AS 1")
  con
}
share <- function(con) {
  tryCatch({
    r <- collect(summarize_with_margins(tbl(con, "t"), s = max(x, na.rm = TRUE), sh = share_of_total(s), .grouping = rollup(g)))
    paste("shares", paste(round(sort(r$sh), 2), collapse = " "))
  }, error = function(e) paste("refused:", substr(gsub("\\s+", " ", conditionMessage(e)), 1, 150)))
}
with_macro <- open(TRUE); plain <- open(FALSE)
first <- if (identical(commandArgs(TRUE)[[1L]], "macro-first")) list(with_macro, plain) else list(plain, with_macro)
labels <- if (identical(commandArgs(TRUE)[[1L]], "macro-first")) c("database with a macro named sum", "plain database") else c("plain database", "database with a macro named sum")
for (i in 1:2) cat(sprintf("%-32s %s\n", labels[[i]], share(first[[i]])))
DBI::dbDisconnect(with_macro, shutdown = TRUE); DBI::dbDisconnect(plain, shutdown = TRUE)
