# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# Rejected candidate: the first share request on a dialect sends its question on
# the caller's connection, which closes a result set the caller holds open on a
# one-result driver. The first collect() of any native lazy query closes the
# result too. Shown on RSQLite, where the driver's warning reaches the caller;
# on RPostgres the hunt saw it muffled with the question, which
# ?last_sent_queries documents.
if (!length(commandArgs(TRUE))) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  for (mode in c("marginplyr", "native")) {
    cat("=====", mode, "=====\n")
    writeLines(system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), mode), stdout = TRUE, stderr = FALSE))
  }
  quit(status = 0L)
}
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
if (!requireNamespace("RSQLite", quietly = TRUE)) { cat("RSQLite is not installed; nothing run.\n"); quit(status = 0L) }
con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(con, "t", data.frame(g = rep(c("a", "b"), 5), x = 1:10 + 0))
open <- DBI::dbSendQuery(con, "SELECT * FROM t")
invisible(DBI::dbFetch(open, n = 3))
seen <- character()
# SQLite converts, so the share is refused once its question has been answered.
built <- tryCatch(withCallingHandlers({
  if (identical(commandArgs(TRUE)[[1L]], "marginplyr")) {
    summarize_with_margins(tbl(con, "t"), s = sum(x, na.rm = TRUE), sh = share_of_total(s), .grouping = rollup(g))
  } else {
    collect(summarise(tbl(con, "t"), s = sum(x, na.rm = TRUE)))
  }
}, warning = function(w) { seen <<- c(seen, conditionMessage(w)); invokeRestart("muffleWarning") }),
error = function(e) structure(list(), class = paste("refused:", class(e)[[1L]])))
cat("call ended as:", class(built)[[1L]], "| warnings the caller saw:", if (length(seen)) paste(sQuote(substr(seen, 1, 60)), collapse = "; ") else "(none)", "\n")
cat("the caller's result set is still valid:", DBI::dbIsValid(open), "\n")
suppressWarnings(try(DBI::dbClearResult(open), silent = TRUE))
DBI::dbDisconnect(con)
