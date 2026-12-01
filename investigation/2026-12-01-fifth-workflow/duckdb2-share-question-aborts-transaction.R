# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On DuckDB 2 the first share request inside a caller's transaction aborts it
# (#1877). Older DuckDB libraries are read from the package cache directory
# and skipped where absent.
if (!all(vapply(c("duckdb", "DBI"), requireNamespace, logical(1), quietly = TRUE))) { cat("duckdb, DBI not installed; nothing run.\n"); quit(status = 0L) }
# Candidate 1: on DuckDB 2.0.x, the first share request of a session made inside
# a transaction the caller began with DBI::dbBegin() aborts that transaction.
# The share is refused ("could not be asked"), and the caller's earlier work in
# the transaction is discarded by the commit that follows (dbCommit() returns
# TRUE). DuckDB 1.5.6 leaves the transaction intact and calculates the share.
#
# Runs itself once per (duckdb version, arm) in a fresh process:
#   Rscript cand-1.R
args <- commandArgs(TRUE)
if (length(args) == 0L) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  arms <- c("cold_txn", "warm_txn", "cold_autocommit", "unchecked_txn",
            "native_share_txn", "raw_probe_txn", "raw_missing_column_txn")
  for (ver in c("installed", "2.0.0", "1.5.6")) {
    for (arm in arms) {
      out <- system2(file.path(R.home("bin"), "Rscript"),
                     c(shQuote(self), arm, ver), stdout = TRUE, stderr = TRUE)
      lines <- grep("^#>", out, value = TRUE)
      if (length(lines) == 0L) lines <- sprintf("#> duckdb %s | %-22s | ARM PRODUCED NO OUTPUT: %s", ver, arm, paste(utils::tail(out, 3), collapse = " / "))
      cat(lines, sep = "\n")
    }
  }
  quit(status = 0)
}
arm <- args[[1L]]
ver <- args[[2L]]
if (ver != "installed") { old <- file.path(tools::R_user_dir("marginplyr", "cache"), "duckdb-2-compatibility", ver); if (!dir.exists(old)) { cat("#> duckdb", ver, "| not in the package cache; nothing run\n"); quit(status = 0L) }; .libPaths(c(old, .libPaths())) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
say <- function(...) cat("#>", sprintf("duckdb %s | %-22s |", packageVersion("duckdb"), arm), ..., "\n")

data <- data.frame(g1 = c("a", "b", "a"), g2 = c("x", "x", "y"), v = c(1, 2, 3))
con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
DBI::dbWriteTable(con, "t", data)
DBI::dbExecute(con, "CREATE TABLE marker (k INTEGER)")
policy <- DBI::dbGetQuery(con, "SELECT value FROM duckdb_settings() WHERE name = 'current_transaction_invalidation_policy'")$value
x <- tbl(con, "t")
share_call <- function(check = TRUE) {
  collect(summarise_with_margins(x, t = sum(v), p = share_of_total(t),
                                 .grouping = rollup(g1, g2),
                                 .check_share_source = check))
}
if (arm == "warm_txn") {
  # The dialect's answer is recorded in autocommit on another connection first.
  con2 <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  DBI::dbWriteTable(con2, "t", data)
  invisible(collect(summarise_with_margins(tbl(con2, "t"), t = sum(v), p = share_of_total(t), .grouping = rollup(g1, g2))))
}
in_txn <- arm != "cold_autocommit"
if (in_txn) DBI::dbBegin(con)
DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")  # the caller's earlier work
res <- tryCatch(switch(arm,
  cold_txn = , warm_txn = , cold_autocommit = share_call(),
  unchecked_txn = share_call(check = FALSE),
  # The caller computing the same Total share natively, in the same transaction.
  native_share_txn = {
    grand <- summarise(x, t = sum(v))
    collect(mutate(union_all(summarise(group_by(x, g1, g2), t = sum(v), .groups = "drop"), mutate(grand, g1 = NA_character_, g2 = NA_character_)), p = t / sum(t[is.na(g1)], na.rm = TRUE)))
  },
  raw_probe_txn = DBI::dbGetQuery(con, "SELECT SUM('x') AS p FROM (SELECT 1 AS z) AS q"),
  raw_missing_column_txn = DBI::dbGetQuery(con, "SELECT nosuch FROM t")
), error = function(e) structure(conditionMessage(e), class = "err"))
outcome <- if (inherits(res, "err")) paste("ERROR:", substr(gsub("\\s+", " ", res), 1, 110)) else sprintf("returned %d rows", nrow(res))
after <- tryCatch(as.character(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM marker")$n),
                  error = function(e) paste("ERROR:", substr(conditionMessage(e), 1, 70)))
committed <- if (in_txn) tryCatch(format(DBI::dbCommit(con)), error = function(e) paste("ERROR:", substr(conditionMessage(e), 1, 60))) else "n/a"
kept <- DBI::dbGetQuery(con, "SELECT count(*) AS n FROM marker")$n
expected <- switch(arm,
  raw_probe_txn = , raw_missing_column_txn = "the caller's own failing statement (control for DuckDB's behaviour)",
  native_share_txn = "rows (caller-written native share)",
  "rows: 6 (the share is calculated, as on DuckDB in autocommit)")
savepoint <- tryCatch({DBI::dbExecute(con, "SAVEPOINT s"); "accepted"}, error = function(e) paste("refused:", substr(conditionMessage(e), 1, 60)))
say(sprintf("policy=%s; SAVEPOINT on this engine: %s", policy, savepoint))
say(sprintf("expected call: %s; observed call: %s", expected, outcome))
say(sprintf("SELECT on the caller's connection after the call: %s; dbCommit(): %s; marker rows kept after commit: %d (expected 1)", after, committed, kept))
