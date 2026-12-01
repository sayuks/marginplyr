# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On DuckDB 2 the refusal of a dynamic PIVOT input aborts the caller's
# transaction (#1881). Older DuckDB libraries are read from the package cache
# directory and skipped where absent.
if (!all(vapply(c("duckdb", "DBI"), requireNamespace, logical(1), quietly = TRUE))) { cat("duckdb, DBI not installed; nothing run.\n"); quit(status = 0L) }
# Candidate 1: on DuckDB 2.x the dynamic-PIVOT refusal is discovered by a failing
# statement marginplyr sends on the caller's connection, which aborts the caller's
# DBI transaction (earlier uncommitted work is lost; the refusal's own remedy can no
# longer run in that transaction). Each arm runs in a fresh process.
args <- commandArgs(TRUE)
if (length(args) == 0L) {
  self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  cat("EXPECTED: the Margin verb refuses the dynamic PIVOT with its Package condition (intended),\n",
      "  sends no statement that fails on the caller's connection, the caller's next statement\n",
      "  succeeds, the remedy collect() works, and after dbCommit() the marker row is kept (1).\n\n")
  for (lib in c("2.0.1", "2.0.0", "1.5.6")) {
    for (arm in c("margin", "margin_remedy", "margin_dbwithtransaction", "native_head0", "native_summarise", "native_dbwithtransaction", "caller_sends_wrapper")) {
      out <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(self), arm, lib), stdout = TRUE, stderr = TRUE)
      cat(grep("^#>", out, value = TRUE), sep = "\n")
    }
  }
  quit(status = 0)
}
arm <- args[[1]]; lib <- args[[2]]
if (lib != "2.0.1") { old <- file.path(tools::R_user_dir("marginplyr", "cache"), "duckdb-2-compatibility", lib); if (!dir.exists(old)) { cat("#> duckdb", lib, "| not in the package cache; nothing run\n"); quit(status = 0L) }; .libPaths(c(old, .libPaths())) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
options(marginplyr.audit_sql = TRUE)
one <- function(x) substr(gsub("\\s+", " ", x), 1, 120)
con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
DBI::dbWriteTable(con, "t", data.frame(g = c("a", "b", "a"), h = c("x", "x", "y"), v = c(1, 2, 3)))
DBI::dbExecute(con, "CREATE TABLE marker (k INTEGER)")
pv <- "PIVOT t ON h USING sum(v) GROUP BY g"
x <- tbl(con, dbplyr::sql(pv))
margin <- function(d) collect(summarise_with_margins(d, s = sum(x, na.rm = TRUE), .grouping = rollup(g)))
note <- ""
if (arm %in% c("margin_dbwithtransaction", "native_dbwithtransaction")) {
  # The caller's whole block: insert, try the summary, fall back to collecting
  # the input as the refusal advises (native arm: collect, then summarise).
  res <- tryCatch(DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
    if (arm == "margin_dbwithtransaction") {
      tryCatch(margin(x), marginplyr_error = function(e) margin(collect(x)))
    } else {
      summarise(collect(x), s = sum(x, na.rm = TRUE), .by = g)
    }
  }), error = function(e) structure(conditionMessage(e), class = "err"))
  after <- "n/a"
} else {
  DBI::dbBegin(con)
  DBI::dbExecute(con, "INSERT INTO marker VALUES (1)")
  res <- tryCatch(switch(arm,
    margin = margin(x),
    margin_remedy = {
      r <- tryCatch(margin(x), marginplyr_error = function(e) "refused")
      local <- tryCatch(collect(x), error = function(e) structure(paste(conditionMessage(e), if (!is.null(e$parent)) conditionMessage(e$parent)), class = "err"))
      note <- if (inherits(local, "err")) paste("| then remedy collect(x): ERROR", one(local))
              else paste("| then remedy collect(x): ok", nrow(local), "rows")
      r
    },
    native_head0 = collect(head(x, 0)),
    native_summarise = collect(summarise(x, s = sum(x, na.rm = TRUE), .by = g)),
    caller_sends_wrapper = DBI::dbGetQuery(con, paste0("SELECT * FROM system.main.query('", gsub("'", "''", paste0("SELECT * FROM (", pv, ") AS q01 LIMIT 0")), "')"))
  ), error = function(e) structure(conditionMessage(e), class = "err"))
  after <- tryCatch(as.character(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM marker")$n), error = function(e) paste("ERROR", one(conditionMessage(e))))
  DBI::dbCommit(con)
}
outcome <- if (inherits(res, "err")) paste("ERROR:", one(res)) else if (is.character(res)) res else paste("ok", NROW(res), "rows")
kept <- DBI::dbGetQuery(con, "SELECT count(*) AS n FROM marker")$n
rec <- tryCatch(last_sent_queries(details = TRUE), error = function(e) NULL)
recs <- if (is.null(rec) || !nrow(rec)) "none" else toString(paste(rec$purpose, rec$status))
cat("#>", sprintf("duckdb %s | %-24s | call: %s %s | next stmt in txn: %s | marker after commit: %d | sent: %s",
                  as.character(packageVersion("duckdb")), arm, outcome, note, after, kept, recs), "\n")
if (arm == "margin" && !is.null(rec)) cat("#>   statement marginplyr sent:", one(rec$sql[rec$purpose == "selection_proxy"]), "\n")
