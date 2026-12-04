# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A .grouping selection written as a bare external vector reports its error
# after the typed-metadata statements (#1929).
if (!all(nzchar(vapply(c("duckdb", "dbplyr", "dtplyr"), function(p) system.file(package = p), "")))) { cat("duckdb, dbplyr, dtplyr not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Candidate 1: a Grouping selection written as a bare external vector is
# settled only after typed metadata: on DuckDB two statements reach the
# connection before an error its value already decides, and on a derived
# dtplyr step that error is replaced by the "collect it" metadata refusal.
# The same value written as all_of(<vector>) is refused before any of that.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
df <- data.frame(k = c("a", "b"), g = c("x", "y"), n = 1:2)
con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
DBI::dbWriteTable(con, "t", df)
tb <- tbl(con, "t")
sent <- 0L
invisible(suppressMessages(capture.output(do.call(trace, list(what = "dbSendQuery",
  signature = c("duckdb_connection", "character"), where = asNamespace("DBI"),
  print = FALSE, tracer = function() sent <<- sent + 1L)))))
options(marginplyr.audit_sql = TRUE)
bad <- c("k", "zzz")   # names a column the input lacks
cols <- c("k", "g")    # valid, but a bare external vector is deprecated by tidyselect
outcome <- function(f) tryCatch({ f(); "returned" },
  error = function(e) paste0("<", class(e)[1], "> ", sub("\n.*", "", conditionMessage(e))))
row <- function(label, f, setting = function(g) g()) {
  sent <<- 0L
  r <- tryCatch(setting(function() outcome(f)), error = function(e) paste0("<", class(e)[1], "> ", sub("\n.*", "", conditionMessage(e))))
  rec <- tryCatch({ x <- last_sent_queries(include_result = FALSE, details = TRUE)
    if (nrow(x)) paste(x$purpose, x$status, collapse = ", ") else "(none)" }, error = function(e) "?")
  if (startsWith(label, "native")) rec <- "-"
  cat(sprintf("  %-40s DuckDB statements=%d  record: %s\n    -> %s\n", label, sent, rec, substr(r, 1, 100)))
}
cat("Expected (ADR 0005; #1090's acceptance): an error the call decides from names\n",
    "is raised before any metadata statement, i.e. 0 statements, as all_of() gets.\n\n", sep = "")
cat("1. Default settings, DuckDB, a vector naming an absent column\n")
row("marginplyr rollup(bad)", function() summarize_with_margins(tb, s = sum(n), .grouping = rollup(bad)))
row("marginplyr rollup(all_of(bad))", function() summarize_with_margins(tb, s = sum(n), .grouping = rollup(all_of(bad))))
row("marginplyr expand rollup(bad)", function() expand_with_margins(tb, .grouping = rollup(bad)))
row("marginplyr inspect rollup(bad)", function() inspect_grouping(tb, .grouping = rollup(bad)))
row("native select(tb, bad)", function() select(tb, bad))
lc_error <- function(f) { o <- options(lifecycle_verbosity = "error"); on.exit(options(o)); f() }
cat("\n2. lifecycle_verbosity = \"error\": tidyselect's deprecation is the outcome\n")
row("marginplyr rollup(cols)", function() summarize_with_margins(tb, s = sum(n), .grouping = rollup(cols)), lc_error)
row("marginplyr .by = cols", function() summarize_with_margins(tb, s = sum(n), .by = cols, .grouping = rollup(n)), lc_error)
row("marginplyr rollup(.data$k) [pinned 0]", function() summarize_with_margins(tb, s = sum(n), .grouping = rollup(.data$k)), lc_error)
row("native select(tb, cols)", function() select(tb, cols), lc_error)
handler_stop <- function(f) { o <- options(lifecycle_verbosity = "warning"); on.exit(options(o))
  withCallingHandlers(f(), warning = function(w) stop("caller refused a warning", call. = FALSE)) }
cat("\n3. A caller handler that stop()s on a warning (ADR 0005 comment: caller warning handlers run before typed metadata)\n")
row("marginplyr rollup(cols)", function() summarize_with_margins(tb, s = sum(n), .grouping = rollup(cols)), handler_stop)
row("marginplyr rollup(.data$k)", function() summarize_with_margins(tb, s = sum(n), .grouping = rollup(.data$k)), handler_stop)
cat("\n4. dtplyr step whose types need upstream work (default settings)\n")
step <- dtplyr::lazy_dt(df) |> mutate(n = as.character(n))
for (lab in c("rollup(bad)", "rollup(all_of(bad))", "native select(step, bad)")) {
  f <- switch(lab,
    "rollup(bad)" = function() summarize_with_margins(step, s = n(), .grouping = rollup(bad)),
    "rollup(all_of(bad))" = function() summarize_with_margins(step, s = n(), .grouping = rollup(all_of(bad))),
    "native select(step, bad)" = function() collect(select(step, bad)))
  cat(sprintf("  %-40s -> %s\n", lab, substr(suppressWarnings(outcome(f)), 1, 110)))
}
