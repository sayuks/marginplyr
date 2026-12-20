# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# The groups of a grouped Arrow Table or RecordBatch are stripped where a
# grouped arrow_dplyr_query keeps them as fixed keys (#2115).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
# An Arrow Table (or RecordBatch) built from a grouped data frame carries its
# groups in its metadata, and dplyr::group_vars() reports them. The Margin
# verbs treat them as fixed keys. The package's own ungroup() of the input
# removes that metadata from the caller's object in place, so the same call
# repeated on the same object returns different rows.
suppressPackageStartupMessages(library(dplyr))
d <- tibble(k = c("p", "q", "p", "q"), r = c("E", "W", "E", "W"), v = 1:4)

cat("== native control: arrow's own ungroup() on the same kind of object\n")
a <- arrow::arrow_table(group_by(d, k))
cat("group_vars before:", group_vars(a), "\n")
invisible(ungroup(a))
cat("group_vars after native ungroup(a):", format(group_vars(a)), "(character(0) means groups were dropped from `a`)\n")

for (ctor in c("arrow_table", "record_batch")) {
  cat("\n==", ctor, "\n")
  a <- getExportedValue("arrow", ctor)(group_by(d, k))
  cat("expected: both calls give columns k,r,nn (k is a fixed key of the grouped input), 4 rows\n")
  r1 <- collect(summarize_with_margins(a, nn = n(), .grouping = rollup(r)))
  cat("call 1: ", paste(names(r1), collapse = ","), "-", nrow(r1), "rows; group_vars(a) afterwards: [", group_vars(a), "]\n")
  r2 <- collect(summarize_with_margins(a, nn = n(), .grouping = rollup(r)))
  cat("call 2: ", paste(names(r2), collapse = ","), "-", nrow(r2), "rows\n")
  a <- getExportedValue("arrow", ctor)(group_by(d, k))
  cat("inspect_grouping fixed, call 1:", inspect_grouping(a, .grouping = rollup(r))$fixed[[1]],
      "| call 2:", inspect_grouping(a, .grouping = rollup(r))$fixed[[1]], "\n")
}

cat("\n== a refused call also strips the caller's groups\n")
a <- arrow::arrow_table(group_by(d, k))
cat("group_vars before:", group_vars(a), "\n")
msg <- tryCatch(summarize_with_margins(a, nn = n(), .grouping = rollup(k)), error = function(e) conditionMessage(e))
cat("call refused:", strsplit(msg, "\n")[[1]][[1]], "\n")
cat("group_vars after the refused call:", format(group_vars(a)), "\n")
