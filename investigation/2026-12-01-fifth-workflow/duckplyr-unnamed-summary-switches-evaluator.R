# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On a duckplyr frame an unnamed summary switches every summary of the call
# from DuckDB's evaluation to R's (#1880).
if (!all(vapply(c("duckplyr"), requireNamespace, logical(1), quietly = TRUE))) { cat("duckplyr not installed; nothing run.\n"); quit(status = 0L) }
# cand-2: on a duckplyr frame, leaving one summary unnamed changes the value and
# type of every summary in the call. Native duckplyr summarise() translates an
# unnamed summary exactly as a named one; marginplyr wraps an unnamed local
# summary in a `..marginplyr_summary_<i>()` binding (wrap_assigned_local_summaries,
# ADR 0028), which duckplyr cannot translate, so the whole branch falls back to R.
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0")
options(duckdb.home = file.path(tempdir(), "duckdb"))
suppressMessages(pkgload::load_all(".", quiet = TRUE))
invisible(Sys.setlocale("LC_COLLATE", "en_US.UTF-8"))
cat("duckplyr", format(packageVersion("duckplyr")), "duckdb", format(packageVersion("duckdb")),
    "LC_COLLATE", Sys.getlocale("LC_COLLATE"), "\n")
df <- data.frame(g = c("a", "a", "b", "b"), l = c(TRUE, NA, FALSE, FALSE),
                 s = c("B", "a", "b", "C"), x = c(1, 1, 2, NA), v = c(1, 2, 3, 4))
pr <- function(label, d) {
  d <- as.data.frame(d)
  d <- d[order(d[[1]] == "Total", d[[1]]), , drop = FALSE]
  cat("--", label, "\n"); print(d, row.names = FALSE)
  cat("   column types:", paste(names(d), vapply(d, typeof, ""), sep = "=", collapse = " "), "\n")
}
for (prudence in list("lavish", c(cells = 1000))) {
  fr <- duckplyr::as_duckdb_tibble(df, prudence = prudence)
  cat("\n######## prudence:", format(prudence), "\n")
  # Native control: duckplyr's own summarise() per grain, same dots as written.
  pr("NATIVE duckplyr summarise(any(l), m = min(s), nd = n_distinct(x), .by = g)",
     dplyr::summarise(fr, any(l), m = min(s), nd = dplyr::n_distinct(x), .by = g))
  pr("NATIVE duckplyr summarise(any(l), m = min(s), nd = n_distinct(x)) total",
     dplyr::summarise(fr, any(l), m = min(s), nd = dplyr::n_distinct(x)))
  pr("MARGIN, a = any(l) named", summarize_with_margins(fr, a = any(l), m = min(s), nd = dplyr::n_distinct(x), .grouping = rollup(g)))
  pr("MARGIN, any(l) unnamed", summarize_with_margins(fr, any(l), m = min(s), nd = dplyr::n_distinct(x), .grouping = rollup(g)))
  pr("NATIVE named + unnamed sum(v) beside, .by = g",
     dplyr::summarise(fr, a = any(l), m = min(s), nd = dplyr::n_distinct(x), sum(v), .by = g))
  pr("MARGIN, named + unnamed sum(v) beside",
     summarize_with_margins(fr, a = any(l), m = min(s), nd = dplyr::n_distinct(x), sum(v), .grouping = rollup(g)))
}
cat("\nExpected: the same values and types for any(l)/a, m, nd whether a summary is named or not, as native duckplyr gives.\n")
