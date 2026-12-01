# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On a duckplyr frame a share switches every summary of the call from DuckDB's
# evaluation to R's (#1880).
if (!all(vapply(c("duckplyr"), requireNamespace, logical(1), quietly = TRUE))) { cat("duckplyr not installed; nothing run.\n"); quit(status = 0L) }
# cand-1: on a duckplyr frame, adding a share to a summarize_with_margins() call
# changes the value and type of the other summaries: without the share,
# duckplyr translates the summaries to DuckDB (as its own summarise() does, and
# as test-duckplyr-input.R pins for a caller-bound dd); with the share,
# marginplyr wraps the share's source in marginplyr:::check_share_scalar(),
# which duckplyr cannot translate, so the whole branch falls back to R.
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
  # Native control: duckplyr's own summarise() per grain on the same frame,
  # with exactly the summaries the caller wrote (ADR 0044's reference).
  pr("NATIVE duckplyr summarise(.by = g)", dplyr::summarise(fr, a = any(l), m = min(s), nd = dplyr::n_distinct(x), sv = sum(v), .by = g))
  pr("NATIVE duckplyr summarise() total", dplyr::summarise(fr, a = any(l), m = min(s), nd = dplyr::n_distinct(x), sv = sum(v)))
  pr("NATIVE composed: same dots + a caller-written untranslatable z = list(1)",
     dplyr::summarise(fr, a = any(l), m = min(s), nd = dplyr::n_distinct(x), sv = sum(v), z = list(1), .by = g))
  pr("R: plain summarise(.by = g) on the plain data frame", dplyr::summarise(df, a = any(l), m = min(s), nd = dplyr::n_distinct(x), .by = g))
  pr("MARGIN, no share", summarize_with_margins(fr, a = any(l), m = min(s), nd = dplyr::n_distinct(x), sv = sum(v), .grouping = rollup(g)))
  pr("MARGIN, same call + p = share_of_total(sv)",
     summarize_with_margins(fr, a = any(l), m = min(s), nd = dplyr::n_distinct(x), sv = sum(v), p = share_of_total(sv), .grouping = rollup(g)))
}
cat("\n######## the lane's starting point: a caller-bound dd\n")
dd <- list(sum = function(x) 10 * sum(x))
fr <- duckplyr::as_duckdb_tibble(df)
pr("NATIVE duckplyr summarise(sv = dd$sum(v), .by = g)", dplyr::summarise(fr, sv = dd$sum(v), .by = g))
pr("MARGIN sv = dd$sum(v)", summarize_with_margins(fr, sv = dd$sum(v), .grouping = rollup(g)))
pr("MARGIN sv = dd$sum(v), p = share_of_total(sv)", summarize_with_margins(fr, sv = dd$sum(v), p = share_of_total(sv), .grouping = rollup(g)))
cat("\nExpected: one evaluator for a, m, nd, sv whatever the share; the two MARGIN calls agree on them.\n")
