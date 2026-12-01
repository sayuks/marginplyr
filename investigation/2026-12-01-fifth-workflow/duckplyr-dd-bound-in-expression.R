# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A summary of a duckplyr frame that binds `dd` itself is refused as an unbound
# `dd$name()` call (#1878).
if (!all(nzchar(vapply(c("duckplyr"), function(p) system.file(package = p), "")))) { cat("duckplyr not installed; nothing run.\n"); quit(status = 0L) }
# A summary of a duckplyr frame that binds `dd` itself -- a lambda's formal or
# a local assignment inside the expression -- is refused as an unbound `dd$`
# call; duckplyr's own summarise() on the same frame evaluates it in R.
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0")
options(duckdb.home = file.path(tempdir(), "duckdb"))
suppressMessages(pkgload::load_all(".", quiet = TRUE))
cat("duckplyr", format(packageVersion("duckplyr")), "duckdb", format(packageVersion("duckdb")), "\n")
df <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 4))
out <- function(x) tryCatch(as.data.frame(x), error = function(e) {
  paste0("ERROR <", class(e)[1], "> ", conditionMessage(e))
})
cases <- list(
  lambda_formal = quote((function(dd) dd$f(v))(list(f = max))),
  sapply_lambda = quote(sapply(list(list(f = max)), function(dd) dd$f(v))),
  local_binding = quote(local({dd <- list(f = max); dd$f(v)}))
)
for (prudence in list("lavish", c(cells = 1000))) {
  fr <- duckplyr::as_duckdb_tibble(df, prudence = prudence)
  cat("\n################ prudence:", format(prudence), "\n")
  for (nm in names(cases)) {
    e <- cases[[nm]]
    cat("\n======", nm, ":", paste(deparse(e), collapse = " "), "\n")
    # Oracle: plain dplyr::summarise() at each grain on the collected frame.
    plain <- as.data.frame(dplyr::collect(fr))
    expected <- rbind(
      as.data.frame(dplyr::summarise(plain, w = !!e, .by = g)),
      data.frame(g = "Total", w = dplyr::summarise(plain, w = !!e)$w)
    )
    cat("-- expected (plain summarise per grain):\n"); print(expected)
    cat("-- native control: duckplyr's own summarise(.by = g) on the same frame:\n")
    print(out(dplyr::summarise(fr, w = !!e, .by = g)))
    cat("-- native control: duckplyr's own summarise() (grand total) on the same frame:\n")
    print(out(dplyr::summarise(fr, w = !!e)))
    cat("-- observed: summarize_with_margins() on the duckplyr frame:\n")
    print(out(summarize_with_margins(fr, w = !!e, .grouping = rollup(g))))
  }
}
cat("\n-- same Margin call on the plain data frame (lambda_formal):\n")
print(out(summarize_with_margins(df, w = (function(dd) dd$f(v))(list(f = max)), .grouping = rollup(g))))
