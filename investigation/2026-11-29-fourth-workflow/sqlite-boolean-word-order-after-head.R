# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# Rejected candidate: a sorted SQLite Margin result with a column named TRUE
# loses its Margin order under head(), where another column name keeps it.
# ADR 0018 and ADR 0031 promise the order for the direct result only.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
if (!requireNamespace("RSQLite", quietly = TRUE)) { cat("RSQLite is not installed; nothing run.\n"); quit(status = 0L) }
con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
for (name in c("g", "TRUE")) {
  d <- stats::setNames(data.frame(rep(c("a", "b"), each = 2), rep(1:2, 2), 1:4 + 0), c(name, "k", "x"))
  t <- copy_to(con, d, paste0("d_", name), overwrite = TRUE)
  r <- summarize_with_margins(t, s = sum(x, na.rm = TRUE), .grouping = rollup(all_of(name), k), .sort = "last")
  key <- function(rows) paste(rows[[1L]], rows$k, sep = "/")
  all_rows <- collect(r)
  cat(sprintf("dimension %-5s collect: %s\n                head(4): %s | the first four of collect(): %s\n", name,
              paste(key(all_rows), collapse = " "), paste(key(collect(head(r, 4))), collapse = " "),
              identical(key(collect(head(r, 4))), key(all_rows)[1:4])))
}
DBI::dbDisconnect(con)
