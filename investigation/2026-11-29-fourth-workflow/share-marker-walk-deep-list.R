# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A list value nested thousands of levels deep beside a share overflows the
# node stack in held_share_marker() (#1851).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
d <- tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
nested <- function(depth) Reduce(function(acc, i) list(acc), seq_len(depth), 1)
run <- function(expr) {
  tryCatch({ x <- expr; sprintf("%d rows", nrow(x)) },
           error = function(e) sprintf("ERROR <%s> %s", class(e)[[1L]], conditionMessage(e)))
}
cat("Expected at every depth: 3 rows (a, b, Total), k unchanged.\n\n")
for (depth in c(3000L, 5000L, 100000L)) {
  deep <- nested(depth)
  cat(sprintf("depth %6d | no share: %-7s | share, k after: %s\n", depth,
              run(summarize_with_margins(d, s = sum(v), k = list(deep), .grouping = rollup(g))),
              run(summarize_with_margins(d, s = sum(v), sh = share_of_total(s), k = list(deep), .grouping = rollup(g)))))
  cat(sprintf("             | share, k before: %s\n",
              run(summarize_with_margins(d, k = list(deep), s = sum(v), sh = share_of_total(s), .grouping = rollup(g)))))
  native <- bind_rows(summarise(group_by(d, g), s = sum(v), k = list(deep)), summarise(d, s = sum(v), k = list(deep)))
  cat(sprintf("             | native dplyr per grain: %d rows, k identical to the input: %s\n",
              nrow(native), all(vapply(native$k, identical, logical(1), deep))))
}
