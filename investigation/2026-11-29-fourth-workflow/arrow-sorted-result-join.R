# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# Arrow refuses a join or a union with a sorted Margin result on the left (#1854).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
if (!requireNamespace("arrow", quietly = TRUE)) { cat("arrow is not installed; nothing run.\n"); quit(status = 0L) }
tb <- arrow::arrow_table(data.frame(g = rep(c("a", "b"), each = 2), k = rep(1:2, 2), x = 1:4 + 0))
other <- arrow::arrow_table(data.frame(g = c("a", "b", "Total"), z = 1:3))
say <- function(q) tryCatch(sprintf("%d rows", nrow(collect(q))), error = function(e) paste("ERROR", substr(gsub("\\s+", " ", conditionMessage(e)), 1, 110)))
sorted <- summarize_with_margins(tb, s = sum(x), .grouping = rollup(g, k), .sort = "last")
unsorted <- summarize_with_margins(tb, s = sum(x), .grouping = rollup(g, k))
cat("left_join(unsorted, other)        ", say(left_join(unsorted, other, by = "g")), "\n")
cat("left_join(other, sorted)          ", say(left_join(other, sorted, by = "g")), "\n")
cat("left_join(sorted, other)          ", say(left_join(sorted, other, by = "g")), "\n")
cat("union_all(sorted, sorted)         ", say(union_all(sorted, sorted)), "\n")
cat("union_all(unsorted, sorted)       ", say(union_all(unsorted, sorted)), "\n")
cat("left_join(compute(sorted), other) ", say(left_join(compute(sorted), other, by = "g")), "\n")
cat("left_join(collapse(sorted), other)", say(left_join(collapse(sorted), other, by = "g")), "\n")
cat("\nNative control, an arrange() over a computed key the caller writes:\n")
cat("arrange(tb, x * -1) |> left_join()", say(left_join(arrange(tb, x * -1), other, by = "g")), "\n")
