# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr a summary named .N is refused whenever the plan holds the Grand
# total set (#1896).
if (!all(nzchar(vapply(c("dtplyr", "data.table"), function(p) system.file(package = p), "")))) { cat("dtplyr, data.table not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
df <- data.frame(g = c("a","a","b","b"), v = c(1,2,3,4))
lz <- dtplyr::lazy_dt(df)
e <- function(x) tryCatch(x, error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e))))
cat("== marginplyr, dtplyr input, summary named .N\n")
print(e(as.data.frame(collect(summarize_with_margins(lz, .N = sum(v), .grouping = rollup(g))))))
cat("== same on a local data.frame (expected shape)\n")
print(as.data.frame(summarize_with_margins(df, .N = sum(v), .grouping = rollup(g))))
cat("== native dtplyr summarise, .N alone\n")
print(e(as.data.frame(collect(summarise(lz, .N = sum(v), .by = g)))))
cat("== native dtplyr, per-grain composition with a placeholder n()\n")
print(e(as.data.frame(collect(summarise(lz, .N = sum(v), p = dplyr::n(), .by = g)))))
cat("== native dtplyr, no .by\n")
print(e(as.data.frame(collect(summarise(lz, .N = sum(v))))))
cat("== marginplyr, .by\n")
print(e(as.data.frame(collect(summarize_with_margins(lz, .N = sum(v), .by = g)))))
cat("== marginplyr, .grouping = NULL\n")
print(e(as.data.frame(collect(summarize_with_margins(dtplyr::lazy_dt(transform(df, h = 1)), .N = sum(v), .by = h)))))
