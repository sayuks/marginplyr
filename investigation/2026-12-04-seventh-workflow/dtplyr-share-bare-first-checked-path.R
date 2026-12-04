# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr a bare first() or last() beside a share sends the grouped call
# down the checked per-group path (#1928).
if (!all(nzchar(vapply(c("dtplyr", "data.table"), function(p) system.file(package = p), "")))) { cat("dtplyr, data.table not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(dplyr); library(dtplyr)})   # data.table is NOT attached, so bare `first` is dplyr::first
dt <- data.table::data.table(g = c("a","a","b","b","b"), i = c(1L,2L,3L,4L,6L), v = c(1,2,1,3,5))
data.table::setattr(dt$v, "label", "Value")
L <- function() lazy_dt(data.table::copy(dt))
r <- function(e) tryCatch(as.data.frame(collect(e)), error = function(e) paste("ERROR:", conditionMessage(e)))
lab <- function(e) { x <- tryCatch(collect(e), error = function(e) NULL); if (is.null(x)) "ERROR" else format(attr(x$s, "label")) }
cat("`first` resolves to:", environmentName(environment(first)), "\n\n")
cat("EXPECTED (native dtplyr per grain (g)):\n"); print(r(summarise(L(), m = median(i), f = first(i), .by = g)))
cat("\nmarginplyr, no share (works, GForce):\n")
print(r(summarize_with_margins(L(), m = median(i), f = first(i), .grouping = rollup(g))))
cat("\nmarginplyr, same + a share of an unrelated summary s:\n")
print(r(summarize_with_margins(L(), m = median(i), f = first(i), s = sum(v), sh = share_of_total(s), .grouping = rollup(g))))
cat("\ncontrol, share without first():\n")
print(r(summarize_with_margins(L(), m = median(i), s = sum(v), sh = share_of_total(s), .grouping = rollup(g))))
cat("\ncontrol, share with data.table::first() spelled out:\n")
print(r(summarize_with_margins(L(), m = median(i), f = data.table::first(i), s = sum(v), sh = share_of_total(s), .grouping = rollup(g))))
cat("\nLabel of s = sum(v) (native grouped keeps 'Value'):\n")
cat(" native grouped          :", format(attr(collect(summarise(L(), s = sum(v), f = first(i), .by = g))$s, "label")), "\n")
cat(" share + first(i)        :", lab(summarize_with_margins(L(), s = sum(v), f = first(i), sh = share_of_total(s), .grouping = rollup(g))), "\n")
cat(" share, no first(i)      :", lab(summarize_with_margins(L(), s = sum(v), sh = share_of_total(s), .grouping = rollup(g))), "\n")
cat(" share + data.table::first:", lab(summarize_with_margins(L(), s = sum(v), f = data.table::first(i), sh = share_of_total(s), .grouping = rollup(g))), "\n")
