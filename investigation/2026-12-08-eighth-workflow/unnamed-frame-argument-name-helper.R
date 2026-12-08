# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A Grouping helper as an unnamed argument of an unnamed tibble() summary is
# named after the branch constant (#1972).
Sys.setenv(LANGUAGE = "en")
# a Grouping helper written as an unnamed argument of an unnamed
# tibble()/data.frame() summary names the unpacked column after the branch's
# constant (`0L`, `1L`), so a plan with a margin row is refused.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
df <- data.frame(g = c(1, 1, 1, 2, 2, 2), h = c("a", "a", "b", "b", "b", "a"), v = c(1, 2, 3, 4, 5, 6))
show <- function(label, x) {
  cat("--", label, "\n")
  r <- tryCatch(x, error = function(e) paste("ERROR:", conditionMessage(e)))
  if (is.character(r)) cat(r, "\n") else { cat("names:", paste0("'", names(r), "'", collapse = " "), "\n"); print(as.data.frame(r)) }
}
cat("R", as.character(getRversion()), "| marginplyr", as.character(packageVersion("marginplyr")),
    "| dplyr", as.character(packageVersion("dplyr")), "| tibble", as.character(packageVersion("tibble")), "\n\n")

cat("== Native stand-in: plain dplyr names an unnamed tibble() argument from its written spelling\n")
show("plain summarise with a caller function spelled grouping_bit(h) (kept local to this control)",
     local({ grouping_bit <- function(...) 0L; summarise(df, tibble::tibble(grouping_bit(h)), .by = c(g, h)) }))

cat("\n== #430's rule for a bare unnamed helper: named after the caller's spelling\n")
show("summarize_with_margins(df, grouping_bit(h), .by = g, .grouping = rollup(h))",
     summarize_with_margins(df, grouping_bit(h), .by = g, .grouping = rollup(h)))

cat("\n== Observed: the same helper inside an unnamed tibble()\n")
show("rollup(h)", summarize_with_margins(df, tibble::tibble(grouping_bit(h)), .by = g, .grouping = rollup(h)))
show("grouping_set(h): one set, column named after the constant", summarize_with_margins(df, tibble::tibble(grouping_bit(h)), .by = g, .grouping = grouping_set(h)))
show("tibble(s = sum(v), grouping_id(h)) under rollup(h)", summarize_with_margins(df, tibble::tibble(s = sum(v), grouping_id(h)), .by = g, .grouping = rollup(h)))
show("data.frame(grouping_bit(h), check.names = FALSE) under rollup(h)", summarize_with_margins(df, data.frame(grouping_bit(h), check.names = FALSE), .by = g, .grouping = rollup(h)))
cat("\n== Expected: one column named 'grouping_bit(h)' holding 0 on detail rows and 1 on margin rows, as the bare helper above\n")
