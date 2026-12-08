# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# An unnamed argument of an unnamed tibble() summary holding c_across() is
# named after the rewrite (#1972).
Sys.setenv(LANGUAGE = "en")
# an unnamed tibble()/data.frame() summary names an unnamed inner
# argument after marginplyr's rewrite of it, not after what the caller wrote.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
df <- data.frame(g = c(1, 1, 1, 2, 2, 2), h = c("a", "a", "b", "b", "b", "a"),
                 v = c(1, 2, 3, 4, 5, 6), w = c(2, 1, 4, 3, 6, 7))
show <- function(label, x) {
  cat("--", label, "\n")
  r <- tryCatch(x, error = function(e) paste("ERROR:", conditionMessage(e)))
  if (is.character(r) && !grepl("^ERROR", r[1]) ) print(r) else if (is.character(r)) cat(r, "\n") else { cat("names:", paste0("'", names(r), "'", collapse = " "), "\n"); print(as.data.frame(r)) }
}
cat("R", as.character(getRversion()), "| marginplyr", as.character(packageVersion("marginplyr")),
    "| dplyr", as.character(packageVersion("dplyr")), "| tibble", as.character(packageVersion("tibble")), "\n\n")

cat("== A. c_across() in an unnamed tibble(), one grouping set (no margin row at all)\n")
show("expected: native summarise(.by = c(g, h))", summarise(df, tibble::tibble(sum(c_across(c(v, w)))), .by = c(g, h)))
show("observed: summarize_with_margins(.by = g, .grouping = grouping_set(h))",
     summarize_with_margins(df, tibble::tibble(sum(c_across(c(v, w)))), .by = g, .grouping = grouping_set(h)))

cat("\n== B. Same under rollup(h); expected is native per grain bound in plan order\n")
show("expected", bind_rows(summarise(df, tibble::tibble(sum(c_across(c(v, w)))), .by = c(g, h)),
                         summarise(df, tibble::tibble(sum(c_across(c(v, w)))), .by = g)))
show("observed", summarize_with_margins(df, tibble::tibble(sum(c_across(c(v, w)))), .by = g, .grouping = rollup(h), .margin_label = NULL))

cat("\n== C. A later summary reading the column by the name dplyr gives it\n")
show("expected (native)", summarise(df, tibble::tibble(sum(c_across(c(v, w)))), twice = `sum(c_across(c(v, w)))` * 2, .by = c(g, h)))
show("observed", summarize_with_margins(df, tibble::tibble(sum(c_across(c(v, w)))), twice = `sum(c_across(c(v, w)))` * 2, .by = g, .grouping = grouping_set(h)))

cat("\n== D. if_any() and data.frame(check.names = FALSE)\n")
show("expected if_any", summarise(df, tibble::tibble(any(if_any(c(v, w), ~ .x > 3))), .by = c(g, h)))
show("observed if_any", summarize_with_margins(df, tibble::tibble(any(if_any(c(v, w), ~ .x > 3))), .by = g, .grouping = grouping_set(h)))
show("expected data.frame", summarise(df, data.frame(sum(c_across(c(v, w))), check.names = FALSE), .by = c(g, h)))
show("observed data.frame", summarize_with_margins(df, data.frame(sum(c_across(c(v, w))), check.names = FALSE), .by = g, .grouping = grouping_set(h)))


cat("\n== F. A named (packed) frame carries the same inner name\n")
show("expected inner names (native)", names(summarise(df, x = tibble::tibble(sum(c_across(c(v, w)))), .by = c(g, h))$x))
show("observed inner names", names(summarize_with_margins(df, x = tibble::tibble(sum(c_across(c(v, w)))), .by = g, .grouping = grouping_set(h))$x))
