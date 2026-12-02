# Investigated SHA: b836d22763892cb03cfb4d38e2e5ba17839793ea
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr a dimension derived by arithmetic from a labelled column loses
# its variable label under a Margin label (#1890).
if (!all(nzchar(vapply(c("dtplyr", "data.table", "tidyr"), function(p) system.file(package = p), "")))) { cat("dtplyr, data.table, tidyr not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(dtplyr)})
# A labelled source column, and an upstream dtplyr mutate deriving columns from it.
dt <- data.table::data.table(g = c("a", "b", "a"), v = c(1, 2, 1), w = c(5, 6, 7))
attr(dt$v, "label") <- "Value"
step <- function() lazy_dt(dt) |> mutate(v2 = v * 2, v3 = -v, v4 = v + w)
lab <- function(x) deparse1(attr(x, "label"))

ref <- collect(step())
cat("Native control on the same backend (dtplyr 1.3.3):\n")
cat("  collect(step):                  v2", lab(ref$v2), " v3", lab(ref$v3), " v4", lab(ref$v4), "\n")
nat <- collect(tidyr::nest(step(), data = -c(v2)))
cat("  tidyr::nest(step, data = -v2):  outer v2", lab(nat$v2), "\n")
cat("  bare source column v as the dimension, nest_with_margins(lazy_dt(dt), rollup(v)):",
    lab(collect(nest_with_margins(lazy_dt(dt), .grouping = rollup(v)))$v), "\n\n")

cat("Expected (ADR 0042): every outer dimension keeps the label the step's column carries.\n")
cat("Observed, default .margin_label = \"Total\":\n")
a <- collect(nest_with_margins(step(), .grouping = rollup(v2, v3, v4)))
b <- nest_by_with_margins(step(), .grouping = rollup(v2, v3, v4))
s <- collect(summarize_with_margins(step(), n = n(), .grouping = rollup(v2, v3, v4)))
e <- collect(expand_with_margins(step(), .grouping = rollup(v2, v3, v4)))
cat("  nest_with_margins      v2", lab(a$v2), " v3", lab(a$v3), " v4", lab(a$v4), "\n")
cat("  nest_by_with_margins   v2", lab(b$v2), " v3", lab(b$v3), " v4", lab(b$v4), "\n")
cat("  summarize_with_margins v2", lab(s$v2), " v3", lab(s$v3), " v4", lab(s$v4), "\n")
cat("  expand_with_margins    v2", lab(e$v2), " v3", lab(e$v3), " v4", lab(e$v4), "\n")
l <- nest_with_margins(ref, .grouping = rollup(v2, v3, v4))
cat("  (lead) same nest call on collect(step): v2", lab(l$v2), " v3", lab(l$v3), " v4", lab(l$v4), "\n\n")

cat("Keyless nest_by on an empty derived step (cell built from the schema proxy):\n")
emp <- nest_by_with_margins(step() |> filter(v > 100))
cat("  margin cell v2", lab(emp$data[[1]]$v2), " | native nest_by(collect(step)) cell v2",
    lab(dplyr::nest_by(collect(step() |> filter(v > 100)))$data[[1]]$v2), "\n\n")

cat("Trace (not an oracle): the zero-row schema proxy marginplyr captures labels from:\n")
p <- marginplyr:::dtplyr_selection_proxy(step())
cat("  proxy v2", lab(p$v2), " v3", lab(p$v3), " v4", lab(p$v4), "\n")
cat("  R itself: attributes(structure(numeric(0), label = 'x') * 2) ->", deparse1(attributes(structure(numeric(0), label = "x") * 2)),
    "; on length 1 ->", deparse1(attributes(structure(1, label = "x") * 2)), "\n")

cat("\nIsolating the failing step:\n")
cat("  nest_with_margins(step, .by = v2)                      v2", lab(collect(nest_with_margins(step(), .by = v2))$v2), "\n")
cat("  nest_with_margins(step, rollup(v2), .margin_label=NULL) v2", lab(collect(nest_with_margins(step(), .grouping = rollup(v2), .margin_label = NULL))$v2), "\n")
cat("  nest_with_margins(step, rollup(v2)) [default \"Total\"]  v2", lab(collect(nest_with_margins(step(), .grouping = rollup(v2)))$v2), "\n")
cat("  nest_with_margins(lazy_dt(dt), rollup(v)) [bare column] v ", lab(collect(nest_with_margins(lazy_dt(dt), .grouping = rollup(v)))$v), "\n")

cat("\nNative multi-set composition on the same step (per-set nest, display conversion, union_all):\n")
comp <- union_all(
  tidyr::nest(step() |> mutate(v2c = as.character(v2)) |> select(-v2), data = -v2c),
  tidyr::nest(step() |> mutate(v2c = "Total") |> select(-v2), data = -v2c)
) |> collect()
cat("  outer display column label:", lab(comp$v2c), " (native as.character() drops attributes)\n")
cat("\nNative empty-source control: collect(lazy_dt(dt[0]) |> mutate(v2 = v * 2)) v2 label:",
    lab(collect(lazy_dt(dt[0L]) |> mutate(v2 = v * 2))$v2), "\n")
cat("Native filter-to-empty control: collect(step |> filter(v > 100)) v2 label:",
    lab(collect(step() |> filter(v > 100))$v2), "\n")
