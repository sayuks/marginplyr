# Investigated SHA: 155c465b8ce2c73337fb4e3e504064b106968e46
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr a grouping_bit() or grouping_id() summary turns off GForce for
# the call's other summaries (#1920).
if (!all(nzchar(vapply(c("dtplyr", "data.table"), function(p) system.file(package = p), "")))) { cat("dtplyr, data.table not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(dtplyr)})
# On dtplyr, grouping_bit()/grouping_id() is written into each grouped branch's
# data.table `j` as a constant (`b = 0L`), which turns off data.table's GForce
# for the caller's aggregates in that branch. A summary whose per-group type is
# value-dependent outside GForce (median of an integer column over groups of odd
# and even size) then fails, and GForce-kept labels are dropped.
tc <- function(expr) tryCatch(expr, error = function(e) paste("ERROR:", conditionMessage(e)))
dt <- data.table::data.table(g = c("a", "a", "b", "b", "b"), i = c(1L, 2L, 3L, 4L, 6L))

cat("== Symptom 1: refusal\n")
cat("-- expected (plain dplyr per grain on collect(step), Grouping-plan order):\n")
coll <- collect(lazy_dt(dt))
expected <- bind_rows(
  summarise(coll, m = median(i), .by = g) |> mutate(b = 0L),
  summarise(coll, m = median(i)) |> mutate(g = "Total", b = 1L)
)[c("g", "m", "b")]
print(expected)
cat("-- observed: summarize_with_margins(lazy_dt(dt), m = median(i), b = grouping_bit(g), .grouping = rollup(g))\n")
print(tc(collect(summarize_with_margins(lazy_dt(dt), m = median(i), b = grouping_bit(g), .grouping = rollup(g)))))
cat("-- observed with grouping_id(g):\n")
print(tc(collect(summarize_with_margins(lazy_dt(dt), m = median(i), b = grouping_id(g), .grouping = rollup(g)))))
cat("-- same call without the helper (works):\n")
print(tc(collect(summarize_with_margins(lazy_dt(dt), m = median(i), .grouping = rollup(g)))))
cat("-- same call with .id instead of the helper (works):\n")
print(tc(collect(summarize_with_margins(lazy_dt(dt), m = median(i), .grouping = rollup(g), .id = "set"))))
cat("-- same call on the local frame with the helper (works):\n")
print(tc(summarize_with_margins(tibble::as_tibble(dt), m = median(i), b = grouping_bit(g), .grouping = rollup(g))))
cat("-- native control, same backend: summarise(lazy_dt(dt), m = median(i), .by = g)\n")
print(tc(collect(summarise(lazy_dt(dt), m = median(i), .by = g))))
cat("-- native with a caller-written constant (data.table's own rule): summarise(lazy_dt(dt), m = median(i), b = 0L, .by = g)\n")
print(tc(collect(summarise(lazy_dt(dt), m = median(i), b = 0L, .by = g))))

cat("\n== Symptom 2: label of a GForce-kept summary\n")
dl <- data.table::data.table(g = c("a", "b", "a", "b"), k = c("x", "x", "y", "y"), v = c(1, 2, 1, 3))
data.table::setattr(dl$v, "label", "Value")
lab <- function(x) format(attr(x, "label", exact = TRUE))
native <- vapply(list(c("g", "k"), "g", character()), function(s)
  lab(collect(summarise(group_by(lazy_dt(dl), across(all_of(s))), s = sum(v), .groups = "drop"))$s), "")
cat("native per-grain labels of s = sum(v) for sets (g,k), (g), ():", native, "-> ADR 0042 combination: Value\n")
cat("observed without helper:", lab(collect(summarize_with_margins(lazy_dt(dl), s = sum(v), .grouping = rollup(g, k)))$s), "\n")
cat("observed with grouping_bit(g):", lab(collect(summarize_with_margins(lazy_dt(dl), s = sum(v), b = grouping_bit(g), .grouping = rollup(g, k)))$s), "\n")
cat("observed with share_of_total(s) (generated column kept out of j):", lab(collect(summarize_with_margins(lazy_dt(dl), s = sum(v), p = share_of_total(s), .grouping = rollup(g, k)))$s), "\n")
cat("observed on derived step v2 = v * 2, sum(v2) + grouping_bit(g):", lab(collect(summarize_with_margins(lazy_dt(dl) |> mutate(v2 = v * 2), s = sum(v2), b = grouping_bit(g), .grouping = rollup(g, k)))$s), "\n")
cat("\nrendered branch j (show_query):\n")
print(show_query(summarize_with_margins(lazy_dt(dt), m = median(i), b = grouping_bit(g), .grouping = rollup(g))))
