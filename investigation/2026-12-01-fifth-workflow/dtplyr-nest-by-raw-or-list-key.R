# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr nest_by_with_margins() refuses a raw or list-based key that the
# collected frame groups (#1883).
if (!all(vapply(c("dtplyr"), requireNamespace, logical(1), quietly = TRUE))) { cat("dtplyr not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(dtplyr)})
cat("marginplyr", format(utils::packageVersion("marginplyr")), " dtplyr", format(packageVersion("dtplyr")), " data.table", format(packageVersion("data.table")), "\n")
err <- function(expr) tryCatch(expr, error = function(e) paste("ERROR:", gsub("\n", " ", substr(conditionMessage(e), 1, 110))))
show <- function(label, x) { cat("--", label, "\n"); if (is.character(x)) cat(x, "\n") else { cat("rows:", nrow(x), " classes:", paste(vapply(x, function(c) class(c)[1], ""), collapse = ","), "\n") } }

df <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5), z = as.raw(1:3))
cat("\n##### raw fixed key, ONE grouping set\n")
show("reference: collect() then dplyr::nest_by(z)", err(ungroup(dplyr::nest_by(collect(lazy_dt(df)), z))))
show("local nest_by_with_margins(df, .by = z)", err(ungroup(nest_by_with_margins(df, .by = z))))
show("dtplyr nest_by_with_margins(lazy_dt(df), .by = z)", err(ungroup(nest_by_with_margins(lazy_dt(df), .by = z))))

cat("\n##### raw dimension, rollup (reference: collect() then per-set nest_by())\n")
ref <- collect(lazy_dt(df))
r1 <- dplyr::nest_by(ref, z) |> ungroup() |> mutate(z = as.character(z))
r2 <- dplyr::nest_by(select(ref, -z)) |> ungroup() |> mutate(z = "Total")
show("reference per set, bound", err(bind_rows(r1, r2)[c("z", "data")]))
show("dtplyr nest_by_with_margins(lazy_dt(df), .grouping = rollup(z))", err(ungroup(nest_by_with_margins(lazy_dt(df), .grouping = rollup(z)))))

cat("\n##### list-based keys that dplyr groups (numeric_version, one grouping set)\n")
dfv <- data.frame(g = c("a", "b", "a")); dfv$k <- numeric_version(c("1.0", "2.0", "1.0"))
show("reference: collect() then dplyr::nest_by(k)", err(ungroup(dplyr::nest_by(collect(lazy_dt(dfv)), k))))
show("dtplyr nest_by_with_margins(lazy_dt(dfv), .by = k)", err(ungroup(nest_by_with_margins(lazy_dt(dfv), .by = k))))
cat("\n##### the caller wrote only the verb and a dtplyr step; the verb collects regardless (?nest_by_with_margins, 'dtplyr inputs')\n")
