# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On dtplyr the nesting verbs refuse a complex dimension under the default
# label (a comment on #1879).
if (!all(nzchar(vapply(c("dtplyr", "tidyr"), function(p) system.file(package = p), "")))) { cat("dtplyr, tidyr not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({library(dplyr); library(dtplyr)})
cat("marginplyr", format(utils::packageVersion("marginplyr")), " dtplyr", format(packageVersion("dtplyr")), " data.table", format(packageVersion("data.table")), "\n")
err <- function(expr) tryCatch(expr, error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e))))
df <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5), z = complex(real = 1:3, imaginary = 0))

cat("\n-- expected: the same call on the local frame (complex dimension, character label)\n")
print(as.data.frame(nest_with_margins(df, .grouping = rollup(z))[c("z")]))

cat("\n-- observed: nest_with_margins on a dtplyr step\n")
print(err(collect(nest_with_margins(lazy_dt(df), .grouping = rollup(z)))))
cat("\n-- observed: nest_by_with_margins on a dtplyr step\n")
print(err(nest_by_with_margins(lazy_dt(df), .grouping = rollup(z))))

cat("\n-- native control, same dtplyr step: per-set tidyr::nest() with the display conversion, union_all()\n")
lz <- lazy_dt(df)
s1 <- tidyr::nest(lz, data = -z) |> mutate(z = as.character(z))
s2 <- tidyr::nest(select(lz, -z), data = everything()) |> mutate(z = "Total") |> relocate(z)
print(err(as.data.frame(collect(union_all(s1, s2))[c("z")])))
cat("\n-- native one set (no union): complex key is accepted by data.table's by\n")
print(err(collect(nest_with_margins(lazy_dt(df), .by = z))[c("z")]))
cat("\n-- same on expansion: native union_all of per-set mutate()\n")
e1 <- mutate(lz, z = as.character(z)); e2 <- mutate(lz, z = "Total")
print(err(nrow(collect(union_all(e1, e2)))))
print(err(nrow(collect(expand_with_margins(lz, .grouping = rollup(z))))))
