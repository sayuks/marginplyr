# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A summary over an Arrow Dataset query that overwrites a partition column
# returns the partition's stored values (#1875).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(dplyr); library(arrow)})
# A hive-partitioned Parquet Dataset whose partition column `yr` is overwritten by the caller's own mutate().
df <- data.frame(yr = rep(c(2020L, 2021L), each = 4), g = rep(c("a", "b"), 4), v = 1:8 + 0.5)
d <- tempfile("ds"); dir.create(d)
write_dataset(df, d, partitioning = "yr")
ds <- open_dataset(d)
cat("arrow", as.character(packageVersion("arrow")), " partition field type:", ds$schema$GetFieldByName("yr")$type$ToString(), "\n")
q <- ds |> mutate(yr = yr + 1000L)        # caller's step: shift the partition column
tab <- arrow_table(df) |> mutate(yr = yr + 1000L)   # same pipeline over an in-memory Table
show <- function(label, x) { cat("\n--", label, "\n"); print(as.data.frame(x)) }
show("EXPECTED/native: group_by(yr) |> summarise() on the Dataset query",
     q |> group_by(yr) |> summarise(s = sum(v)) |> collect())
show("OBSERVED: summarise_with_margins(.grouping = rollup(yr)) on the Dataset query",
     q |> summarise_with_margins(s = sum(v), .grouping = rollup(yr)) |> collect())
show("control: same marginplyr call on the in-memory Table",
     tab |> summarise_with_margins(s = sum(v), .grouping = rollup(yr)) |> collect())
show("OBSERVED: fixed key .by = yr (no margin dimension)",
     q |> summarise_with_margins(s = sum(v), .by = yr, .grouping = rollup(g)) |> collect() |> arrange(yr, g))
show("native .by yr + g",
     q |> group_by(yr, g) |> summarise(s = sum(v)) |> collect() |> arrange(yr, g))
show("OBSERVED: max(yr) summary",
     q |> summarise_with_margins(m = max(yr), .grouping = rollup(g)) |> collect() |> arrange(g))
show("native max(yr) by g", q |> group_by(g) |> summarise(m = max(yr)) |> collect() |> arrange(g))
cat("\n-- native control with the same stacked composition marginplyr builds (collapse() before the grouping key):\n")
print(as.data.frame(q |> collapse() |> group_by(yr) |> summarise(s = sum(v)) |> collect()))
# Second trigger, no arithmetic: another column renamed onto the hidden partition's name.
r <- ds |> select(g, v) |> rename(yr = g)
show("EXPECTED/native: select(g, v) |> rename(yr = g) |> group_by(yr) |> summarise()",
     r |> group_by(yr) |> summarise(s = sum(v)) |> collect())
show("OBSERVED: summarise_with_margins(.grouping = rollup(yr)) on that query (yr values are the partition's, not g's)",
     r |> summarise_with_margins(s = sum(v), .grouping = rollup(yr)) |> collect())
show("control: same on in-memory Table",
     arrow_table(df) |> select(g, v) |> rename(yr = g) |> summarise_with_margins(s = sum(v), .grouping = rollup(yr)) |> collect())
# One grouping set only (no union at all) still shows it, so the union is not the cause:
show("OBSERVED: .grouping = grouping_set(yr), a single set",
     q |> summarise_with_margins(s = sum(v), .grouping = grouping_set(yr)) |> collect())
