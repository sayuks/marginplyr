# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# An expansion over an Arrow Dataset query that overwrites a partition column
# returns the partition's stored values in every set (#1875).
if (!all(nzchar(vapply(c("arrow"), function(p) system.file(package = p), "")))) { cat("arrow not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(dplyr); library(arrow)})
# expand_with_margins() over a hive Dataset whose partition column `yr` is overwritten by the caller's mutate().
df <- data.frame(yr = rep(c(2020L, 2021L), each = 2), g = c("a", "b", "a", "b"), v = 1:4 + 0.5)
d <- tempfile("ds"); dir.create(d); write_dataset(df, d, partitioning = "yr")
q <- open_dataset(d) |> mutate(yr = yr + 1000L)
tab <- arrow_table(df) |> mutate(yr = yr + 1000L)
# Row-copy oracle: each source row once per grouping set; the omitted dimension is "Total".
src <- q |> collect()
oracle <- bind_rows(mutate(src, yr = as.character(yr), .id = 1L), mutate(src, yr = "Total", .id = 2L)) |> arrange(.id, v)
cat("EXPECTED (row-copy oracle)\n"); print(as.data.frame(oracle))
for (what in c("with .id", "no .id")) {
  idarg <- if (what == "with .id") ".id" else NULL
  r <- q |> expand_with_margins(.grouping = rollup(yr), .id = idarg) |> collect() |> arrange(v, yr)
  cat("\nOBSERVED Dataset,", what, "\n"); print(as.data.frame(r))
}
r <- q |> expand_with_margins(.grouping = rollup(yr), .id = ".id", .sort = "last") |> collect()
cat("\nOBSERVED Dataset, .sort = last\n"); print(as.data.frame(r))
r <- tab |> expand_with_margins(.grouping = rollup(yr), .id = ".id") |> collect() |> arrange(.id, v)
cat("\ncontrol: same call over in-memory Table\n"); print(as.data.frame(r))
cat("\nnative control: Dataset query + mutate + collect\n"); print(as.data.frame(q |> collect()))
# Native control the Rd defines the verb by ("mutate() once per grouping set, combined with union_all()"), on the same Dataset query:
u <- union_all(q |> mutate(yr = as.character(yr), .id = 1L), q |> mutate(yr = "Total", .id = 2L))
cat("\nNATIVE union_all of per-set mutate() on the same Dataset query (correct: 3020/3021)\n")
print(as.data.frame(collect(u) |> arrange(.id, v)))
# The same native composition once a collapse() sits between the caller's mutate() and the branches (what the package inserts):
u3 <- union_all(q |> collapse() |> mutate(yr = as.character(yr), .id = 1L), q |> collapse() |> mutate(yr = "Total", .id = 2L))
cat("\nNATIVE union_all with collapse() under the branches (reproduces: 2020/2021)\n")
print(as.data.frame(collect(u3) |> arrange(.id, v)))
