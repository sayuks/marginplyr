# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# An unsorted SQLite Margin result that is a bare compound query gives wrong
# rows as the right operand of a set operation (#1853).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
if (!requireNamespace("RSQLite", quietly = TRUE)) { cat("RSQLite is not installed; nothing run.\n"); quit(status = 0L) }
con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
d <- data.frame(g = rep(c("a", "b"), each = 2), k = rep(1:2, 2), x = 1:4 + 0)
t <- copy_to(con, d, "d")
count <- function(q) nrow(collect(q))
show <- function(label, r, name) {
  rows <- collect(r)
  other <- copy_to(con, rows, name)
  cat(sprintf("%-34s rows %2d | setdiff(other, r) %2d (want 0) | union(other, r) %2d (want %d) | setdiff(r, r) %2d (want 0) | setdiff(r, other) %2d (want 0)\n",
              label, nrow(rows), count(setdiff(other, r)), count(union(other, r)), nrow(distinct(rows)),
              count(setdiff(r, r)), count(setdiff(r, other))))
}
cat("Class of the result:", class(summarize_with_margins(t, s = sum(x, na.rm = TRUE), .grouping = rollup(g, k)))[[1L]], "\n")
show("summary rollup(g, k)", summarize_with_margins(t, s = sum(x, na.rm = TRUE), .grouping = rollup(g, k)), "o1")
show("expansion rollup(g, k)", expand_with_margins(t, .grouping = rollup(g, k)), "o2")
show("expansion, one grouping set", expand_with_margins(t, .grouping = grouping_set(g)), "o3")
show("summary with .id (a single SELECT)", summarize_with_margins(t, s = sum(x, na.rm = TRUE), .grouping = rollup(g, k), .id = "id"), "o4")
cat("\nNative control, a union_all() chain the caller writes:\n")
n <- union_all(summarise(group_by(t, g, k), s = sum(x, na.rm = TRUE), .groups = "drop"),
               mutate(summarise(group_by(t, g), s = sum(x, na.rm = TRUE)), k = NA_integer_) |> select(g, k, s))
other <- copy_to(con, collect(n), "o5")
cat(sprintf("  rows %d | setdiff(other, n) %d (want 0) | setdiff(n, n) %d (want 0)\n", count(n), count(setdiff(other, n)), count(setdiff(n, n))))
cat("\nThe statement dbplyr writes for setdiff(other, r), first lines:\n")
r <- summarize_with_margins(t, s = sum(x, na.rm = TRUE), .grouping = rollup(g, k))
writeLines(paste(" ", utils::head(strsplit(as.character(dbplyr::sql_render(setdiff(tbl(con, "o1"), r))), "\n")[[1L]], 9L)))
DBI::dbDisconnect(con)
