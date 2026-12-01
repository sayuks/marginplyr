# Investigated SHA: 5df8ac66194af4274c83b4f4a96e9d769bd792d1
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# Rejected candidate: on SQLite a rollup over a volatile lazy input reads the
# source once per grouping set, so subtotals and the grand total differ
# (#919, #1707; the database guide documents the per-set read).
if (!all(nzchar(vapply(c("RSQLite", "DBI", "duckdb"), function(p) system.file(package = p), "")))) { cat("RSQLite, DBI, duckdb not installed; nothing run.\n"); quit(status = 0L) }
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(dplyr); library(dbplyr); library(DBI)})
df <- data.frame(id = 1:200, a = rep(c("p", "q"), 100))
check <- function(label, con, rnd) {
  force(con)
  DBI::dbWriteTable(con, "t", df)
  up <- tbl(con, "t") |> mutate(r = sql(rnd))
  s <- summarize_with_margins(up, s = sum(r), .grouping = rollup(a), .margin_label = "ALL") |> collect() |> as.data.frame()
  detail <- sum(s$s[s$a != "ALL"]); grand <- s$s[s$a == "ALL"]
  cat(sprintf("%-34s subtotals=%s grand=%s %s\n", label, format(detail), format(grand), if (isTRUE(all.equal(detail, grand))) "consistent" else "SUBTOTALS DO NOT ADD UP"))
  e <- expand_with_margins(up, .grouping = rollup(a), .margin_label = "ALL", .id = "g") |> collect() |> as.data.frame()
  by_set <- tapply(e$r, e$g, sum)
  cat(sprintf("%-34s expansion copy sums: %s %s\n", label, paste(format(by_set), collapse = " | "), if (isTRUE(all.equal(by_set[[1]], by_set[[2]]))) "consistent" else "COPIES DIFFER"))
  # control: what a caller-written per-grain composition does natively (same engine)
  nat <- union_all(up |> group_by(a) |> summarise(s = sum(r, na.rm = TRUE)), up |> summarise(s = sum(r, na.rm = TRUE)) |> mutate(a = "ALL")) |> collect() |> as.data.frame()
  cat(sprintf("%-34s native union_all control: subtotals=%s grand=%s\n", label, format(sum(nat$s[nat$a != "ALL"])), format(nat$s[nat$a == "ALL"])))
}
set.seed(1)
check("SQLite", DBI::dbConnect(RSQLite::SQLite(), ":memory:"), "abs(random()) % 1000")
check("DuckDB", DBI::dbConnect(duckdb::duckdb(shared_home = FALSE)), "floor(random() * 1000)::int")
