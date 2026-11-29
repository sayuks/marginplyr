# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A sorted SQLite Margin result as y of an in-place rows_append() or rows_insert()
# carries its internal order columns into the INSERT (#1858).
# Candidate 1: on live SQLite, a sorted Margin result used as `y` of an
# in-place rows_append()/rows_insert() is refused by the database, because the
# SQL dbplyr takes from sql_render(y) carries marginplyr's internal
# `..marginplyr_order_*` columns. A native ordered relation of the same rows
# (arrange() over expressions, the kind of object a sorted result is) works.
Sys.setenv(LANGUAGE = "en")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
cat("RSQLite", as.character(packageVersion("RSQLite")), "dbplyr", as.character(packageVersion("dbplyr")), "\n")
con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
d <- data.frame(g = rep(c("a", "b"), each = 2), k = rep(c("p", "q"), 2), x = c(1, 2, 3, 4))
t <- copy_to(con, d, "d")
mk <- function(nm) {
  DBI::dbExecute(con, paste0("CREATE TABLE ", nm, " (g TEXT, k TEXT, s REAL, PRIMARY KEY (g, k))"))
  tbl(con, nm)
}
show <- function(label, expr) {
  out <- tryCatch({ force(expr); "ok" }, error = function(e) paste("ERROR:", gsub("\n", " ", conditionMessage(e))))
  cat(sprintf("%-44s %s\n", label, substr(out, 1, 260)))
}

r <- summarize_with_margins(t, s = sum(x, na.rm = TRUE), .grouping = rollup(g, k), .sort = "last")
rows <- collect(r)
cat("collect(r):", nrow(rows), "rows, columns", paste(names(rows), collapse = ", "), "\n")
cat("colnames(r):", paste(colnames(r), collapse = ", "), "\n\n")

# Expected: every in-place call below inserts the 7 rows of collect(r).
x1 <- mk("x1"); show("rows_append(x, r, in_place = TRUE)", rows_append(x1, r, in_place = TRUE))
cat("  rows in x1 afterwards:", nrow(collect(x1)), "(expected 7)\n")
x2 <- mk("x2"); show("rows_insert(x, r, in_place = TRUE)", rows_insert(x2, r, by = c("g", "k"), conflict = "ignore", in_place = TRUE))
cat("  rows in x2 afterwards:", nrow(collect(x2)), "(expected 7)\n")
x3 <- mk("x3"); show("rows_upsert(x, r, in_place = TRUE)", rows_upsert(x3, r, by = c("g", "k"), in_place = TRUE))
cat("  rows in x3 afterwards:", nrow(collect(x3)), "(expected 7)\n")

ex <- expand_with_margins(t, .grouping = rollup(g, k), .sort = "first")
x4 <- copy_to(con, collect(ex)[0, ], "x4", temporary = FALSE)
show("expansion: rows_append(x, r, in_place = TRUE)", rows_append(x4, ex, in_place = TRUE))
cat("  rows in x4 afterwards:", nrow(collect(x4)), "(expected", nrow(collect(ex)), ")\n")

cat("\nNative controls on the same connection\n")
stored <- copy_to(con, rows, "stored")
ordered <- arrange(stored, g == "Total", g, k == "Total", k)  # an ordered relation over expressions
n1 <- mk("n1"); show("rows_append(x, arrange(stored, ...), TRUE)", rows_append(n1, ordered, in_place = TRUE))
cat("  rows in n1 afterwards:", nrow(collect(n1)), "\n")
n2 <- mk("n2"); show("rows_insert(x, arrange(stored, ...), TRUE)", rows_insert(n2, ordered, by = c("g", "k"), conflict = "ignore", in_place = TRUE))
cat("  rows in n2 afterwards:", nrow(collect(n2)), "\n")
u <- summarize_with_margins(t, s = sum(x, na.rm = TRUE), .grouping = rollup(g, k))
n3 <- mk("n3"); show("unsorted Margin result: rows_append(TRUE)", rows_append(n3, u, in_place = TRUE))
cat("  rows in n3 afterwards:", nrow(collect(n3)), "\n")

cat("\nThe SQL dbplyr hands the INSERT (sql_render(r)) selects these columns:\n")
print(names(DBI::dbGetQuery(con, as.character(dbplyr::sql_render(r)))))
