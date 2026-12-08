# Investigated SHA: f974495f5994b7154f42fca77bcd09ae75c16850
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On SQLite a caller's sql() fragment naming a Boolean-word column reads a
# literal instead of the column (#1971).
if (!all(nzchar(vapply(c("RSQLite", "duckdb"), function(p) system.file(package = p), "")))) { cat("RSQLite, duckdb not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# A caller's sql() fragment that reads a non-grouping SQLite column named
# `TRUE` inside a summary: marginplyr renames the column to a private alias
# below the summary, so SQLite's double-quoted-identifier fallback reads the
# string literal 'TRUE' and the sum is silently 0.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
DBI::dbWriteTable(con, "tb", data.frame(
  g = c("a", "a", "b", "b"), v = 1:4,
  `TRUE` = c(10L, 20L, 30L, 40L), check.names = FALSE
))
DBI::dbWriteTable(con, "tw", data.frame(
  g = c("a", "a", "b", "b"), v = 1:4, T1 = c(10L, 20L, 30L, 40L)
))
tb <- tbl(con, "tb")
tw <- tbl(con, "tw")
show <- function(label, expr) {
  r <- tryCatch(as.data.frame(expr), error = function(e) {
    paste("ERROR:", gsub("\n", " ", conditionMessage(e)))
  })
  cat("==", label, "\n")
  print(if (is.data.frame(r)) arrange(r, g) else r)
}
cat("Expected: g = a, b, Total; s = 30, 70, 100 (integer sums of `TRUE`)\n")
show("marginplyr, sql('\"TRUE\"')",
     collect(summarize_with_margins(tb, s = sum(sql('"TRUE"')),
                                    .grouping = rollup(g))))
show("marginplyr, sql('\"TRUE\"'), .sort = 'last'",
     collect(summarize_with_margins(tb, s = sum(sql('"TRUE"')), m = max(sql('"TRUE"')),
                                    .grouping = rollup(g), .sort = "last")))
show("marginplyr, sql('`TRUE`')",
     collect(summarize_with_margins(tb, s = sum(sql("`TRUE`")),
                                    .grouping = rollup(g))))
show("marginplyr twin, sql('\"T1\"')",
     collect(summarize_with_margins(tw, s = sum(sql('"T1"')),
                                    .grouping = rollup(g))))
show("native per-grain union_all on the same connection, sql('\"TRUE\"')",
     collect(union_all(
       summarise(group_by(tb, g), s = sum(sql('"TRUE"'))),
       mutate(summarise(tb, s = sum(sql('"TRUE"'))), g = "Total")
     )))
show("native per-grain union_all on the same connection, sql('`TRUE`')",
     collect(union_all(
       summarise(group_by(tb, g), s = sum(sql("`TRUE`"))),
       mutate(summarise(tb, s = sum(sql("`TRUE`"))), g = "Total")
     )))
cat("\nScope: inputs where native per-grain summaries resolve the fragment\n")
nat <- function(x) union_all(
  summarise(group_by(x, g), s = sum(sql('"TRUE"'))),
  mutate(summarise(x, s = sum(sql('"TRUE"'))), g = "Total")
)
for (nm in c("filter", "select", "union_all")) {
  x <- switch(nm, filter = filter(tb, v > 1L), select = select(tb, `TRUE`, g),
              union_all = union_all(tb, tb))
  show(paste(nm, "input, native"), collect(nat(x)))
  show(paste(nm, "input, marginplyr"),
       collect(summarize_with_margins(x, s = sum(sql('"TRUE"')),
                                      .grouping = rollup(g))))
}
cat("(union_all: native is 0 too, SQLite renames the column in the subquery;",
    "out of scope)\n\n")
dk <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
DBI::dbWriteTable(dk, "tb", as.data.frame(collect(tb)))
show("DuckDB control, marginplyr, sql('\"TRUE\"')",
     collect(summarize_with_margins(tbl(dk, "tb"), s = sum(sql('"TRUE"')),
                                    .grouping = rollup(g))))
DBI::dbDisconnect(dk, shutdown = TRUE)
cat("Rendered marginplyr SQL (inner projection renames `TRUE`):\n")
cat(grep("TRUE", strsplit(dbplyr::sql_render(summarize_with_margins(
  tb, s = sum(sql('"TRUE"')), .grouping = grouping_set(g)
)), "\n")[[1]], value = TRUE), sep = "\n")
DBI::dbDisconnect(con)
