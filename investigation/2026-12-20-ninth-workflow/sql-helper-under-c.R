# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On the native adapter a Grouping helper under c() is the text GROUPING(h)
# on DuckDB and PostgreSQL, where the portable adapter returns the flag
# (#2120).
if (!all(nzchar(vapply(c("duckdb", "RSQLite", "DBI"), function(p) system.file(package = p), "")))) { cat("duckdb, RSQLite, DBI not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
#
# A Grouping helper under `c()` on a backend running native GROUP BY GROUPING
# SETS. `summarize_with_margins(t, y = c(grouping_bit(h)), .grouping =
# rollup(g, h))` should give the integer flag 0L/1L per row (?grouping_bit).
# On DuckDB (default options) and PostgreSQL (default `.duplicates`) the
# column instead holds the text 'GROUPING(h)' in every row: the package puts a
# `sql("GROUPING(h)")` fragment in place of the helper, dbplyr 2.6.1 evaluates
# every `c()` as R when the verb captures it (dbplyr #1870), base `c()` drops
# the `sql` class, and the plain string is escaped as a literal. A helper in
# `x %in% c(grouping_bit(h), ...)` or `if_else(c(grouping_bit(h)) == 1L, ...)`
# fails in the database from the same cause. The portable adapter (SQLite,
# `.id` with `.duplicates = "keep"`) and a local data frame return 0/1.
#
# Run: Rscript cand-1.R, with PGHOST, PGPORT, PGUSER and PGDATABASE set for the
# PostgreSQL arm.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))

cat("dbplyr", format(packageVersion("dbplyr")), "\n")
df <- data.frame(
  g = c("a", "a", "b", "b"), h = c("x", "y", "x", "y"), v = c(1, 2, 4, 8)
)

show <- function(label, expr) {
  out <- tryCatch(
    {
      r <- as.data.frame(collect(expr))
      r <- r[order(r$g, r$h), c("g", "h", "y")]
      sprintf("y = [%s] (class %s)", paste(r$y, collapse = ", "),
              class(r$y)[[1]])
    },
    error = function(e) {
      paste("ERROR:", substr(gsub("\n", " ", conditionMessage(e)), 1, 220))
    }
  )
  cat(sprintf("  %-46s %s\n", label, out))
}

# Expected, from ?grouping_bit: 1L where `h` is absent from the row's grouping
# set (the `h = "Total"` rows), 0L otherwise. In the sort order used by
# `show()` (g, h): a/Total, a/x, a/y, b/Total, b/x, b/y, Total/Total.
cat("expected y = [1, 0, 0, 1, 0, 0, 1] (integer flag; a database may return",
    "a double)\n")

cat("\nlocal data frame (contrast):\n")
show("c(grouping_bit(h))", summarize_with_margins(
  df, s = sum(v), y = c(grouping_bit(h)), .grouping = rollup(g, h)
))

run_backend <- function(name, con, grouping_sets = TRUE) {
  cat("\n==", name, "==\n")
  t <- copy_to(con, df, "cand1_t", overwrite = TRUE)
  cat(" observed (native grouping-sets adapter where the backend has one):\n")
  show("c(grouping_bit(h))", summarize_with_margins(
    t, s = sum(v), y = c(grouping_bit(h)), .grouping = rollup(g, h)
  ))
  show("c(grouping_id(g, h)) [expected 1,0,0,1,0,0,3]",
       summarize_with_margins(
         t, s = sum(v), y = c(grouping_id(g, h)), .grouping = rollup(g, h)
       ))
  show("1L %in% c(grouping_bit(h), 5L) [expected TRUE/FALSE]",
       summarize_with_margins(
         t, s = sum(v), y = 1L %in% c(grouping_bit(h), 5L),
         .grouping = rollup(g, h)
       ))
  show("if_else(c(grouping_bit(h)) == 1L, 'm', 'd')",
       summarize_with_margins(
         t, s = sum(v), y = if_else(c(grouping_bit(h)) == 1L, "m", "d"),
         .grouping = rollup(g, h)
       ))
  cat(" same call on the portable adapter (.id + .duplicates = 'keep'):\n")
  show("c(grouping_bit(h))", summarize_with_margins(
    t, s = sum(v), y = c(grouping_bit(h)), .grouping = rollup(g, h),
    .id = "sid", .duplicates = "keep"
  ))
  q <- summarize_with_margins(
    t, s = sum(v), y = c(grouping_bit(h)), .grouping = rollup(g, h)
  )
  sql <- as.character(dbplyr::sql_render(q))
  cat(" rendered select item for y:",
      regmatches(sql, regexpr("[^\n]*AS \"?y\"?,?", sql)), "\n")

  cat(" native controls on the same connection:\n")
  # 1. The database's own GROUPING() over the same grouping sets.
  if (grouping_sets) {
  raw <- tbl(con, dbplyr::sql(paste(
    "SELECT g, h, GROUPING(h) AS y FROM cand1_t",
    "GROUP BY GROUPING SETS ((g, h), (g), ())"
  )))
  r <- as.data.frame(collect(raw))
  cat("  raw GROUPING SETS, GROUPING(h):",
      paste0(ifelse(is.na(r$g), "Total", r$g), "/",
             ifelse(is.na(r$h), "Total", r$h), "=", r$y, collapse = " "),
      "\n")
  }
  # 2. Native per-grain summaries with the constant the helper stands for,
  #    under c(), bound in Grouping-plan order: c() of an R constant works.
  per_grain <- bind_rows(
    summarise(t, s = sum(v), y = c(0L), .by = c(g, h)) |> collect(),
    summarise(t, s = sum(v), y = c(1L), .by = g) |> collect() |>
      mutate(h = "Total"),
    summarise(t, s = sum(v), y = c(1L)) |> collect() |>
      mutate(g = "Total", h = "Total")
  )
  show("native per grain, y = c(<0L|1L>)", per_grain)
  # 3. A row-varying SQL expression under c() natively is refused loudly
  #    under dbplyr 2.6.1 (evaluated as R), not turned into text.
  show("native summarise(y = c(max(v)), .by = g)",
       summarise(t, y = c(max(v)), .by = g) |> mutate(h = "-"))
  # 4. What dbplyr does with the object the package composes: c() of a sql
  #    fragment becomes a string literal.
  show("native summarise(y = c(sql('MAX(v)'))) [text]",
       summarise(t, y = c(dbplyr::sql("MAX(v)")), .by = c(g, h)))
}

con <- DBI::dbConnect(duckdb::duckdb())
run_backend(paste("DuckDB", format(packageVersion("duckdb"))), con)
DBI::dbDisconnect(con, shutdown = TRUE)

con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
run_backend("SQLite (portable adapter only; contrast)", con, grouping_sets = FALSE)
DBI::dbDisconnect(con)

if (nzchar(Sys.getenv("PGHOST"))) {
  con <- DBI::dbConnect(RPostgres::Postgres())
  DBI::dbExecute(con, "CREATE SCHEMA hunt_dbplyr261_cand1")
  DBI::dbExecute(con, "SET search_path = hunt_dbplyr261_cand1")
  tryCatch(
    run_backend("PostgreSQL", con),
    finally = {
      DBI::dbExecute(con, "DROP SCHEMA hunt_dbplyr261_cand1 CASCADE")
      DBI::dbDisconnect(con)
    }
  )
} else {
  cat("\nPostgreSQL arm not run: PGHOST is not set.\n")
}
