# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# PostgreSQL refuses distinct() on a sorted Margin result, which the guide's
# sentence on later verbs does not say (#2112).
if (!all(nzchar(vapply(c("duckdb", "RSQLite", "DBI"), function(p) system.file(package = p), "")))) { cat("duckdb, RSQLite, DBI not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# vignettes/database_backends.qmd ("Execute in DuckDB") says a Margin order
# "is kept through filter(), head(), rename(), distinct()" on DuckDB, and names
# only count()/tally()/summarise() as refused by DuckDB and PostgreSQL. On
# PostgreSQL a later distinct() of any sorted Margin result (summary with a
# label, typed-missing label, portable path, expansion) is refused by the
# database, because dbplyr folds DISTINCT into the ordered query and the
# Margin-order expressions are not in the select list. The guide does not say so.
# Run as: PGHOST=... PGPORT=... PGUSER=... PGDATABASE=... Rscript cand-1.R
suppressMessages(pkgload::load_all(".", quiet = TRUE))
Sys.setenv(LANGUAGE = "en")
suppressMessages(library(dplyr))
try_rows <- function(q) tryCatch(paste(nrow(collect(q)), "rows"), error = function(e) paste("ERROR:", strsplit(conditionMessage(e), "\n")[[1]][3]))
summ <- function(x, ...) summarize_with_margins(x, revenue = sum(revenue, na.rm = TRUE), .grouping = rollup(region, store), ...)

cat("Expected (guide): distinct() after a sorted Margin result runs, as on DuckDB,",
    "or the guide names PostgreSQL among the backends that refuse it.\n\n")

dk <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
dk_sales <- copy_to(dk, retail_sales, "retail_sales")
cat("DuckDB  distinct(sorted summary):", try_rows(distinct(summ(dk_sales, .sort = "last"))), "\n")
DBI::dbDisconnect(dk, shutdown = TRUE)

if (nzchar(Sys.getenv("PGHOST"))) {
  pg <- DBI::dbConnect(RPostgres::Postgres())
  schema <- paste0("hunt_guides_c1_", Sys.getpid())
  DBI::dbExecute(pg, paste0("CREATE SCHEMA ", schema))
  DBI::dbWriteTable(pg, DBI::Id(schema = schema, table = "retail_sales"), retail_sales)
  x <- tbl(pg, DBI::Id(schema = schema, table = "retail_sales"))
  cat("PostgreSQL observed:\n")
  cat("  unsorted summary |> distinct()        :", try_rows(distinct(summ(x))), "\n")
  cat("  .sort='last' |> distinct()            :", try_rows(distinct(summ(x, .sort = "last"))), "\n")
  cat("  .sort='last', label NULL |> distinct():", try_rows(distinct(summ(x, .sort = "last", .margin_label = NULL))), "\n")
  cat("  .duplicates='keep' sorted |> distinct():", try_rows(distinct(summarize_with_margins(x, revenue = sum(revenue, na.rm = TRUE), .grouping = grouping_sets(region, region), .duplicates = "keep", .sort = "last"))), "\n")
  cat("  sorted expansion |> distinct(region, store):", try_rows(distinct(expand_with_margins(x, .grouping = rollup(region, store), .sort = "last"), region, store)), "\n")
  cat("Native controls on the same PostgreSQL connection:\n")
  base <- x |> group_by(region, store) |> summarise(revenue = sum(revenue, na.rm = TRUE), .groups = "drop")
  cat("  arrange(region, store) |> distinct()                       :", try_rows(distinct(arrange(base, region, store))), "\n")
  cat("  arrange(is.na(region), region, ...) |> distinct() (expr key):", try_rows(distinct(arrange(base, is.na(region), region, is.na(store), store))), "\n")
  DBI::dbExecute(pg, paste0("DROP SCHEMA ", schema, " CASCADE")); DBI::dbDisconnect(pg)
} else cat("PostgreSQL arm did not run: PGHOST is unset.\n")
