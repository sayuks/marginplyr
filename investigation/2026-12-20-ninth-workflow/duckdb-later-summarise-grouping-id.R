# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# A later summarise(grouping_id()) on a DuckDB Margin result returns the
# database's own value (#2113).
if (!all(nzchar(vapply(c("duckdb", "DBI"), function(p) system.file(package = p), "")))) { cat("duckdb, DBI not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# ?grouping_bit Details: "Like every contextual helper, they are refused outside
# that verb, including in a later dplyr::filter() of its result." On DuckDB a
# later grouped summary of a Margin result (or any summarise() of a DuckDB
# table) that calls grouping_id() is not refused: dbplyr passes the name
# through and DuckDB answers with its own grouping_id() (an alias of GROUPING),
# which is 0 for every row of an ordinary GROUP BY, the "Total" margin rows
# included. On SQLite and PostgreSQL the same call is refused (no such
# function), and locally marginplyr refuses it.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
Sys.setenv(LANGUAGE = "en")
suppressMessages(library(dplyr))
show <- function(label, q) {
  r <- tryCatch(as.data.frame(collect(q)), error = function(e) paste("REFUSED:", gsub("\n", " ", substr(conditionMessage(e), 1, 110))))
  cat(sprintf("%-58s ", label)); if (is.character(r)) cat(r, "\n") else { cat("returned\n"); print(r) }
}
later <- function(m) m |> group_by(region) |> summarise(g = grouping_id(region), n = n())

cat("Expected (?grouping_bit): grouping_id() outside summarize_with_margins() is refused,\n",
    "including in a later verb of the Margin result.\n\n")
show("local: later group_by(region) |> summarise(grouping_id)",
     later(summarize_with_margins(retail_sales, revenue = sum(revenue), .grouping = cube(region, channel))))

dk <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
x <- copy_to(dk, retail_sales, "retail_sales")
m <- summarize_with_margins(x, revenue = sum(revenue, na.rm = TRUE), .grouping = cube(region, channel))
show("DuckDB: later filter(grouping_id(region) == 0L)", filter(m, grouping_id(region) == 0L))
show("DuckDB: later group_by(region) |> summarise(grouping_id)", later(m))
show("DuckDB: summarise(.by = region, grouping_id(region)) on input", summarise(x, .by = region, g = grouping_id(region)))
show("DuckDB: same with grouping_bit()", summarise(x, .by = region, g = grouping_bit(region)))
cat("\nSQL DuckDB ran for the later summary:\n"); print(dbplyr::sql_render(later(m)))
DBI::dbDisconnect(dk, shutdown = TRUE)

sq <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
y <- copy_to(sq, retail_sales, "retail_sales")
show("SQLite: later group_by(region) |> summarise(grouping_id)", later(summarize_with_margins(y, revenue = sum(revenue, na.rm = TRUE), .grouping = cube(region, channel))))
DBI::dbDisconnect(sq)
show("DuckDB raw SQL control: SELECT region, grouping_id(region) ... GROUP BY region",
     { dk2 <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE)); DBI::dbWriteTable(dk2, "s", retail_sales)
       r <- DBI::dbGetQuery(dk2, "SELECT region, grouping_id(region) AS g FROM s GROUP BY region ORDER BY region"); DBI::dbDisconnect(dk2, shutdown = TRUE); r })

if (nzchar(Sys.getenv("PGHOST"))) {
  pg <- DBI::dbConnect(RPostgres::Postgres())
  schema <- paste0("hunt_guides_c2_", Sys.getpid())
  DBI::dbExecute(pg, paste0("CREATE SCHEMA ", schema))
  DBI::dbWriteTable(pg, DBI::Id(schema = schema, table = "retail_sales"), retail_sales)
  z <- tbl(pg, DBI::Id(schema = schema, table = "retail_sales"))
  show("PostgreSQL: later group_by(region) |> summarise(grouping_id)", later(summarize_with_margins(z, revenue = sum(revenue, na.rm = TRUE), .grouping = cube(region, channel))))
  DBI::dbExecute(pg, paste0("DROP SCHEMA ", schema, " CASCADE")); DBI::dbDisconnect(pg)
} else cat("PostgreSQL arm did not run: PGHOST is unset.\n")
