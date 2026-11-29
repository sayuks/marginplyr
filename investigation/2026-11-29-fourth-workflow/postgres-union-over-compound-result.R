# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# On PostgreSQL a Margin result that is a compound (.duplicates = "keep" with a
# repeated grouping set) doubles rows as the right operand of union() (#1853).
# Needs a PostgreSQL server named by PGHOST, PGPORT, PGUSER and PGDATABASE;
# runs nothing without PGHOST. Every object lives in one schema it drops.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages(library(dplyr))
if (!nzchar(Sys.getenv("PGHOST")) || !requireNamespace("RPostgres", quietly = TRUE)) {
  cat("PGHOST is not set or RPostgres is not installed; nothing run.\n")
  quit(status = 0L)
}
main <- function() {
  con <- DBI::dbConnect(RPostgres::Postgres())
  schema <- paste0("hunt_note_", Sys.getpid())
  DBI::dbExecute(con, paste("CREATE SCHEMA", schema))
  on.exit({
    DBI::dbExecute(con, paste("DROP SCHEMA", schema, "CASCADE"))
    DBI::dbDisconnect(con)
  }, add = TRUE)
  DBI::dbExecute(con, paste("SET search_path TO", schema))
  DBI::dbExecute(con, "SET client_min_messages = warning")
  DBI::dbWriteTable(con, "d", data.frame(g = rep(c("a", "b"), each = 2), k = rep(c("p", "q"), 2), x = c(1, 2, 3, 4)))
  count <- function(q) nrow(collect(q))
  for (keep in c(FALSE, TRUE)) {
    r <- if (keep) {
      summarize_with_margins(tbl(con, "d"), s = sum(x, na.rm = TRUE), .grouping = grouping_sets(g, g, c()), .duplicates = "keep")
    } else {
      summarize_with_margins(tbl(con, "d"), s = sum(x, na.rm = TRUE), .grouping = rollup(g))
    }
    rows <- collect(r)
    DBI::dbWriteTable(con, "peer", as.data.frame(rows), overwrite = TRUE)
    peer <- tbl(con, "peer")
    cat(sprintf("%-28s top node %-18s rows %d, distinct %d | union(peer, r) %d | union(r, r) %d | union(r, peer) %d | setdiff(peer, r) %d (want 0)\n",
                if (keep) "grouping_sets(g, g, c()), keep" else "rollup(g)", class(r$lazy_query)[[1L]],
                nrow(rows), nrow(distinct(rows)), count(union(peer, r)), count(union(r, r)), count(union(r, peer)), count(setdiff(peer, r))))
  }
}
main()
