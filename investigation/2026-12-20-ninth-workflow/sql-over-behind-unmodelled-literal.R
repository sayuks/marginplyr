# Investigated SHA: 3f8078f5828f46b4e9d30c3a95eefe6835aae1aa
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# An OVER behind a literal form or a nested comment the #1976 scan does not
# model keeps the native adapter (#2114).
if (!all(nzchar(vapply(c("duckdb", "DBI"), function(p) system.file(package = p), "")))) { cat("duckdb, DBI not installed; nothing run.\n"); quit(status = 0L) }
Sys.setenv(LANGUAGE = "en")
# Lane unionpath, candidate 3.
# A `sql()` window (`OVER`) is recognized by a tokenizer that knows only
# single-quoted literals, comments and double-quoted identifiers (#1976). A
# quote character inside a literal of another form -- an escape string
# E'it\'s' or a dollar-quoted $$it's$$, both valid on DuckDB and PostgreSQL --
# makes the tokenizer read the following `OVER` as inside a literal. The call
# then takes native GROUPING SETS, where the window runs over every grouping
# set's rows at once, and the summary silently returns another value than the
# per-grain native summary.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressPackageStartupMessages(library(dplyr))
Sys.setenv(LANGUAGE = "en")
d <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = c(1, 2, 4))
fragments <- c(
  control_plain = "CONCAT('n: ', SUM(SUM(v)) OVER (), ' total')",
  escape_string = "CONCAT(E'it\\'s ', SUM(SUM(v)) OVER (), ' total')",
  dollar_quoted = "CONCAT($$it's $$, SUM(SUM(v)) OVER (), $$ it's$$)"
)
run_arm <- function(label, t) {
  cat("\n#####", label, "\n")
  for (nm in names(fragments)) {
    f <- fragments[[nm]]
    cat("\n==", nm, ":", f, "\n")
    m <- tryCatch(
      as.data.frame(collect(summarize_with_margins(
        t, s = sum(v), tot = sql(!!f), .by = g, .grouping = rollup(h),
        .sort = "first"
      ))),
      error = function(e) paste("ERROR:", conditionMessage(e))
    )
    # Native control on the same connection: native dbplyr per grain, bound
    # in Grouping-plan order ({g, h} then {g}); the window runs per grain.
    nat <- tryCatch(
      bind_rows(
        as.data.frame(collect(summarise(group_by(t, g, h), s = sum(v),
                                        tot = sql(!!f), .groups = "drop"))),
        as.data.frame(collect(summarise(group_by(t, g), s = sum(v),
                                        tot = sql(!!f), .groups = "drop")))
      ),
      error = function(e) paste("ERROR:", conditionMessage(e))
    )
    cat("-- margins:\n"); print(m)
    cat("-- native dbplyr per grain:\n"); print(nat)
  }
}
con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "d", d)
run_arm(paste("DuckDB", packageVersion("duckdb")), tbl(con, "d"))
DBI::dbDisconnect(con, shutdown = TRUE)

if (nzchar(Sys.getenv("PGHOST"))) {
  pg <- DBI::dbConnect(RPostgres::Postgres())
  schema <- paste0("hunt_unionpath_", as.integer(Sys.time()))
  DBI::dbExecute(pg, paste0("CREATE SCHEMA ", schema))
  on.exit({
    DBI::dbExecute(pg, paste0("DROP SCHEMA ", schema, " CASCADE"))
    DBI::dbDisconnect(pg)
  })
  DBI::dbWriteTable(pg, DBI::Id(schema = schema, table = "d"), d)
  run_arm("PostgreSQL", tbl(pg, DBI::Id(schema = schema, table = "d")))
  DBI::dbExecute(pg, paste0("DROP SCHEMA ", schema, " CASCADE"))
  DBI::dbDisconnect(pg)
  on.exit()
} else {
  cat("\nPostgreSQL arm did not run: PGHOST is not set.\n")
}
