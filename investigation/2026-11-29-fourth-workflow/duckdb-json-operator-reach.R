# Investigated SHA: c59cc558e92c72ee279c3ca2c2c00875f5294378
# Run from the repository root: Rscript <this file>. Prints observed behaviour.
# With the json extension loaded, which caller macro named like a JSON function
# or operator does a JSON form reach without writing it, and is the statement
# admitted to typed metadata? Needs the extension in the package cache
# (tools::R_user_dir("marginplyr", "cache"), duckdb-json/); runs nothing without it.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
if (!requireNamespace("duckdb", quietly = TRUE)) { cat("duckdb is not installed; nothing run.\n"); quit(status = 0L) }
version <- as.character(utils::packageVersion("duckdb"))
extension <- Sys.glob(file.path(tools::R_user_dir("marginplyr", "cache"), "duckdb-json", paste0("v", version), "*", "json.duckdb_extension"))
if (!length(extension)) { cat("No json extension for duckdb", version, "in the cache; nothing run.\n"); quit(status = 0L) }
open <- function() {
  con <- DBI::dbConnect(duckdb::duckdb())
  DBI::dbExecute(con, paste0("LOAD '", extension[[1L]], "'"))
  DBI::dbWriteTable(con, "t", data.frame(j = '{"a":1}', n = 1L))
  con
}
source <- c("no relation" = "(SELECT '{\"a\":1}'::JSON AS j) s", "a table" = "t")
forms <- c("SELECT j -> 'a' AS x, 1 AS n FROM %s", "SELECT j ->> 'a' AS x, 1 AS n FROM %s",
           "SELECT j -> '$.a' AS x, 1 AS n FROM %s", "SELECT j ->> '$.a' AS x, 1 AS n FROM %s",
           "SELECT j::JSON AS x, 1 AS n FROM %s", "SELECT CAST(j AS JSON) AS x, 1 AS n FROM %s")
con <- open()
names <- DBI::dbGetQuery(con, "SELECT DISTINCT function_name FROM duckdb_functions() WHERE function_name LIKE '%json%' OR function_name IN ('->', '->>') ORDER BY 1")[[1L]]
DBI::dbDisconnect(con, shutdown = TRUE)
cat("duckdb", version, "|", length(names), "JSON function names tried as caller macros\n")
admitted <- function(con, sql) {
  tryCatch({ inspect_grouping(dplyr::tbl(con, dplyr::sql(sql)), .grouping = grouping_set(tidyselect::where(is.numeric)), .format = "list"); "admitted" },
           error = function(e) "refused")
}
for (name in names) {
  con <- open()
  for (parameters in c("a", "a, b", "a, b, c")) {
    made <- tryCatch({ DBI::dbExecute(con, sprintf("CREATE OR REPLACE TEMP MACRO %s(%s) AS 'REACHED'", DBI::dbQuoteIdentifier(con, name), parameters)); TRUE }, error = function(e) FALSE)
    if (!made) next
    for (kind in names(source)) for (form in forms) {
      sql <- sprintf(form, source[[kind]])
      value <- tryCatch(as.character(DBI::dbGetQuery(con, sql)$x), error = function(e) "")
      if (any(value == "REACHED")) cat(sprintf("  %-4s(%s) reached from %-11s by %-42s typed metadata %s\n", name, parameters, kind, sprintf(form, "..."), admitted(con, sql)))
    }
  }
  DBI::dbDisconnect(con, shutdown = TRUE)
}
cat("ADR 0020 admits a statement naming no relation and no call head; with a relation the reach is refused.\n")
