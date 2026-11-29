# Whether the connection's SQLite library carries the CTE-expansion cursor
# guard of SQLite 3.54.0 and 3.54.1. That guard rejects every CTE reference
# once the statement has allocated about 1,000 cursors, which a shared-source
# plan of 250 or more grouping sets reaches (#1849). SQLite removed it on
# `branch-3.54` for 3.54.2 and replaced it on trunk with `SQLITE_LIMIT_CTES`,
# so the predicate is false for every later release. RSQLite's `dbGetInfo()`
# reports the linked library version without sending SQL.
sqlite_has_cte_cursor_guard <- function(con) {
  version <- numeric_version(DBI::dbGetInfo(con)$db.version)
  version >= "3.54.0" && version < "3.54.2"
}

# Asserts that `object` fails with the guard's error. dbplyr wraps it as
# "Failed to collect lazy table.", so the fragment is matched on the parent
# condition SQLite raised rather than on the wrapper.
expect_sqlite_cte_cursor_guard_error <- function(object) {
  raised <- expect_error(object)
  expect_match(conditionMessage(raised$parent), "nested too deep",
               fixed = TRUE)
}
