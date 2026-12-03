# A refused duckplyr view drop

Investigated: 2026-12-02

Issue #1901 reported `test-duckplyr-input.R::no as_tbl() view outlives the
tests that made it` failing intermittently in the duckplyr suite-coverage job,
next to a worker message carrying DuckDB's INTERNAL error "Connection already
working on another query". The issue's suspected cause was a finalizer landing
inside the helper's own `dbGetQuery()` on duckplyr's connection. That cause was
replaced by the one below.

Versions: duckplyr 1.2.2, duckdb 2.0.1, R 4.6, macOS arm64.

## What the CI evidence says

In run 46836956199 (`main`, b836d227) the duckplyr job logged, at 09:04:55,
`> test-duckplyr-input.R: {"exception_type":"INTERNAL","exception_message":"Connection already working on another query",...}`.
A `> file:` line is output a parallel worker forwards, not a test result. The
aggregate job then reported the test as failed in its one configuration. It
did not report an error.

`duckplyr::as_tbl()` registers this finalizer on the view's guard:

```r
reg.finalizer(scope_guard, function(e) {
  tryCatch(DBI::dbExecute(con, paste0("DROP VIEW ", name)),
           error = function(e) message(conditionMessage(e)))
}, onexit = FALSE)
```

So the logged line is the finalizer's own `message()`. Its `DROP VIEW` was
refused, the refusal was swallowed, and nothing retries the drop. The view
therefore outlived its guard, and the last test's assertion failed when it
found the view.

## Where the refusal comes from

duckdb-r v2.0.1 `src/signal.cpp` throws the message from
`ScopedInterruptHandler`'s constructor when another instance exists. The
instance pointer is a single static, so the check is process-wide and not
per connection. `rapi_prepare()`, `rapi_execute_impl()`, relation execution
and data frame registration each hold one for their duration. The comment in
`rapi_prepare()` says the refusal is deliberate: it gives "fast failure
instead of deadlock" for re-entrant calls.

R runs pending finalizers at R-level evaluation points, not inside C
allocation. Probes showed this. A finalizer that a collection during result
conversion made pending ran afterwards in `duckdb_post_execute()`'s
`stopifnot()`, never during the C call. A plain `dbGetQuery()` therefore has
no window, and that includes the helper's.

R code that duckdb-r evaluates while a handler is held does open a window. A
probe ran `test-duckplyr-input.R` under `gctorture2(2500)` and traced
`message()` for the refusal. It recorded three refused drops, and all three had
the same stack: `DBI::dbWriteTable(con, "rows", ...)` in "duckplyr's macros
are recognized by name and stored definition". `con` there is a
`duckdb_test_connection()`, not duckplyr's. Its `dbExistsTable()` probe makes
`rapi_prepare()` fail. That failure calls `duckdb:::rapi_error()` from C,
which runs `rlang::abort()` and then `trace_back()`, all while the
`rapi_prepare` handler is alive. A finalizer for a guard from an earlier test
ran there.

## Reproductions

Deterministic stand-in, with `gc()` placed where the error's R code runs:

```r
dp <- utils::getFromNamespace("get_default_duckdb_connection", "duckplyr")()
other <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
local({
  x <- duckplyr::as_tbl(duckplyr::as_duckdb_tibble(data.frame(a = 1:3)))
  invisible(NULL)
})
try(withCallingHandlers(
  DBI::dbGetQuery(other, "SELECT * FROM no_such_table"),
  error = function(e) invisible(gc())
), silent = TRUE)
gc()
DBI::dbGetQuery(dp, "SELECT view_name FROM duckdb_views()
                     WHERE view_name LIKE 'as_tbl_duckplyr_%'")  # still 1 row
```

Over the real test files, the probe was
`trace("rapi_error", where = asNamespace("duckdb"), tracer = quote(if (identical(context, "rapi_prepare")) gc()))`,
followed by `testthat::test_file()`. Before the fix, the last test of
`test-duckplyr-input.R` failed on every run (11 tests, 1 failed, 0 errored),
and three refusals were printed. `test-sent-query-details.R` passed. Without
the `context` condition, a `gc()` inside other duckdb-r errors hung the
process at 1% CPU. That hang looks like duckdb/duckdb-r#3086 (finalizing a
connection while R code runs under a query). It is a consequence of the probe
and not of the suite.

## Package exposure

As of merge-base 58c54de7, no function under `R/` called `as_tbl()`. The
caller converted, and a Margin result only carried the caller's guard
(`finalize_margin_operation()` in `R/margin-operation.R`). marginplyr did send
statements it expected to fail. Under the same `rapi_error` probe, a
`summarize_with_margins()` call with `share_of_total()` over an `as_tbl()`
input raised one Binder Error, "Could not choose a best candidate function for
the function call sum(STRING...)". Its call stack ran through
`share_dialect_verdict()`, `probe_share_dialect()` and
`probe_share_dialect_answer()`. That error refused the drop of an unrelated
`as_tbl()` view the caller had already let go of, and the view stayed until
the session ended.

The observed effect was a leaked temporary view and a JSON line on the
caller's console. The verb's results matched. At that commit
`validate_duckdb_view_metadata()` admitted an `as_tbl_duckplyr_*` view only
when a query referenced it, and nothing referenced a view whose guard was
gone. A natural occurrence also needs a garbage collection to land inside that
error path while a guard is unreachable. The probe forced that collection
instead, so this measures exposure and not frequency.

What was not observed: the CI worker's own call site. The run's
suite-coverage artifact was not downloaded, so the CI failure is attributed to
this mechanism by its message and its outcome (failed, not errored), not by a
captured stack.

## Upstream search

On 2026-12-02 no issue in tidyverse/duckplyr or duckdb/duckdb-r reported a
refused `as_tbl()` view drop. duckdb/duckdb-r#3086 and #1397 are the nearest:
both concern R code that runs under a query.
