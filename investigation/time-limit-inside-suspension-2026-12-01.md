# A time limit delivered inside an interrupt suspension

Investigated: 2026-12-01

Issue #1872 asked whether R can raise an expired `setTimeLimit()` limit inside
`suspendInterrupts()`, where the share-dialect probe's catch-all handler would
read it as the dialect's answer, and whether a package can recognise the
condition it was delivered as. Everything below was established on the same
date by two sessions: #1872's triage, where named, and the implementation
session that wrote this note. Measurements ran on R 4.6.2 and macOS; R's
source was read on trunk.

## R source read

Read by #1872's triage.

| Function | What it does with a time limit |
| --- | --- |
| Unix `R_ProcessEvents()` (`src/unix/sys-unix.c`) | Calls `R_CheckTimeLimits()` without consulting `R_interrupts_suspended`. `R.h` exports it. |
| `R_CheckTimeLimits()` | Raises the expired limit as an error and clears it. |
| `R_CheckUserInterrupt()` | Returns without delivering while interrupts are suspended. |
| Windows `Rsleep()` (`src/gnuwin32/extra.c`) | The wait behind `Sys.sleep()`; calls `R_ProcessEvents()` every 500 ms. |
| Windows `R_ProcessEvents()` (`src/gnuwin32/system.c`) | Checks the limit inline. `HAVE_CHECK_TIME_LIMITS` is absent from the Windows config, so the check skips no calls and raises on the first poll after expiry. |

## Measured

| Fact | Evidence |
| --- | --- |
| A loop of `R_ProcessEvents()` inside `suspendInterrupts(tryCatch(..., error = ))` has the limit caught inside the suspension; a loop of `R_CheckUserInterrupt()` has it delivered only after the suspension. | #1872's triage, a throwaway compiled shim with `setTimeLimit(elapsed = 0.2, transient = TRUE)`. |
| R raises a limit as a `simpleError` whose message is one of `reached elapsed time limit`, `reached CPU time limit`, `reached session elapsed time limit` and `reached session CPU time limit`. | #1872's triage, from the source. This session caught an elapsed limit with the JIT off and read class `simpleError`. |
| `gettext(<message>, domain = "R")` reproduces the raised message in the session's language. | Checked under en, ja and de by #1872's triage. This session printed all four under each language (de: `Zeitlimit erreicht`, `CPU-Zeitlimit erreicht`, `Zeitlimit für die Sitzung erreicht`, `CPU-Zeitlimit für die Sitzung erreicht`) and raised an elapsed limit under ja whose message was identical to the `gettext()` result. |
| dbplyr 2.6.0's `collect()` rewraps a driver error as an `rlang_error` (`Failed to collect lazy table.`) with the original condition in `$parent`. | #1872's triage, by injecting the error into RSQLite's `dbSendQuery`. This session's regression test reaches the same wrapper through a trace on RSQLite 3.54.1's `dbSendQuery`. |

## Read upstream, not run

bigrquery's `dbSendQuery()` builds its result with `bq_job_wait()`, which polls
with `Sys.sleep(pause)` (bigrquery `main`, read by #1872's triage). On Windows
that wait reaches `R_ProcessEvents()`, so a limit expiring during a BigQuery
job is raised inside the probe's suspension. `dplyr::collect()` reaches it
through dbplyr. Of the installed RPostgres, RSQLite, duckdb, RMariaDB, arrow,
curl, httr2 and data.table, no binary referenced `R_ProcessEvents`.

## Not run

- Windows itself: the Windows path above was read in the source only.
- bigrquery itself.
