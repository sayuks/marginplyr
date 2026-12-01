# Exit actions under a pending interrupt or time limit

Investigated: 2026-12-01

Issue #1871 asked whether an exit action on a package frame can be skipped by
an interrupt or a time limit that R delivers as the action begins. Everything
below was established on R 4.6.2 and macOS, on the same date, by three
sessions: the triage session that wrote the issue's plan, at main `5df8ac66`;
#1872's triage, where a row names it; and the implementation session that
wrote this note. Each section says which.

## What R does

Established by the triage session, from experiment scripts that were not
committed and are summarized in the plan comment on #1871, except where a row
names #1872's triage.

| Fact | Evidence |
| --- | --- |
| A pending interrupt skips `on.exit(suspendInterrupts(store))` on a frame entered with interrupts enabled, under both the AST interpreter and bytecode. No suspended region is needed. | A sweep over 1101 offsets of R's evaluation count with an interrupt pending as the frame exits skipped the store at 2–17 offsets. A plain SIGINT with no suspension anywhere skipped it at 7 of 1101 offsets in bytecode. |
| A time limit does the same. | A registered store was skipped in 50 of 300 trials (AST) and 152 of 300 (bytecode). |
| A limit that expires inside a suspension is delivered a few polls after the suspension ends, not at the first. | Observed; `R_CheckTimeLimits()` skips five checks (source only for the reason). |
| An exit action runs under the suspension state its frame was entered with. On a non-local exit R restores that state, so `suspendInterrupts(inner())` makes `inner()`'s exit actions run suspended. | Five cases. Where `allowInterrupts()`'s own exit action was skipped (13–14 of 1101 offsets), the enclosing suspension was still in force at the catching `tryCatch()` every time. |
| `Sys.sleep(x)` with `x > 0` inside `suspendInterrupts()` delivers a pending interrupt on Unix; `Sys.sleep(0)` does not; on Unix a time limit is not delivered there. | 20 of 20 for SIGINT and for `rlang::interrupt()`. R's `R_SelectEx()` clears the suspension for a non-zero wait. |
| `R_ProcessEvents()` raises a time limit without consulting the suspension, on every platform; on Windows `Rsleep()` calls it. | Windows source only (`src/gnuwin32`), not run. Unix measured with a compiled shim in #1872's triage. Filed as #1872. |

R source functions read: `R_CheckUserInterrupt()`, `R_CheckTimeLimits()`,
`R_SelectEx()`, `R_restore_globals()`, and on Windows `Rsleep()` and
`R_ProcessEvents()`. #1872's triage read Unix `R_ProcessEvents()`
(`src/unix/sys-unix.c`).

RSQLite 3.53.3 and duckdb 2.0.1 finished their calls inside a suspension with
an interrupt pending, 20 of 20. RPostgres was not run this way.

## The three sites

Measured by the triage session with the same sweep: 1101 offsets, an
interrupt pending as the frame exits.

| Site | Under `pkgload` | Installed, byte-compiled |
| --- | --- | --- |
| `probe_share_dialect()`: savepoint left open (RSQLite standing in for a transacting RPostgres connection) | 7–15 per scenario, four scenarios | 7–15 per scenario |
| `with_sent_query()`: row still `"invoking"` after the call left | 1–3 | 1–3 |
| `dplyr_auto_name()`: `rlang:::use_as_label_infix` left `FALSE` | 4 | 1101, delivered in rlang's handler runner |

The triage prototype of the fix measured 0 at every site under both builds.

## Reproduced in the implementation session

The sweeps above were not re-run. A simplified time-limit loop, a busy body
whose limit fires inside it, skipped no store in 300 trials under either
build: R clears an expired limit before raising it, so that form never has a
limit left to deliver at exit. It is not the triage experiment's form, and it
neither confirms nor contradicts the 50 and 152 above.

What was reproduced is deterministic. `tests/testthat/helper-pending-interrupt.R`
shadows the calls at which an interrupt is marked pending and delivered, and
against main `5df8ac66`:

- the probe regression test in `test-postgres-share-probe.R` failed: the last
  statement sent was `SAVEPOINT "marginplyr_share_…"`, with no rollback or
  release after it;
- the invocation regression test in `test-sent-query-status-unwind.R` failed:
  the stored status stayed `"invoking"` after the call left, and
  `last_sent_queries(FALSE, TRUE)` returned it as `"invoking"`;
- the label regression test in `test-auto-name-option-unwind.R` passed, as
  expected: rlang's `local_options()` restores from rlang's own handler
  runner, where no shadow reaches. With the restore moved to a base `on.exit()`
  on `dplyr_auto_name()`'s own frame, it failed with the option left `FALSE`.

## Not run

- Windows, in either session.
- A real PostgreSQL server for the skipped cleanup. What a dangling savepoint
  leaves in a caller's transaction is reasoned, not run; if the control
  question itself raised, the transaction is left aborted.
