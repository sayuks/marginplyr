# Catch-all handlers in `R/` and a caller's time limit

Investigated: 2026-12-01

Issue #1873 asked for every construct in `R/` that can catch an error, what
each one would do with a `setTimeLimit()` limit it caught, and a disposition for
each that would read the limit as an answer. The audited SHA was c39e42a5, the
integration branch carrying #1871 and #1872. Measurements ran on R 4.6.2 and
macOS.

## Population

What was searched for: every call to `tryCatch()`, `withCallingHandlers()`,
`try()` and `rlang::try_fetch()` in `R/*.R`, found from R's parse data so that
roxygen examples and comments are excluded and a handler argument is read
whatever it is spelled as. Each call is one row, whatever it catches; a row
whose handlers name only classes a limit never carries (`warning`,
`interrupt`, `vctrs_error_*`, `marginplyr_*`) or only `finally` is kept and
read as catching no limit. Run from the repository root:

```r
handlers <- c("tryCatch", "withCallingHandlers", "try", "try_fetch")
for (f in sort(list.files("R", "[.]R$", full.names = TRUE))) {
  pd <- utils::getParseData(parse(f, keep.source = TRUE))
  top <- pd[pd$parent == 0 & pd$token == "expr", ]
  for (i in which(pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% handlers)) {
    call <- pd$parent[pd$id == pd$parent[i]]
    args <- pd$text[pd$parent == call & pd$token == "SYMBOL_SUB"]
    outer <- top[top$line1 <= pd$line1[i] & top$line2 >= pd$line1[i], ]
    name <- pd$text[pd$token == "SYMBOL" & pd$line1 == outer$line1 &
                      pd$col1 == outer$col1]
    cat(basename(f), name[1], pd$text[i],
        paste(setdiff(args, c("expr", "finally", "silent", "outFile")),
              collapse = ","), "\n", sep = "\t")
  }
}
```

It printed 87 rows at c39e42a5, in the order of the table below. No `try()`
or `try_fetch()` call was found, and a grep of `R/` for `catch_cnd`,
`with_handlers`, `safely`, `possibly`, `globalCallingHandlers` and
`do.call(tryCatch` found no use either.

## How each field was decided

- **Suspended**: whether the handler runs inside `suspendInterrupts()`, read
  from the call sites of its function. The five verbs' own
  `suspendInterrupts()` blocks were read and hold only the reset of the
  sent-query scope, so they suspend none of these rows. A row reached both ways is given per caller.
- **Exposed**: whether the guarded call runs a driver on a caller-supplied
  connection, or a caller-supplied expression, function or method, as #1873's
  brief amendment defines it. Where it does not, the code it runs is named.
- **Reads as**: what the frame holding the handler, and its caller, do with
  the value the handler returns or the error it raises.
- **Limit**: what that reading does to a limit: *ends* (the call still ends
  with another error), *fallback* (the call goes on with a fallback value and
  no limit), *wrong answer*, *cached verdict*, or *none* (the handler cannot
  catch a limit, or passes the caught condition on unchanged).
- **Disposition**, for every *fallback* or *wrong answer* row and every
  suspended exposed row: *Recognise* (re-signal a recognised limit), *Accept*
  (a comment at the site), *#1872* for the two rows that issue fixed, or
  *none required* for a handler that re-raises the caught condition
  unchanged. Which of the first two a row takes is decided by the rule in
  `design/architecture.md`, *Exit actions and interrupt suspension*.
- **Interrupt inside the suspension** is given for suspended rows only.

## Inventory

| # | File | Function | Construct: catches | Suspended | Exposed | Reads a caught error as | Limit | Disposition |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 1 | backend-metadata.R | `dtplyr_standard_method_promise` | tryCatch: error | No | No: rlang's promise readers, namespace reads | not a standard registration | fallback | Recognise |
| 2 | backend-metadata.R | `dtplyr_join_set_types_match` | tryCatch: error | No | Yes: proxies over the caller's data.table steps | types differ | fallback | Recognise |
| 3 | backend-metadata.R | `dtplyr_selection_proxy` | tryCatch: error | No | Yes | refusal `abort_unsafe_dtplyr_metadata()` | ends | — |
| 4 | backend-metadata.R | `sql_render.marginplyr_duckdb_selection` | tryCatch: marginplyr_error | Both callers | — | — | none | — |
| 5 | backend-metadata.R | `grouping_selection_proxy` | tryCatch: error | No | Yes | re-raised, or the PIVOT refusal with it as parent | ends | — |
| 6 | conditions.R | `coalesce_margin_interrupts` | withCallingHandlers: interrupt | Yes | — | — | none | — |
| 7 | conditions.R | `with_branch_conditions` | tryCatch: error | No | Yes | restated and re-raised | ends | — |
| 8 | conditions.R | `with_branch_conditions` | withCallingHandlers: interrupt, warning | No | — | — | none | — |
| 9 | conditions.R | `with_generated_summary_check` | tryCatch: marginplyr_error | No | — | — | none | — |
| 10 | conditions.R | `report_branch_warnings` | tryCatch: error, interrupt | No | Yes: caller warnings replayed | replay error, raised after the loop | ends | — |
| 11 | duckdb-csv-metadata.R | `duckdb_duckplyr_macros` | tryCatch: error | Per caller: yes under row 4's render, through the catalog read it makes; no under `validate_duckdb_csv_query()` | No: a namespace read | duckplyr's macros unknown | fallback | Accept |
| 12 | duckdb-csv-metadata.R | `duckdb_stored_macros` | tryCatch: error | Per caller: yes under row 4's render, through the catalog read it makes; no under `validate_duckdb_csv_query()` | No: the duckdb driver, on a private in-memory connection marginplyr opens | no stored macros matched | fallback | Recognise |
| 13 | duckplyr-input.R | `with_duckplyr_prudence` | withCallingHandlers: error | No | Yes | calling handler; a limit has no duckplyr trace and passes | none | — |
| 14 | grouping-adapter-native.R | `summarize_margin_native` | tryCatch: error | No | Yes | restated and re-raised | ends | — |
| 15 | grouping-adapter-union.R | `bind_margin_branches` | withCallingHandlers: vctrs_error_incompatible_type | No | — | — | none | — |
| 16 | grouping-adapter-union.R | `summarize_margin_branch` | withCallingHandlers: warning | No | — | — | none | — |
| 17 | grouping-adapter-union.R | `summarize_margin_union` | tryCatch: interrupt | No | — | — | none | — |
| 18 | grouping-plan.R | `validate_grouping_spec_early` | tryCatch: error | No | Yes: the caller object's `$` | `abort_invalid_grouping_spec()` | ends | — |
| 19 | grouping-plan.R | `eval_grouping_argument` | withCallingHandlers: error | No | Yes | calling handler; the original error propagates | none | — |
| 20 | grouping-plan.R | `written_grouping_columns` | tryCatch: error | No | Yes | no column remedy, inside row 19's handler while an error propagates | ends | — |
| 21 | grouping-plan.R | `grouping_spec_kind` | tryCatch: error | No | Yes: the caller object's `$` | kind unreadable: a refusal from the guards, a header without a kind from `format()`, the selection reading in row 27 | fallback | Recognise |
| 22 | grouping-plan.R | `resolve_by_selection` | tryCatch: error | No | Yes | a refusal with it as parent, or re-raised | ends | — |
| 23 | grouping-plan.R | `selection_c_args` | tryCatch: error | No | No: `substitute()` | arguments unknown | fallback | Accept |
| 24 | grouping-plan.R | `with_discarded_selections` | withCallingHandlers: warning | No | — | — | none | — |
| 25 | grouping-plan.R | `with_preflight_warning_filter` | withCallingHandlers: warning | No | — | — | none | — |
| 26 | grouping-plan.R | `check_named_grouping_args` | tryCatch: error | No | No | tag treated as carrying a value, then refused | ends | — |
| 27 | grouping-plan.R | `check_ambiguous_nested_name` | tryCatch: error | No | Yes: the caller's binding | not a specification; the column reading stands | fallback | Recognise |
| 28 | grouping-plan.R | `admitted_nested_kinds` | tryCatch: marginplyr_error | No | — | — | none | — |
| 29 | grouping-plan.R | `read_grouping_arg` | tryCatch: error | No | Yes | kept, then re-raised after the selection | ends | — |
| 30 | grouping-plan.R | `resolve_grouping_selection` | tryCatch: error | No | Yes | a refusal with it as parent, or re-raised | ends | — |
| 31 | grouping-plan.R | `resolve_grouping_selection` | withCallingHandlers: error, warning | No | Yes | calling handler; records only | none | — |
| 32 | grouping-plan.R | `holds_grouping_spec_function` | tryCatch: error | No | No: a read of a binding neither lazy nor active | not a specification | fallback | Accept |
| 33 | grouping-plan.R | `computed_selection_failure` | tryCatch: error | No | No | which part failed, inside a handler that then raises | ends | — |
| 34 | grouping-spec.R | `capture_grouping_binding` | tryCatch: error | No | No: defusal of a plain binding | binding not captured | fallback | Recognise |
| 35 | grouping-spec.R | `grouping_spec_call` | tryCatch: error | No | Yes: the caller object's `$` | no call to print or inline | fallback | Recognise |
| 36 | margin-label.R | `mutate_margin_labels` | withCallingHandlers: warning | No | — | — | none | — |
| 37 | margin-metadata.R | `align_dtplyr_union_types` | tryCatch: vctrs_error_incompatible_type | No | — | — | none | — |
| 38 | margin-operation.R | `with_margin_error_call` | tryCatch: error | No | Yes | re-raised | none | — |
| 39 | sent-queries.R | `sent_query_condition_message` | tryCatch: error | Per caller: yes under rows 41 and 53–55, no under row 43 elsewhere | Yes: the condition's `conditionMessage()` method | the stored message, recorded | fallback | Recognise |
| 40 | sent-queries.R | `sent_query_condition_message` | withCallingHandlers: warning, message, condition | As row 39 | — | errors and interrupts pass | none | — |
| 41 | sent-queries.R | `render_sent_query_sql` | withCallingHandlers: condition | Yes | Yes: dbplyr's render, a backend's methods, DuckDB's catalog read | render unavailable, row kept with no SQL | fallback | Recognise |
| 42 | sent-queries.R | `record_sent_query` | tryCatch: marginplyr_render_refusal | No | — | — | none | — |
| 43 | sent-queries.R | `with_sent_query` | withCallingHandlers: condition | Per caller: yes under rows 53–55 and the DuckDB catalog read inside row 41's render, no elsewhere | Yes | records and lets it propagate | none | none required: re-raises the caught condition unchanged, as *Recognise* would |
| 44 | share.R | `call_text_reads_back` | tryCatch: error | No | No: R's parser | text does not read back | fallback | Accept |
| 45 | share.R | `parse_call_text` | tryCatch: error | No | No: R's parser | no call | fallback | Accept |
| 46 | share.R | `deparse_round_trips` | tryCatch: error | No | No: `deparse()` | does not round-trip | fallback | Accept |
| 47 | share.R | `analyze_ordinary_summaries` | tryCatch: vctrs_error_subscript_oob | No | — | — | none | — |
| 48 | share.R | `analyze_ordinary_summaries` | tryCatch: vctrs_error_subscript_oob | No | — | — | none | — |
| 49 | share.R | `settled_selection_names` | tryCatch: error | No | No: tidyselect over names, caller code ruled out first | `failed` | fallback | Recognise |
| 50 | share.R | `settled_selection_names` | withCallingHandlers: warning | No | — | — | none | — |
| 51 | share.R | `across_template_pattern` | tryCatch: error | No | No: glue's parser | no pattern | fallback | Recognise |
| 52 | share.R | `share_dialect_can_be_asked` | tryCatch: error | No | Yes: the driver's `dbIsValid()` | `"unknown"`, refusing the share, nothing cached | ends | — (judged in the second eight-lane hunt, 2026-11-26) |
| 53 | share.R | `probe_share_dialect` | tryCatch: error | Yes | Yes: RPostgres on the caller's connection | isolation failed, `"unknown"`, refusing the share | ends | Recognise |
| 54 | share.R | `probe_share_dialect_answer` | tryCatch: error | Yes | Yes | question unanswerable | cached verdict | #1872 |
| 55 | share.R | `probe_share_dialect_answer` | tryCatch: error | Yes | Yes | dialect refused | cached verdict | #1872 |
| 56 | share.R | `probe_share_dialect_holds` | tryCatch: error | Yes | Yes: the driver-mapped value's `==` method | control unanswered, `"unknown"`, refusing the share | ends | Recognise |
| 57 | share.R | `resolve_share_selection` | tryCatch: error | No | Yes | a refusal with it as parent | ends | — |
| 58 | share.R | `scope_definition_value` | tryCatch: error | No | No: list assignment | definition unknown | fallback | Accept |
| 59 | share.R | `scope_list_member_index` | tryCatch: error | No | No: base indexing | no member | fallback | Accept |
| 60 | share.R | `template_component_symbols` | tryCatch: error | No | No: an export read of a package marginplyr names, which can load its namespace and run its `.onLoad` | no evaluator | fallback | Recognise |
| 61 | share.R | `template_components` | tryCatch: error | No | No: glue's parser | template unparsed | fallback | Recognise |
| 62 | share.R | `template_components` | tryCatch: error | No | No: R's parser | component unparsed | fallback | Accept |
| 63 | sqlite-typed-order.R | `collect.marginplyr_sqlite_typed_result` | withCallingHandlers: error | No | Yes | dbplyr's wrapper with it as parent | ends | — |
| 64 | sqlite-typed-order.R | `sqlite_compute_name_resolves` | tryCatch: error | Yes | Yes: RSQLite on the caller's connection | resolving, where conservative | wrong answer | Recognise |
| 65 | sqlite-typed-order.R | `sqlite_virtual_sources_clear` | tryCatch: error | Yes | Yes: RSQLite on the caller's connection | virtual reads not cleared, an overwrite refusal | ends | Recognise |
| 66 | sqlite-typed-order.R | `sqlite_publish_destination` | tryCatch: finally only | Yes | — | — | none | — |
| 67 | sqlite-typed-order.R | `sqlite_publish_destination` | tryCatch: error | No | Yes | a refusal with it as parent | ends | — |
| 68 | sqlite-typed-order.R | `sqlite_with_compute_savepoint` | tryCatch: error, interrupt | Yes, except the caller's code under `allowInterrupts()` | Yes | kept, rolled back, re-raised unchanged | none | none required: re-raises the caught condition unchanged, as *Recognise* would |
| 69 | sqlite-typed-order.R | `sqlite_with_compute_savepoint` | tryCatch: error | Yes | Yes: RSQLite on the caller's connection | cleanup failure, raised in its own error's `cleanup` field | ends | Accept |
| 70 | summarize_with_margins.R | `stage_margin_summaries` | tryCatch: error | No | Yes | re-raised | none | — |
| 71 | summary-selections.R | `local_assigned_summary_value` | tryCatch: vctrs_error_incompatible_type | No | — | — | none | — |
| 72 | summary-selections.R | `local_checked_glue_name` | tryCatch: error | No | Yes: the caller's template | a refusal with it as parent | ends | — |
| 73 | summary-selections.R | `plan_summary_expressions` | withCallingHandlers: warning | No | — | — | none | — |
| 74 | summary-selections.R | `plan_first_local_across` | withCallingHandlers: warning | No | — | — | none | — |
| 75 | summary-selections.R | `plan_first_local_across` | withCallingHandlers: warning | No | — | — | none | — |
| 76 | summary-selections.R | `plan_first_local_across` | tryCatch: error | No | Yes | kept, re-raised after the probe summary | ends | — |
| 77 | summary-selections.R | `plan_first_local_across` | withCallingHandlers: warning | No | — | — | none | — |
| 78 | summary-selections.R | `is_context_name_template` | tryCatch: error | No | No: glue's and rlang's parsers | not a context template | fallback | Recognise |
| 79 | summary-selections.R | `predict_local_across_names` | tryCatch: vctrs_error_subscript_oob | No | — | — | none | — |
| 80 | summary-selections.R | `resolve_summary_selections` | tryCatch: error | No | Yes | a refusal with it as parent, or re-raised | ends | — |
| 81 | summary-selections.R | `with_deferred_selection` | tryCatch: error | No | Yes | wrapped with it as parent | ends | — |
| 82 | summary-selections.R | `resolve_share_source_selection` | tryCatch: error | No | Yes | a refusal, or re-raised | ends | — |
| 83 | summary-selections.R | `known_across_function_names` | tryCatch: error | No | No: an export read of a loaded namespace | no binding | fallback | Accept |
| 84 | summary-selections.R | `binds_to_helper_formals` | tryCatch: error | No | No: `match.call()` | does not bind | fallback | Accept |
| 85 | utils.R | `expression_label` | tryCatch: error | Per caller: yes under `dplyr_auto_name()`, no under `summary_argument_labels()` | Yes: rlang's `as_label()` does not evaluate the expression, but labels an object injected as the whole expression with `pillar::type_sum()`, whose method can be the caller's (measured with rlang 1.3.0) | label of the cut copy | fallback | Recognise |
| 86 | utils.R | `parsed_language_values` | tryCatch: error | No | No: R's parser | value unknown | fallback | Accept |
| 87 | utils.R | `static_matched_arguments` | tryCatch: error | No | No: `match.call()` | no match | fallback | Accept |

Row 69 is not a *fallback*: the limit ends the call as the cleanup failure.
It is suspended and exposed, so the disposition is given, and *Accept* was
taken over *Recognise* because re-signalling would drop the trigger error and
the failed rollback that the raised error reports.

## Interrupt inside the suspension

| # | What the guarded call can receive inside the suspension | Cached before delivery |
| --- | --- | --- |
| 4 | The catalog read `validate_duckdb_csv_metadata()` can make runs duckdb, as under rows 39 and 41; the handler catches only `marginplyr_error`, so duckdb's "Query execution was interrupted" error passes it. Read from the code, not run. | No verdict. |
| 6 | Interrupts are the handler's subject. | Nothing. |
| 39, 40, 41 | Under DuckDB, the catalog read inside the render runs duckdb, whose own SIGINT handler turns an interrupt into the error "Query execution was interrupted" and leaves it pending (#1873's brief amendment). From the code, row 41 would record that error `"handled"`; this was not run. | No verdict; the row's record. |
| 43 | Under each suspended caller, what that caller's row records: duckdb under row 41's render, RPostgres under row 53, #1872's question under rows 54 and 55. Read from the code, not run. | Nothing but the row's record of the query. |
| 53, 56 | RPostgres's `dbExecute()`, and the value's `==` method, which is the caller's. RPostgres's R functions were searched for `Sys.sleep()` and none called it; its compiled library references `signal` and `sigaction`, and which signals it handles was not examined. | No verdict: it is written after `probe()` returns. |
| 54, 55 | #1872's subject. | — |
| 11 | A namespace read; no driver and no sleep. | Nothing. |
| 12 | duckdb, on its private connection: its own SIGINT handler turns an interrupt into the error "Query execution was interrupted" and leaves it pending. That error is not a limit, so the handler reads it as no stored macros matched, and the pending interrupt is delivered when the suspension ends. Read from the code, not run. | Only the operation's catalog snapshot, which `read_catalog()` keeps for that operation alone. |
| 64, 65, 66, 68, 69 | RSQLite. Its R functions were searched for `Sys.sleep()` and none called it; its compiled library references neither `signal` nor `sigaction`, and #1872's note found no reference to `R_ProcessEvents`. | Nothing. |
| 85 | `rlang::as_label()`, and through it a caller's `type_sum()` method, which can run anything; that the method runs was measured, a delivery inside it was not. | Nothing. |

## Reproductions re-run at c39e42a5

Each run set `setTimeLimit(elapsed = 0.3, transient = TRUE)`, called the site
with a one-second loop inside its guarded call, and then spun for a further
second, with the JIT off.

| Run | At c39e42a5 | After this branch's change |
| --- | --- | --- |
| Control, no handler | the limit | the limit |
| `expression_label()`, `as_label()` slow on its first call | completed, returning `"x"` | the limit |
| `share_dialect_can_be_asked()`, an S4 `dbIsValid()` method that is slow | completed, returning `FALSE` | completed, returning `FALSE` |
| `duckdb_stored_macros()`, `DBI::dbExecute()` mocked slow | completed, returning `NULL` | the limit |

## Not run

- Windows, and a limit raised inside a suspension by a real driver: the
  suspended rows' tests inject `stop()` with R's message, as #1872's do.
- Row 85 under R 4.1, where the stack error has no class.
