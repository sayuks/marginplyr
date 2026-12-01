# Fifth workflow hunt: duckplyr frames, column classes, a held lazy result, the nesting verbs, file-backed inputs, what a call leaves behind, two more engines and upstream pipelines

Investigated: 2026-12-01
Repository snapshot: `5df8ac66194af4274c83b4f4a96e9d769bd792d1`

The hunt followed `design/agents/bug-hunt.md` at freshly fetched main. No
package implementation, package test, dependency, public specification or
generated documentation was changed, and no repair was implemented. The
snapshot was built outside the checkout and installed into a private library,
and every investigator observed that installed build.

The starting points were chosen from what
`fourth-workflow-hunt-2026-11-29.md`, `family-sweeps-2026-11-28.md`,
`third-eight-lane-workflow-hunt-2026-11-27.md` and
`second-eight-lane-workflow-hunt-2026-11-26.md` had not used. Eight
fresh-context investigators worked read-only and reported before any candidate
was shared:

| Lane | Starting point | Oracle | Model and effort | Candidates |
| --- | --- | --- | --- | --- |
| duckplyr | `R/duckplyr-input.R`, added by #1868 after the 2026-11-29 snapshot, and a duckplyr frame of each prudence under every Margin verb | Plain `dplyr::summarise()` per grain on the collected frame; duckplyr's own verb on the same frame | claude-opus-5-5, high | 1 |
| classes | Column classes (haven, bit64, hms, blob, lubridate, factors, list and record columns) as a dimension, a summary value and a carried column, against ADRs 0033, 0042, 0043 and 0044 | Plain dplyr per grain and `vctrs::vec_ptype2()`; the native backend verb for a lazy input | claude-sonnet-5-5, high | 0 |
| held | A lazy result held while its source changes: DDL, changed rows, `search_path`, a second connection, on PostgreSQL 17, SQLite and DuckDB | A native dbplyr query of the same composition built at the same moment and collected after the same change | claude-opus-5-5, high | 0 |
| nest | `nest_with_margins()` and `nest_by_with_margins()`, every argument | A row-copy oracle per grouping set through `tidyr::nest()` and `dplyr::nest_by()` | claude-opus-5-5, high | 1 |
| files | Arrow Datasets over files, DuckDB relations over Parquet and attached databases, SQLite with an attached database | The native backend verb per grain on the same input object; ADR 0020 for the statements sent | claude-sonnet-5-5, high | 3 |
| leftbehind | Everything a completed call could change other than its return value, by a snapshot before and after | `identical()` of the snapshots, and the same snapshot around the native verb | claude-opus-5-5, high | 1 |
| engines | DuckDB 1.5.6 and PostgreSQL 17 under the consumer and call-site matrices the 2026-11-29 hunt ran on DuckDB 2.0.1 and SQLite | Native dbplyr on the same connection and engine version | claude-sonnet-5-5, high | 0 |
| upstream | A lazy input that is already a pipeline: dbplyr's verbs as the upstream of each Margin verb | `collect()` of the upstream pipeline, then plain dplyr per grain | claude-sonnet-5-5, high | 1 |

Two of the seven first-round candidates, both of the files lane, named one
cause site (a summary and an expansion over an Arrow Dataset query) and were
checked together and filed as #1875, which left six cause groups. Each went to one fresh-context refuter
on a model other than its finder's (claude-fable-5-2 for a candidate found on
claude-opus-5-5 and for a claim at P2, claude-opus-5-5 for the rest, at high
effort), which argued that the candidate was not a defect and judged the hits
`tools/hunt/known-issues.R` had attached. The coordinator (claude-fable-5-2)
replayed every candidate in a fresh R process before its refuter ran, and
replayed each refuter's in-memory remedy before deciding.

The three issues open at the snapshot, #1871, #1872 and #1873 (exit actions
and handlers under an interrupt or a time limit), were named in every brief as
known, and no lane used an interrupt or `setTimeLimit()`.

R 4.6.2 on macOS aarch64; dplyr 1.2.1, dbplyr 2.6.0, duckdb 2.0.1 (2.0.0 and
1.5.6 from the package cache directory), dtplyr 1.3.3, data.table 1.18.6.1,
arrow 26.0.1.1, RSQLite 3.53.3, RPostgres 1.4.10 against PostgreSQL 17.11,
duckplyr 1.2.2, tidyselect 1.2.1, rlang 1.3.0, vctrs 0.7.3.

## Sweeps before the search

Each family with a mechanical oracle was swept at the snapshot and none
missed:

| Family | Run on | Result |
| --- | --- | --- |
| Names DuckDB binds with no call head (`tests/testthat/test-duckdb-implicit-reach.R`) | duckdb 2.0.1, 2.0.0 and 1.5.6 | Passed on all three |
| dplyr verbs that own a data mask (`tests/testthat/test-nested-data-masks.R`) | dplyr 1.2.1 | Passed |
| Reads of an earlier share by a name not written (`tools/hunt/share-reader-sweep.R`) | 17 packages, 21 argument shapes | 466 reading calls: 71 refused, 319 ended in an error, 76 returned a value that did not follow the input column, none followed it |
| Depth of what a caller supplies (`tools/hunt/depth-sweep.R`) | The installed build, six axes | No depth plain dplyr took and the Margin verb did not |

## Confirmed findings

Each script under `investigation/2026-12-01-fifth-workflow/` is run from the
repository root, prints the observed behaviour and exits zero. A script that
needs an optional package says so and runs nothing where it is absent; the two
`duckdb2-*` scripts start one child process per DuckDB version and arm, and
skip a version the package cache directory does not hold.

| Boundary | Established effect | Script | Issue |
| --- | --- | --- | --- |
| An Arrow Dataset query in which the caller gave a column the name of a partition field, with no `arrange()`, `head()` or `compute()` after it | `summarise_with_margins()` and `expand_with_margins()` returned the partition's directory values in place of the caller's column, as a dimension, a fixed key and inside a summary. The same call on an Arrow Table and the native per-set composition on the same query returned the caller's values. | `arrow-partition-overwrite-summary.R`, `arrow-partition-overwrite-expansion.R` | [#1875](https://github.com/sayuks/marginplyr/issues/1875) |
| A summary of a duckplyr frame that calls `dd$name()` on a `dd` the expression binds itself | Refused with "`dd` is not bound" and advice to call `name()` so that DuckDB evaluates it, for a `function` formal and a `dd <- ...` statement. duckplyr's own `summarise()` and the Margin verb on the plain data frame returned the result. | `duckplyr-dd-bound-in-expression.R` | [#1878](https://github.com/sayuks/marginplyr/issues/1878) |

Both carry `bug` and `ready-for-agent`.

### A projection over a partitioned scan

Arrow resolved a name to a Dataset partition's stored value when a second
projection sat over the caller's. `union_all(q, q) |> mutate(z = 1L)` on a
query `q` that overwrites a partition column returned the partition's values
with no marginplyr involved. The step that exposed it in a Margin verb was the
package's own `dplyr::collapse(.data)`, in `summarize_margin_union()` and, ahead
of `isolate_arrow_partitions()`, in `expand_margin_union()`; the caller wrote
neither, and #750 had decided that an Arrow-only reproduction of
partition-value restoration does not waive the package's result. The refuter
replayed collapsing a summary's input only when the query carries an ordering
and moving the partition barrier below the expansion's collapse: 637
comparisons against Table controls passed, where the installed build failed
180, and the summary's plan gained no node.

## Filed with a decision

Seven findings were questions of specification as much as defects, and each
issue body carries the decision and its cost.

| Finding | Decision | What it costs | Script | Issue |
| --- | --- | --- | --- | --- |
| SQLite `compute()` of a direct result into a new persistent table returned one row for a summary and none for an expansion when creating the table changed what a bare source name resolved to (the source in an attached schema, the destination of the same name in `main`) | Extend #1282's delayed publication to a new persistent destination: fill a private table in the destination's schema and rename it last | One resolution probe and a rename inside a persistent schema; ADR 0031's sentence scoping the rename to a new temp name is amended. Refusing such a destination instead refused three calls that worked, one pinned by `test-sqlite-b-direct-compute.R`. | `sqlite-compute-persistent-rebinds-source.R` | [#1876](https://github.com/sayuks/marginplyr/issues/1876) |
| On duckdb 2.0.0 and 2.0.1, the first share request of a session made inside a caller's `dbBegin()` transaction sent the share dialect question, whose binder error invalidated the transaction: the share was refused and the caller's earlier work was lost at commit. duckdb 1.5.6 was unaffected. | Ask the question on a private connection to the same driver | One connection opened and closed per unanswered question; a caller's `TEMP MACRO sum` no longer turns the answer into "converts" (#1857's shape from the other side); an ADR 0020 amendment. Bracketing with `SET` of the invalidation policy was visible on a sibling connection and aborted the transaction on 1.5.6. | `duckdb2-share-question-aborts-transaction.R` | [#1877](https://github.com/sayuks/marginplyr/issues/1877) |
| On a dtplyr step with two or more grouping sets, both nesting verbs failed with data.table's "unsupported column type" for a raw or complex payload column, and for a complex dimension under the default label | Counted, against three earlier notes that had excluded the error as a native limitation: their control was `funion()` of the rows, and the per-set `tidyr::nest()` plus `union_all()` composition ADR 0044 names succeeded. Bind the per-set rows with `rbindlist()` on the nesting path when the input holds such a column. | A second code path on that condition, without `funion()`'s class-agreement check there; it also admits a complex outer key the native composition refuses | `dtplyr-nest-raw-complex-payload.R`, `dtplyr-nest-complex-dimension.R` | [#1879](https://github.com/sayuks/marginplyr/issues/1879) |
| On a duckplyr frame, a call whose summaries were all named and share-free was computed by duckplyr's DuckDB translation, and the same summaries beside a share or an unnamed summary were computed by R, with other values and types (`any()` over `TRUE` and `NA`, `n_distinct()`, a caller-bound `dd$sum()`) | R evaluates, always: NEWS, the guide and the package's own refusal text name R | `test-duckplyr-input.R`'s pin for a caller-bound `dd` changes from DuckDB's `sum` to the caller's function; a translatable summary is no longer computed by DuckDB; a sentence in ADR 0044 | `duckplyr-share-switches-evaluator.R`, `duckplyr-unnamed-summary-switches-evaluator.R` | [#1880](https://github.com/sayuks/marginplyr/issues/1880) |
| On duckdb 2.0.0 and 2.0.1, the refusal of a dynamic `PIVOT` input was discovered by sending a statement that fails on the caller's connection, which invalidated a transaction the caller held; the refusal's own advice, `collect()`, then failed | Ask on a private, empty DuckDB database, where a dynamic `PIVOT` raises the same parser error before any catalog lookup | One statement there per typed read of SQL holding the word; the errored `selection_proxy` row leaves the record, so one test pin and #1461's fourth criterion are restated | `duckdb2-dynamic-pivot-aborts-transaction.R` | [#1881](https://github.com/sayuks/marginplyr/issues/1881) |
| SQLite `compute()` of a result with a `true` or `false` column was refused with SQLite's bare error whenever the connection held a view SQLite could not resolve, in `temp` or in the destination's schema | Create the destination with its public column names in an explicit column list, so no column is renamed | One read of the anchor's declared types, and package-written DDL where ADR 0031's #826 paragraph delegates creation to dbplyr | `sqlite-compute-boolean-column-stale-view.R` | [#1882](https://github.com/sayuks/marginplyr/issues/1882) |
| On dtplyr, `nest_by_with_margins()` failed with data.table's `by` refusal for a raw key or a list-based one (`numeric_version`), which the collected frame grouped | Counted for this verb only, whose ADR 0044 reference collects first: collect the step first when a key or dimension is raw or a list | A second code path on that condition. Always collecting first changed unsorted row order and accepted steps the metadata refusal rejects. | `dtplyr-nest-by-raw-or-list-key.R` | [#1883](https://github.com/sayuks/marginplyr/issues/1883) |

All seven carry `bug` and `ready-for-agent`.

#1877 and #1881 are one family: a statement of the package's own that is
expected to be able to fail, sent on a caller's connection, under DuckDB 2.0's
rule that any error invalidates a transaction. #774 had repaired the first on
RPostgres with a savepoint; DuckDB has none, and the 2026-10-01 note that
measured DuckDB as safe ran 1.5.5. #1881's body states the rule for both, to be
written in ADR 0020: on DuckDB such a statement is not sent on the caller's
connection.

#1880 reversed its finder's direction. Both candidates expected duckplyr's
values, from ADR 0044's reference table; the refuter set the same call on the
plain data frame beside duckplyr's own `summarise()` over 17 shapes, found that
every Margin result equalled one of the two and never a third, and read the
user-facing texts as naming R. The call that departed from them was the
all-named, share-free one.

## Rejected candidates

- On SQLite, a rollup over a lazy input holding a `random()` column returned
  subtotals that did not add up to the grand total
  (`sqlite-volatile-input-per-set-read.R`). The database guide says a summary
  reads its source once per grouping set, #919 withdrew the sentence that the
  grouping sets hold the same values, and a caller-written union re-evaluated
  the input the same way on SQLite and DuckDB.

## Second round

Four investigators searched next to the confirmed findings, each given the
issues the first round had filed:

| Lane | Next to | Model and effort | Candidates |
| --- | --- | --- | --- |
| r2dd | #1878: whether one summary of a duckplyr frame gets two values depending on something else in the call | claude-opus-5-5, high | 2 |
| r2txn | #1877 and #1876: the package's other statements inside a caller's transaction, and results written in two steps | claude-opus-5-5, high | 2 |
| r2part | #1875: Arrow's partition guarantee under the other verbs and other stacked projections | claude-sonnet-5-5, high | 0 |
| r2dtnest | #1879: dtplyr nesting against the reference that collects first | claude-sonnet-5-5, high | 2 |

All six candidates reproduced. The two of r2dd, a share and an unnamed summary
each switching the evaluator, were one question with two triggers, went to one
refuter and were filed as #1880; the complex dimension of r2dtnest had the
cause and the replayed repair of #1879 and became a comment there with one more
acceptance criterion, with no refuter of its own, since the first round's
refuter had judged that shape. That left four cause groups: two stood and two
were narrowed, and #1880 to #1883 came from this round.

With the first round's nesting candidate, the two of r2dtnest made three
findings of one family in one hunt: a column class the nesting verbs refuse on
a dtplyr step and their ADR 0044 reference takes. The reference is a
mechanical oracle over a vocabulary of classes, so
`tools/hunt/dtplyr-nest-sweep.R` was added. At the snapshot it ran 18 classes
in three roles under one grouping set and two, for both verbs, and reported 20
probes the reference took and the Margin verb did not: ten at the union
#1879 repairs, for a complex or raw column, and ten at the `by` or the label
step #1883 repairs, for a raw, list, `numeric_version` or `blob` key or
dimension of `nest_by_with_margins()`. Its oracle for `nest_with_margins()`
nests each grouping set natively and does not join the sets, so it also counts
a complex fixed key under two sets, which #1879's repair admits.

The three duckplyr candidates were two defects with two causes, a static walk
(#1878) and the choice of evaluator (#1880), and #1880's decision is the rule
that ends the second: the same call on the plain data frame is the reference.
No sweep was added for them.

The r2part lane found no second site. The nesting verbs and shares are refused
on every Arrow input before a query is built, and the names the package
generates over a Dataset already pass through private aliases, so only the two
verbs of #1875 reach the partition guarantee.

## Reported and not counted

- Every Margin call on a duckplyr frame fell back at `dplyr::ungroup()` in
  `normalize_grouping_input()`, which materialized the whole input before any
  summary; a thrifty frame whose input exceeded its limit was refused where
  duckplyr's own `summarise()` returned. #1868 records the refusal at
  `ungroup()` as decided.
- `quote(dd$f(v))` and `if (FALSE) dd$f(v) else max(v)` in a summary of a
  duckplyr frame were refused where duckplyr's `summarise()` evaluated them.
  The walk is static by decision (ADR 0019, #1652), and #1878 keeps them
  refused.
- With duckplyr loaded and a `duckplyr::as_tbl()` input, a Margin verb opened
  `duckdb::duckdb(shared_home = FALSE)` for its private macro database, after
  which the caller's own next `duckdb()` no longer printed duckdb's
  storage-location notice. No contract sentence names the notice.
- On SQLite, a persistent self-overwrite of the input with a namesake in an
  attached schema replaced the input's rows with one row, and native dbplyr
  dropped the input and read the namesake. ADR 0031's self-overwrite text
  governs it.
- On duckdb 2.0.1, `DBI::dbCommit()` returned `TRUE` on an invalidated
  transaction, and `dplyr::copy_to()` inside a caller's `dbBegin()` raised and
  invalidated it. Both are the driver's and dbplyr's.
- Native Arrow, with no Margin verb: `union_all(q, q) |> mutate(z = 1L)` over
  a query overwriting a partition column returned the partition's values. A
  `collapse()` the caller writes after such an overwrite stays wrong under
  #1875's repair, which adds a sentence to the guide.
- On a sorted PostgreSQL result, `distinct()` was refused because the `ORDER
  BY` names an internal alias outside the select list. #1816 documented the
  `count()` and `summarise()` faces of it.
- `nest_with_margins()` on a dtplyr step with a list-column dimension under
  `.margin_label = NULL` failed with dtplyr's "Invalid input"
  (`dtplyr-nest-list-dimension-null-label.R`). The r2dtnest
  refuter saw it outside its candidate and the coordinator replayed it: native
  `tidyr::nest()` and `group_by()` on the same step refused the list column
  with data.table's `by` error, so the refusal is the dependency's.
  `nest_by_with_margins()` failed the same way, and a comment on #1883 adds
  that shape to it.
- `rollup()` written bare with data.table attached resolved to
  `data.table::rollup()`, and the refusal named that correctly.

## Covered without a finding

Counts are the investigators' reports.

- duckplyr: all three functions of `R/duckplyr-input.R`, about 25 shapes of
  the `dd` walk and 15 refusal shapes on lavish, thrifty and stingy frames;
  about 20 value comparisons; the `as_tbl()` route in about 15 calls on three
  DuckDB versions.
- Classes: 37 classes in three label kinds and two positions over the four
  local verbs (about 700 cases), a per-grain oracle for four roles (about
  300), zero-row inputs on five backends (about 350), and about 900 runs on
  DuckDB 2.0.1, SQLite, Arrow and dtplyr against the native control of the same
  backend. Every difference was the control's or the backend's own.
- A held result: about 120 checks of changed rows, 48 column-order
  permutations, 96 collects after eight kinds of DDL and 48 type comparisons
  after emptying a table, on PostgreSQL, SQLite and DuckDB; 35 by-reference
  changes under dtplyr. No change produced a value that neither the old nor the
  new source state gave: a result matched the new state or failed where native
  dbplyr failed. ADR 0002's 2026-11-09 amendment puts schema changes on the
  caller.
- Nesting: about 1,300 calls over 57 special column names, 136 calls over 17
  payload classes, labels and attributes on outer and inner frames, zero-row
  and zero-column inputs, on local frames and dtplyr.
- Files: about 250 comparisons over Arrow Datasets, Tables, in-memory and
  union datasets in four formats and three partitionings; about 70 over 15
  spellings of a Parquet relation on DuckDB 2.0.1 with statement traces; a
  45-cell SQLite `compute()` matrix over attached schemas.
- What a call leaves behind: about 400 calls of six public functions over 12
  input kinds, each between two snapshots of about 15 session facets and the
  backend catalog; the 65 lines of `R/` that touch such state read in context.
  Apart from #1877, nothing differed that the native verb did not also change.
- Engines: on DuckDB 1.5.6, DuckDB 2.0.1 and PostgreSQL 17.11, 22 result
  shapes under about 40 later verbs and 35 consumers each (about 5,000
  comparisons), about 1,500 random plans per engine against a multiset oracle,
  and a call-form matrix of 16 shapes in nine forms. The two DuckDB versions
  returned the same values, classes and sorted order.
- Upstream: 49 dbplyr pipelines in five modes on three engines (about 700
  runs), 40 dtplyr pipelines, 28 Arrow pipelines, 252 type cases, raw SQL
  inputs and chained Margin verbs.
- Second round: 25 summary expressions and 26 neighbour variations on a
  duckplyr frame with fallback traces; about 107 handler lines around DBI and
  dbplyr calls, with the dynamic `PIVOT` in about 60 fresh processes on three
  DuckDB versions, nine in-transaction arms on PostgreSQL and 54 SQLite
  `compute()` arms; about 2,000 Dataset-against-Table comparisons; about 20 key
  and payload classes in three roles and 70 column names on dtplyr.

## Not covered

No MySQL, MariaDB, SQL Server, Oracle, Snowflake or Redshift server was run,
and no odbc or pool connection; a lane over dbplyr's simulated connections was
planned and dropped, since it could execute nothing. Declared minimum
dependency versions and Arrow older than 26.0.1.1 were not run.

The duckplyr lanes did not run frames with list, `integer64`, `POSIXct` or hms
columns, `read_csv_duckdb()` re-sniff counts, a stingy frame under the
second-round shapes, or duckdb 2.0.0. The classes lane did not run PostgreSQL,
the older DuckDB libraries, sf, or the label collision check per class on lazy
backends. The held lane traced statements on SQLite and DuckDB only, ran no
generic forwarding connection, and did not rewrite an Arrow Dataset's files
between build and collect. The nest lane did not measure when a derived dtplyr
step's rows are read, and ran no non-UTF-8 session. The files lane did not run
the nesting verbs over DuckDB Parquet or attached SQLite inputs,
dictionary-typed partition fields, or a Dataset opened with an explicit schema;
the r2part lane ran one file per partition directory and no differential
against #1875's repair, which the installed build did not hold. The leftbehind
lane did not run PostgreSQL or the SQLite rename path under a caller's
`legacy_alter_table = ON`, and read `rlang::last_error()` only under
`tryCatch()`. The engines lane did not run `rows_*()`, a non-UTF-8 PostgreSQL
session, or inputs above 10^5 rows. The upstream lane did not run DuckDB 1.5.6,
SQLite older than 3.35, or the nesting verbs over lazy pipelines. The r2txn
lane ran in-memory DuckDB databases only, with the default invalidation
policy, and did not run SQLite stale triggers or stale views in an attached
schema, which the refuter of #1882 then did. The r2dtnest lane judged the
overlap of its complex-dimension candidate with #1879's repair from the
refuter's replay.

Twenty-two agents ran against a plan of about 26: 8 finders and 6 refuters in
the first round, 4 finders and 4 refuters in the second, with no retry and no
duplicate lookup; the plan had estimated ten first-round cause groups.
