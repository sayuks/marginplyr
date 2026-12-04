# Seventh workflow hunt: DuckDB's own types, the label check, PostgreSQL row types, sf geometries, what Arrow re-evaluates, derived dtplyr steps, SQLite sources and the share's division

Investigated: 2026-12-04
Repository snapshot: `155c465b8ce2c73337fb4e3e504064b106968e46`

The hunt followed `design/agents/bug-hunt.md` at freshly fetched main. No
package implementation, package test, dependency, public specification or
generated documentation was changed, and no repair was implemented. The
snapshot was built outside the checkout and installed into a private library,
and every investigator observed that installed build.

The request named no focus and no size, so the coordinator took the shape of
the two hunts before it: eight first-round lanes and at most four in the
second round. The starting points were chosen from what
`sixth-workflow-hunt-2026-12-02.md`, `fifth-workflow-hunt-2026-12-01.md` and
`fourth-workflow-hunt-2026-11-29.md` listed as not covered, and from the code
the repairs of #1887 to #1906 had changed since the previous snapshot. Every
issue an earlier hunt filed was closed on this date. Eight fresh-context
investigators worked read-only and reported before any candidate was shared:

| Lane | Starting point | Oracle | Model and effort | Candidates |
| --- | --- | --- | --- | --- |
| ducktypes | DuckDB tables with types R frames do not produce (`ENUM`, `STRUCT`, `MAP`, `LIST`, `HUGEINT`, `DECIMAL`, `INTERVAL`, `UUID`, `BLOB`, `BIT` and others) in every role | Native dbplyr per grain on the same connection; a hand division for a share | claude-sonnet-5-5, high | 2 |
| labelcheck | The collision-check sentences of `?margin_verbs`, per dimension class on DuckDB and SQLite | The contract sentence for the refusal; a native count on the same connection for whether a collision exists | claude-opus-5-5, high | 1 |
| pgtypes2 | PostgreSQL 17 composite, range, domain, enum and array types, client encodings other than `LATIN1`, and #1887 and #1897 as differentials | Native dbplyr per grain on the same connection and session | claude-opus-5-5, high | 2 |
| sfshapes | sf after #1891, #1892 and #1905: polygons, two geometry columns, both backings, all five verbs | sf's own dplyr methods per grain, combined with `bind_rows()` | claude-opus-5-5, high | 4 |
| arrowdots | `run_summary()` after #1904: what Arrow recovers and re-evaluates outside the package's frame | The native arrow verb per grain; `collect()` first, then plain dplyr; ADR 0025 for a refusal | claude-opus-5-5, high | 5 |
| dtderived | ADR 0042 against #1890, #1906, #1895 and #1896 on derived `lazy_dt()` steps | `collect()` of the step, then plain dplyr per grain | claude-opus-5-5, high | 1 |
| sqlitesrc | `R/sqlite-typed-order.R` and `R/sqlite-boolean-names.R` after #1893, over read-only, locked, virtual and attached sources | Native dbplyr `compute()` and `collect()` of the same composition | claude-sonnet-5-5, high | 1 |
| shareratio | The share's division after #1887 and #1889, over `NaN`, infinite, overflowing and non-numeric sources | A hand division per row from per-grain native summaries on the same backend | claude-sonnet-5-5, high | 0 |

The coordinator (claude-fable-5-2) replayed all sixteen first-round candidates
in a fresh R process; each reproduced. Two arrowdots candidates were sent as
one cause group, which left fifteen. Each group went to one fresh-context
refuter on a model other than its finder's (claude-fable-5-2 for a candidate
at P3 found on claude-opus-5-5, claude-sonnet-5-5 for one at P4 found there,
claude-opus-5-5 for one found on claude-sonnet-5-5), which argued that the
candidate was not a defect and judged the hits `tools/hunt/known-issues.R`
had attached.

The coordinator then replayed in memory the remedy each decision adopted, and
three of those replays changed what was filed:

- The refuter of the grouped arrowdots pair proposed ordering a `.data`
  output last at both sites. The coordinator replayed instead the remedy the
  labelcheck refuter had proposed for dbplyr, internal names for the check's
  count outputs, on an Arrow Table: it repaired the Arrow check too. That
  candidate was moved to #1915.
- The two sf refuters each patched one site and left something behind. The
  coordinator ran both patches together over both refuters' shape sets: the 9
  failing share shapes and the 6 failing key shapes returned, and the 23
  working share shapes were `identical()` to the installed build. The two
  candidates became one issue with one rule.
- No refuter had replayed the share path of #1920 or a narrowed predicate for
  #1927; each issue says so.

No lane used `setTimeLimit()` or an interrupt: #1871, #1872 and #1873 had
audited that family on 2026-12-01.

R 4.6.2 on macOS aarch64; dplyr 1.2.1, dbplyr 2.6.0, tidyr 1.3.2, duckdb
2.0.1 (2.0.0 and 1.5.6 from the package cache directory), dtplyr 1.3.3,
data.table 1.18.6.1, arrow 26.0.1.1, RSQLite 3.54.1, RPostgres 1.4.10 against
PostgreSQL 17.11, duckplyr 1.2.2, sf 1.1.3, haven 2.5.5, hms 1.1.4, bit64
4.8.6, tidyselect 1.2.1, rlang 1.3.0, vctrs 0.7.3.

## Sweeps before the search

Each family with a mechanical oracle was swept at the snapshot and none
missed:

| Family | Run on | Result |
| --- | --- | --- |
| Names DuckDB binds with no call head (`tests/testthat/test-duckdb-implicit-reach.R`) | duckdb 2.0.1, 2.0.0 and 1.5.6 | Passed on all three |
| dplyr verbs that own a data mask (`tests/testthat/test-nested-data-masks.R`) | dplyr 1.2.1 | Passed |
| Reads of an earlier share by a name not written (`tools/hunt/share-reader-sweep.R`) | 17 packages, 21 argument shapes | 466 reading calls: 71 refused, 319 ended in an error, 76 returned a value that did not follow the input column, none followed it |
| Depth of what a caller supplies (`tools/hunt/depth-sweep.R`) | The installed build | No depth plain dplyr took and the Margin verb did not |
| Column classes under the nesting verbs on a dtplyr step (`tools/hunt/dtplyr-nest-sweep.R`) | The installed build | No probe the oracle took and the Margin verb did not |
| Column classes on a duckplyr frame (`tools/hunt/duckplyr-class-sweep.R`) | The installed build | No probe that differed from the plain frame's |

The first round then returned three candidates in which a dimension's name
alone decided the outcome (`sum`, `as.character` and `==` under the label
check on dbplyr; `.data` under the label check and in the label fill on
Arrow). A name is not data, so the family has a mechanical oracle, the same
call on the same backend with the dimension named `d`, and it got a sweep of
its own, `tools/hunt/dimension-name-sweep.R`, and no second-round lane. Run
against the snapshot's build over 40 names, two positions, seven calls and
five backends it ran 2,660 probes; in 20 name, position and backend
combinations the backend itself did not group by the name. Nineteen probes
missed: twelve on SQLite and DuckDB and two on Arrow are #1915, and five on
Arrow are #1916 (two bare errors, and three refusals of a call that issue
decides is supported).

## Confirmed findings

Each script under `investigation/2026-12-04-seventh-workflow/` is run from
the repository root, prints the observed behaviour and exits zero. A script
that needs an optional package says so and runs nothing where it is absent;
the two `postgres-*` scripts run nothing, and
`sql-key-read-outside-aggregate-adapters.R` runs its DuckDB arm only, unless
`PGHOST` names a PostgreSQL server.

| Boundary | Established effect | Script | Issue |
| --- | --- | --- | --- |
| `.check_margin_label = TRUE` on a lazy input whose earlier checked dimension is named `sum`, `as.character` or `==` (SQLite, DuckDB) or `.data` (Arrow Table, Dataset) | The check's one `summarize()` named each count after its column, so a later count's call head or pronoun resolved to an earlier output: dbplyr's "you cannot use a variable created in the same `summarise()`", Arrow's "No match for FieldRef.Nested(.data, b)". No value collided, and a real collision in the later dimension was not reported. | `label-check-function-named-dimension.R`, `arrow-label-check-data-dimension.R` | [#1915](https://github.com/sayuks/marginplyr/issues/1915) |
| Any Arrow input with a dimension named `.data` ahead of another, where a grouping set omits both | The package's label fill assigned the `.data` output first and Arrow's `mutate()` failed with "cannot add bindings to a locked environment": `rollup(.data, b)` and `cube(.data, b)` under a typed-missing label, `grouping_sets(c(), .data, b)` under any label. With `b` first the lazy result equalled the local one. | `arrow-data-dimension-label-fill.R` | [#1916](https://github.com/sayuks/marginplyr/issues/1916) |
| An Arrow Table or RecordBatch whose generated label mutation Arrow absorbs while its warning is not signalled or not recognised | `mutate_margin_labels()` handed Arrow `dplyr::mutate(.data, !!!expressions)`; Arrow re-evaluated the recovered call in its own frame and failed with "object 'expressions' not found", or spliced a caller object of that name. #1904 had repaired the same shape in `run_summary()` only. | `arrow-label-mutation-missed-warning.R` | [#1917](https://github.com/sayuks/marginplyr/issues/1917) |
| A caller warning raised more than once within one grouping-set branch on an Arrow Table | The Repeated-condition line counted occurrences: "3 further grouping sets" for `rollup(k)`, which has two, and 7 for `cube(k, h)`. The local frame reported 1 and 3. | `arrow-repeated-condition-count.R` | [#1919](https://github.com/sayuks/marginplyr/issues/1919) |
| A `lazy_dt()` step and a summary that is exactly `grouping_bit()` or `grouping_id()` | The helper was written into each keyed branch's `j` as a constant, which turned off GForce for the call's other summaries: `median()` of an integer column over groups of odd and even size failed with data.table's "Column types must be consistent for each group", and the label native dtplyr keeps on `sum`, `min`, `max`, `median` and `prod` was dropped. Without the helper, with `.id`, and on a local frame the call returned. | `dtplyr-helper-constant-gforce.R` | [#1920](https://github.com/sayuks/marginplyr/issues/1920) |
| PostgreSQL's native `GROUPING SETS` path, a sorted summary, a dimension of a row type under a text label | dbplyr folded the package's `arrange()` into the `SELECT` that relabels the dimension under its own name, and a name inside an `ORDER BY` expression resolved to the `FROM` column, where a composite with all fields `NULL` is `IS NULL`. Its rows, displayed as `(,)`, sorted after the named values; `.duplicates = "keep"` put them first. | `postgres-row-type-missingness-order.R` | [#1923](https://github.com/sayuks/marginplyr/issues/1923) |
| SQLite, `summarise_with_margins()` over a set-operation or collapsed input with an unreferenced column named `TRUE` or `FALSE` | Failed at `collect()` and `compute()` with "no such column: TRUE": the package's projection `TRUE AS ..marginplyr_boolean_1` read the unbound subquery, where SQLite had renamed the column. `expand_with_margins()` and the native per-grain composition returned. | `sqlite-set-operation-boolean-column.R` | [#1927](https://github.com/sayuks/marginplyr/issues/1927) |

All seven carry `bug` and `ready-for-agent`.

## Filed with a decision

Six first-round findings were questions of specification as much as defects,
and each issue body carries the decision and its cost.

| Finding | Decision | What it costs | Script | Issue |
| --- | --- | --- | --- | --- |
| With `options(rlib_warning_verbosity = "quiet")`, rlang signalled nothing, the handler that refuses an absorbed Arrow summary never ran, Arrow collected every column, and the later guard blamed every summary of the call | ADR 0025's "before any row is read" holds under the option: scope the option while the package evaluates an Arrow branch, and muffle what the caller had quieted | Handler logic that depends on how rlang reads its option | `arrow-quiet-verbosity-read.R` | [#1918](https://github.com/sayuks/marginplyr/issues/1918) |
| On an sf result with two geometry columns, the package's key `rename()` failed in `rename.sf()` (two geometry fixed keys) and its alias subset failed in `[.sf` (a share beside a second geometry summary); native per-set summaries and `bind_rows()` returned | One issue for two candidates, as the rule for the family in ADR 0044: a step that only renames or subsets columns for bookkeeping runs on the column frame, and the sf result is rebuilt once | The attribute-geometry relation after `reorder_margin_columns()` stays what sf's `relocate()` gives; an sf-conditional branch | `sf-two-geometry-keys-rename.R`, `sf-share-second-geometry.R` | [#1924](https://github.com/sayuks/marginplyr/issues/1924) |
| Every Margin verb on a DuckDB input failed with "Unknown type for column" when the input held a `BIT`, `UNION` or `BIGNUM` column the call never named | Documentation: ADR 0002 keeps the zero-row read whole, since `where()` and `everything()` need every type | The caller writes `select()` first | `duckdb-unreadable-column-proxy.R` | [#1921](https://github.com/sayuks/marginplyr/issues/1921) |
| Under a character label and `.sort`, detail rows a database grouped as one value and displayed as different text (`numeric` 10 and 10.0, `interval '1 day'` and `'24 hours'`, 0 and -0; PostgreSQL, DuckDB, SQLite) stood apart from their subtotal | Documentation: ADR 0018's key is the result's own column; a group-identity term costs the native plan, the pre-label value is what that ADR withdrew, one representative text changes displayed values | The adjacency sentence gains a condition | `postgres-equal-values-different-text-order.R` | [#1922](https://github.com/sayuks/marginplyr/issues/1922) |
| A combined sf summary returned an explicit geometry summary behind later summaries, against "the summaries in the order written"; a call with a share kept the written order | Documentation: ADR 0044's reference is the native combination, and sf's `vec_rbind()` moves the column as `bind_rows()` does | The two paths differ and neither position is promised | `sf-geometry-summary-position.R` | [#1925](https://github.com/sayuks/marginplyr/issues/1925) |

#1918 and #1924 carry `bug` and `ready-for-agent`; #1921, #1922 and #1925
carry `documentation` and `ready-for-agent`.

Decided and closed as not planned:

| Finding | Decision | Script | Issue |
| --- | --- | --- | --- |
| A single-set `expand_with_margins()` on an ungrouped sf input returned `agr` NA where a native `mutate()` keeps it; the package's `ungroup()` reset it, as sf's method does on an ungrouped sf | The attribute-geometry relation is not carried through a Margin verb: a multi-set expansion returns NA as native `union_all()` does, skipping `ungroup()` touches every backend, and restoring `agr` is the logic ADR 0016 excludes | `sf-single-set-expansion-agr.R` | [#1926](https://github.com/sayuks/marginplyr/issues/1926) |

## Rejected candidates

- On DuckDB, `SET default_order = 'desc'` reversed a Margin order, put `NA`
  first and made `.sort = "first"` equal `"last"`
  (`duckdb-default-order-margin-order.R`). ADR 0018 says `.sort` "writes the
  `arrange()` a caller cannot write, and inherits its contract unchanged",
  and the caller's own `arrange()` of the documented key returned the same
  rows under the setting.

## Second round

Four investigators searched next to the confirmed findings, each given the
first round's issues as known:

| Lane | Starting point | Model and effort | Candidates |
| --- | --- | --- | --- |
| r2silenced | Every refusal, count or restatement that depends on a condition being signalled, under settings that silence or promote it (next to #1918) | claude-opus-5-5, high | 1 |
| r2dtj | What the package writes into a dtplyr branch's `j` beside the caller's summaries (next to #1920) | claude-sonnet-5-5, high | 1 |
| r2adapters | The native and the portable SQL adapter on one call, term by term (next to #1923) | claude-opus-5-5, high | 1 |
| r2sqlitenames | SQLite column names the engine rebinds, in every input the package wraps (next to #1927) | claude-sonnet-5-5, high | 0 |

All three candidates reproduced in the coordinator's replay and went to three
refuters (claude-fable-5-2 for r2silenced and r2adapters, claude-opus-5-5 for
r2dtj).

| Finding | Decision | What it costs | Script | Issue |
| --- | --- | --- | --- | --- |
| On a `lazy_dt()` step with dplyr attached, a bare `first()` or `last()` beside a share made `native_margin_scalar_bindings()` treat `dplyr::first` as an unproven callee, so the grouped node took the checked per-group path: an integer `median()` was refused and native labels were lost | Accept a binding identical to `dplyr::first` or `dplyr::last` as proven | The native path validates `gfirst`'s value, as native dtplyr computes it | `dtplyr-share-bare-first-checked-path.R` | [#1928](https://github.com/sayuks/marginplyr/issues/1928) |
| A `.grouping` selection holding a bare name bound to a vector (`rollup(dims)`) was resolved only after typed metadata: on DuckDB a missing column, or tidyselect's deprecation promoted to an error, followed the `relation_catalog` and `selection_proxy` statements, and on a derived dtplyr step the "collect the input" refusal replaced it. `all_of(dims)`, `.env$dims` and `!!dims` were settled first. | Admit the value in the discarded leading pass only | A valid bare vector and `.by = dims` still resolve against types; making the specification name-only would move ADR 0008's #873 pin from one pass to two | `external-vector-selection-after-metadata.R` | [#1929](https://github.com/sayuks/marginplyr/issues/1929) |
| On DuckDB and PostgreSQL a summary reading a grouping key outside an aggregate (`x = paste0(k, "!")` with `.by = k`) was computed by the native adapter and failed in the portable one with "must appear in the GROUP BY clause"; the candidate's own call, a dimension its set omits, returned `NA` on margin rows natively | The native adapter is the reference: the portable adapter resolves the read to the grouped column, and to a typed `NULL` where the set omits the dimension | A local frame refuses the omitted-dimension call where SQL returns `NA`; no remedy was replayed inside the package | `sql-key-read-outside-aggregate-adapters.R` | [#1930](https://github.com/sayuks/marginplyr/issues/1930) |

All three carry `bug` and `ready-for-agent`. The omitted-dimension shape of
#1930 had been recorded on 2026-11-12 as left for a decision.

## Reported and not counted

- The ducktypes investigator saw `SET preserve_identifier_case = false`
  lowercase a labelled dimension's name on DuckDB where the `NULL`-label call
  kept it. It was not made a candidate, was not replayed, and no refuter saw
  it.
- The r2silenced investigator read, and did not execute, that a warning
  promoted to an error while an active binding or promise is read in the
  grouping plan's `eval_tidy()` fallback would be taken as "not a
  specification" and skip ADR 0026's ambiguity refusal.
- On the PostgreSQL server used, RPostgres collected `money` values as 0 and
  returned enum and composite columns of a non-public schema with class
  `pq_NA`, natively as well.
- The r2adapters investigator's first two scripts left four `hunt_r2adapters`
  schemas behind, because a top-level `on.exit()` does not fire under
  `Rscript`; it dropped them, and the coordinator found no `hunt_` schema at
  the end.

## Covered without a finding

Counts are the investigators' reports.

- DuckDB types: about 1,500 comparisons over about 30 types in three label
  kinds, both verbs, `.duplicates` and `.sort`, on duckdb 2.0.1, with most
  probes diffed identical on 2.0.0 and 1.5.6. `STRUCT` under a label is
  refused, as `test-duckdb-structured-missing.R` pins.
- The label check: about 410 check-against-native cells over 9 R classes and
  6 DuckDB types on 6 backend configurations, about 60 shape probes, and
  statement counts on SQLite and DuckDB. The check and the result use the
  same `as.character()` translation, so they agreed in every cell.
- PostgreSQL: about 320 dimension checks over 16 custom and special types, 32
  Margin-order checks, 56 share runs with custom-type dimensions, 60 summary
  sources of custom types, 26 share source types, and four client encodings.
  #1887 and #1897 held.
- sf: about 60 summary calls over 9 geometry shapes and both backings, about
  20 expansions, 14 nesting calls, and about 30 column-order and
  active-geometry comparisons. #1891, #1892 and #1905 held.
- Arrow: about 25 summary names through both branches of `run_summary()`, 6
  input shapes by 9 expression families, 120 label-transformation cases, 88
  label-check cases and 312 `.sort` cases for laziness and reads. #1904 held.
- Derived dtplyr steps: about 2,950 label checks over four verbs and more than
  ten plan shapes, about 430 join-label checks, and 39 proxy cells. #1890,
  #1906, #1895 and #1896 held. `dtplyr_metadata_safe_step()` refuses most
  derivations at construction, so the reachable space is arithmetic, copies,
  renames, filters, joins and set operations.
- SQLite sources: about 3,500 comparisons over 19 input kinds and 11
  destination kinds, read-only and locked databases and virtual tables
  included. #1893 held.
- The share's division: about 270 DuckDB type cells over three versions,
  about 40 SQLite storage cells, about 112 local, data.table and dtplyr value
  cells, and about 460 random plans on five backends. Every value equalled
  the hand division. #1887 and #1889 held.
- Second round: about 1,050 call and setting cells over 21 public calls, five
  backends and ten silencing settings, in which a setting changed only what
  was displayed; about 400 per-grain value, type and attribute comparisons on
  dtplyr and 88 class-by-function cells; about 2,500 native-against-portable
  cells on PostgreSQL and two DuckDB versions with the documented key
  evaluated in R over 576 PostgreSQL cells; about 16,000 SQLite arms over six
  rebound names, five roles and 33 input kinds, where the only failures were
  #1927's shape and ones native dbplyr shared.

## Not covered

No MySQL, MariaDB, SQL Server, Oracle, Snowflake or Redshift server was run,
and no odbc or pool connection. Declared minimum dependency versions and
Arrow older than 26.0.1.1 were not run. No lane used a time limit or an
interrupt. No server or database whose encoding is not UTF8 was run, and no
PostgreSQL collation other than the cluster's `en_US.UTF-8`.

The ducktypes lane could not make `BIT`, `UNION`, `BIGNUM` or a fixed array a
dimension, since native `tbl()` fails on them, and did not run Parquet-backed
types or attached databases. The labelcheck lane did not run `STRUCT`, `MAP`
or `LIST` dimensions under the check or a non-UTF-8 session. The pgtypes2
lane did not run a custom base type, or types with hash equality and no
btree operator class. The sfshapes lane did not run a Parent share with a
geometry dimension, or sf versions other than 1.1.3. The arrowdots lane did
not run the RecordBatch and query forms of its candidates, the factor
encoding arm of the label mutation under absorption, or order correctness of
`.sort` on Arrow. The dtderived lane checked overwritten labels in the
dimension role only. The sqlitesrc lane did not run WAL mode with a
concurrent reader, or shares over a set-operated input with a Boolean-word
column. The shareratio lane did not run PostgreSQL, grouped or rowwise
inputs as a share source, or more than a few dozen shares in one call.

In the second round, r2silenced did not run duckplyr frames or PostgreSQL;
r2dtj did not compare row order under `.sort`, shares crossed with
`.duplicates`, or callees other than `first` and `last` that an attached
package can mask; r2adapters did not run duckdb 2.0.0, or its candidate on
1.5.6; r2sqlitenames did not run `NA`-bearing dimensions or zero-row inputs
under the special names.

The coordinator's replays did not cover the share path of #1920, a narrowed
predicate for #1927, or any remedy for #1930 inside the package.

Thirty agents ran against a plan of about 23: 8 finders and 15 refuters in
the first round, 4 finders and 3 refuters in the second, with no retry and no
duplicate lookup; the plan had estimated ten first-round cause groups.
