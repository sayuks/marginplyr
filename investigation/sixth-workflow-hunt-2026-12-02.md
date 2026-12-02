# Sixth workflow hunt: derived dtplyr steps, duckplyr column classes, the private DuckDB connection, SQLite `compute()`, Arrow files, PostgreSQL types, share plans and sf

Investigated: 2026-12-02
Repository snapshot: `b836d22763892cb03cfb4d38e2e5ba17839793ea`

The hunt followed `design/agents/bug-hunt.md` at freshly fetched main. No
package implementation, package test, dependency, public specification or
generated documentation was changed, and no repair was implemented. The
snapshot was built outside the checkout and installed into a private library,
and every investigator observed that installed build.

The starting points were chosen from what
`fifth-workflow-hunt-2026-12-01.md`, `fourth-workflow-hunt-2026-11-29.md`,
`family-sweeps-2026-11-28.md` and
`third-eight-lane-workflow-hunt-2026-11-27.md` listed as not covered, and
from the code the repairs of #1875 to #1883 had changed since the previous
snapshot. Eight fresh-context investigators worked read-only and reported
before any candidate was shared:

| Lane | Starting point | Oracle | Model and effort | Candidates |
| --- | --- | --- | --- | --- |
| dtnest | `nest_with_margins()` and `nest_by_with_margins()` over a dtplyr step that is already a pipeline, and when its rows are read | `collect()` of the step, then a row-copy oracle per grouping set; native dtplyr on the same step for timing | claude-opus-5-5, high | 1 |
| duckcols | `R/duckplyr-input.R` after #1878 and #1880, with the column classes and prudences the 2026-12-01 lanes did not run | #1880's decision: the same call on the plain data frame | claude-sonnet-5-5, high | 4 |
| duckpriv | The private DuckDB connection and database of #1877 and #1881, varied by what the caller's connection is | The two issues' acceptance text and ADR 0020; a snapshot of the caller's state around the call | claude-opus-5-5, high | 1 |
| sqlitecompute | `R/sqlite-typed-order.R` after #1876 and #1882, over a destination matrix | Native dbplyr `compute()` of the same composition; `collect()` of the lazy result | claude-sonnet-5-5, high | 1 |
| arrowfiles | #1875's repair as a differential: explicit schemas, several files per partition, single-use sources, files rewritten before `collect()` | The native arrow verb per grain on the same object; `collect()` first, then plain dplyr | claude-sonnet-5-5, high | 0 |
| pgtypes | PostgreSQL 17 starting from the server's types, a `LATIN1` client encoding, and `search_path` shadowing of names other than `sum` | Native dbplyr per grain on the same connection and session | claude-opus-5-5, high | 2 |
| shareplans | Shares under `cube()`, nested specifications, products, duplicate and empty sets, on four backends | A hand division per row from plain per-grain summaries | claude-opus-5-5, high | 1 |
| sf | sf inputs under all five verbs and shares, against ADR 0044 | sf's own dplyr methods per grain on the same object | claude-opus-5-5, high | 2 |

The coordinator (claude-fable-5-2) replayed all twelve first-round candidates
in a fresh R process; each reproduced. The four duckcols candidates were
checked as two cause groups, which left ten. Each group went to one
fresh-context refuter on a model other than its finder's (claude-fable-5-2
for a candidate found on claude-opus-5-5 or claimed at P2, claude-opus-5-5 for
the one remaining), which argued that the candidate was not a defect and
judged the hits `tools/hunt/known-issues.R` had attached. The coordinator
replayed in memory the remedy each decision adopted. For #1888 that was not a
refuter's: both refuters stripped the duckplyr classes before the frame
materialized, which turned a prudent frame's Package condition into duckdb's
raw error. The order the issue decides, materialize under the prudence
wrapper and then strip, returned the plain frame's columns for the nine
failing shapes and kept the Package condition for a stingy frame and a
`cells` limit.

No lane used `setTimeLimit()` or an interrupt: #1871, #1872 and #1873 had
audited that family on 2026-12-01.

R 4.6.2 on macOS aarch64; dplyr 1.2.1, dbplyr 2.6.0, duckdb 2.0.1 (2.0.0 and
1.5.6 from the package cache directory, with the json extension loaded by
absolute path), dtplyr 1.3.3, data.table 1.18.6.1, arrow 26.0.1.1, RSQLite
3.54.1, RPostgres 1.4.10 against PostgreSQL 17.11, duckplyr 1.2.2, sf 1.1.3,
tidyselect 1.2.1, rlang 1.3.0, vctrs 0.7.3. RSQLite had been 3.53.3 in the
2026-12-01 hunt.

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

The duckcols lane then returned four candidates with one cause and a
mechanical oracle, `identical()` to the same call on the plain data frame, so
the family got a sweep of its own, `tools/hunt/duckplyr-class-sweep.R`, and no
second-round lane. Run against the snapshot's build it reported 27 of 156
probes whose result on the duckplyr frame was not the plain frame's: the
factor, `NA`-level factor, difftime, hms and latin1 rows, as a dimension, a
fixed key, a summary value and a carried column. All 27 are #1888.

## Confirmed findings

Each script under `investigation/2026-12-02-sixth-workflow/` is run from the
repository root, prints the observed behaviour and exits zero. A script that
needs an optional package says so and runs nothing where it is absent; the
four `postgres-*` scripts run nothing unless `PGHOST` names a PostgreSQL
server, and `duckdb-total-share-refusal-after-metadata.R` starts one child
process per arm.

| Boundary | Established effect | Script | Issue |
| --- | --- | --- | --- |
| A Parent share or Total share on PostgreSQL whose source summary is `real` | The ratio was rendered `CAST("s" * 1 AS NUMERIC) / CAST(den AS NUMERIC)`; PostgreSQL promoted `real * integer` to double precision on the numerator only, so a single child's Parent share was 1.000001 and other shares were wrong by up to a few 1e-6, in both directions. Native `real / real`, the same call on double precision, integer and numeric columns, and a DuckDB `FLOAT` column were exact. | `postgres-real-share-precision.R` | [#1887](https://github.com/sayuks/marginplyr/issues/1887) |
| A share request on a DuckDB connection carrying a dbplyr dialect the driver's plain connection does not (a subclass with its own `sql_translation()`, or `dbplyr::with_dialect()`) | The share dialect question was rendered on the private connection of #1877, in that connection's dialect, and its answer recorded under the caller's dialect class. A converting dialect was recorded as refusing and its shares were calculated. RPostgres, which asks on the caller's connection, refused the same dialect. | `duckdb-share-question-private-dialect.R` | [#1889](https://github.com/sayuks/marginplyr/issues/1889) |
| SQLite `compute()` of a Margin result after a caller's join, `intersect()` or `setdiff()`, where the derived result has a column named `TRUE` or `FALSE` | Failed with a bare `stop()`, "SQLite did not report a declared type for every column.", or with "no such column: true", although `collect()` of the same object returned the rows. The zero-row anchor of the derived path did not traverse join or set-operation graphs. | `sqlite-compute-joined-boolean-column.R` | [#1893](https://github.com/sayuks/marginplyr/issues/1893) |

All three carry `bug` and `ready-for-agent`.

## Filed with a decision

Four first-round findings were questions of specification as much as defects,
and each issue body carries the decision and its cost.

| Finding | Decision | What it costs | Script | Issue |
| --- | --- | --- | --- | --- |
| On a duckplyr frame the steps the package ran after the R-evaluated summary (the label `mutate()`, `rename()`, the sort, `union_all()`) dispatched to duckplyr and came back in DuckDB's representation: an unordered factor dimension under a typed-missing label as character, a factor with an `NA` level stopping on an internal invariant, a difftime summary or dimension in seconds, an hms without its class | One issue for four candidates, as the rule that ends the family: extend ADR 0044's #1880 amendment from the summaries to every step, computing on the plain data frame after the materializing step and restoring the class once | `expand_with_margins()` no longer follows duckplyr's own `mutate()` and `union_all()`; the result no longer equals `as_duckdb_tibble()` of the plain result; the strip must follow materialization so a prudent frame keeps its Package condition | `duckplyr-factor-typed-missing-label.R`, `duckplyr-na-level-factor.R`, `duckplyr-difftime-hms-summary.R`, `duckplyr-difftime-expansion.R` | [#1888](https://github.com/sayuks/marginplyr/issues/1888) |
| On a dtplyr step, a dimension derived by binary arithmetic from a labelled column lost its variable label under a non-missing Margin label in all four verbs: the label was read from the zero-row proxy, where R drops the attributes of a binary arithmetic result | Carry the evaluated column's label through the package's display conversion when the captured schema holds none | The single cell of a keyless `nest_by_with_margins()` on such a step filtered to zero rows keeps no label, stated as a limit; evaluating the proxy over one typed-`NA` row repaired both halves and was rejected, since it runs the caller's expressions on a row the caller did not supply | `dtplyr-arithmetic-dimension-label.R` | [#1890](https://github.com/sayuks/marginplyr/issues/1890) |
| An sf summary with no geometry output ended in sf's "when using .by, also add across(geometry, st_union)" once a grouping set had two or more groups, and a zero-row sf in "replacement has 1 row, data has 0"; the caller wrote no `.by` | The sf support decision ADR 0044 leaves open: evaluate each grouping set of an sf input through `group_by()`, sf's grouped method | A caller-written `.by` on an sf input starts succeeding where native sf refuses; row order under `.sort = "none"` with an explicit geometry summary changes; a class-specific branch | `sf-summary-by-refusal.R` | [#1891](https://github.com/sayuks/marginplyr/issues/1891) |
| A summary named like a formal of sf's `summarise()` method (`do_union`, `is_coverage`, `.dots`) failed with rlang's quasiquotation error about a `!!` the package wrote | A name the caller chose is an output on every input, as #970 decided for `.data` | sf's combine-or-union switch is not reachable through the Margin verb, which differs there from native sf's literal spelling | `sf-summary-method-formal-names.R` | [#1892](https://github.com/sayuks/marginplyr/issues/1892) |

All four carry `bug` and `ready-for-agent`.

The 2026-10-29 hunt had excluded the sf `.by` refusal as upstream against a
`summarise(.by = )` control. That control is the package's own step; the
caller's composition, `group_by() |> summarise()` on the same object,
succeeded.

Decided and closed as not planned:

| Finding | Decision | Script | Issue |
| --- | --- | --- | --- |
| On DuckDB, `share_of_total()` under a `.grouping` with no Grand total set was refused only after the `relation_catalog` statement and the zero-row read, so on a dropped relation the database's error replaced the refusal | #1785's line stands: a Grouping-plan refusal on a DuckDB input follows the typed snapshot. The two refusals #1785 left on that side behave identically. | `duckdb-total-share-refusal-after-metadata.R` | [#1894](https://github.com/sayuks/marginplyr/issues/1894) |

## Rejected candidates

- On PostgreSQL, an aggregate or operator the session defines ahead of
  `pg_catalog` on `search_path` (`max(bigint)`, `=(integer, integer)`)
  changed Margin labels and share values
  (`postgres-search-path-shadowed-builtins.R`). The refuter ran dbplyr's and
  tidyr's own SQL in the same session: integer-key joins returned nothing,
  `pivot_wider()` added 100 and `distinct(.keep_all = TRUE)` returned no rows.
  The captured tokens are dbplyr's rendering of `max()`, `==` and `*`, and
  PostgreSQL documents demoting `pg_catalog` as the way to override built-in
  names. No marginplyr sentence decides the shape.

## Second round

Four investigators searched next to the confirmed findings, each given the
finding it started from as known:

| Lane | Starting point | Model and effort | Candidates |
| --- | --- | --- | --- |
| r2proxy | Every other property the zero-row dtplyr proxy supplies, for each expression the metadata gate admits (next to #1890) | claude-opus-5-5, high | 1 |
| r2formals | Every site that passes a caller-chosen name to a generic, against the formals of each dispatched method (next to #1892) | claude-sonnet-5-5, high | 2 |
| r2ratio | Arithmetic and casts the package writes into SQL, by engine type (next to #1887) | claude-sonnet-5-5, high | 2 |
| r2record | A DBI-level trace against `last_sent_queries()` after the private connection (next to #1889) | claude-opus-5-5, high | 0 |

All five candidates reproduced in the coordinator's replay and went to five
refuters (claude-fable-5-2 for r2proxy, claude-opus-5-5 for the rest).

| Finding | Decision | What it costs | Script | Issue |
| --- | --- | --- | --- | --- |
| On a `lazy_dt()` built from a grouped data frame, a `mutate()` copying a character or factor column over an existing factor passed the metadata gate; data.table's grouped `:=` appended levels the zero-row proxy could not show, so every verb built and failed at `collect()` with "The captured factor definition of `f` has changed", an appended level was admitted as a Margin label, and a level-reading `where()` selected other columns silently | Refuse a `mutate()` on a step that carries groups when it writes an existing factor or ordered column | Of 209 replayed mutate shapes, 7 that returned correct results are refused | `dtplyr-grouped-root-factor-overwrite.R` | [#1895](https://github.com/sayuks/marginplyr/issues/1895) |
| On dtplyr, a summary named `.N` was refused whenever the plan held the Grand total set, naming `..marginplyr_placeholder_1`: the `n()` placeholder #1794 added is translated to `.N` | Write the placeholder as the constant `1L` on dtplyr | Nothing replayed changed | `dtplyr-summary-named-dot-n.R` | [#1896](https://github.com/sayuks/marginplyr/issues/1896) |
| On SQLite and dtplyr, a share `across()` whose `.names` generated `.by` or `.groups` failed with a bare formal-matching error | Folded into #1892 as a comment with added acceptance criteria: its rule covers every input but Arrow | As #1892 | `share-across-names-method-formals.R` | [#1892](https://github.com/sayuks/marginplyr/issues/1892) |
| On PostgreSQL's native grouping sets, `grouping_id()` of two or more columns was written with a `2.0` weight and was numeric, so a caller's `bitwAnd()` on it was refused by the database | Documentation: ADR 0033 lets a remote helper be double, #1569 kept the type, and an integer weight silently changes `grouping_id(a, b) / 2L` from 1.5 to 1 | The bit operator keeps failing loudly until the caller writes `as.integer()` | `postgres-grouping-id-numeric-mask.R` | [#1897](https://github.com/sayuks/marginplyr/issues/1897) |
| On PostgreSQL, a share over a double precision summary was divided as `NUMERIC`, dbplyr's rendering of `as.double()`, and differed from the double quotient by up to about 6e-15 relative | Not planned: a `double precision` cast would repair this and #1887 together but needs SQL written per dialect and changes the stored column type, for the fifteenth digit | A PostgreSQL share is exact to 15 significant digits | `postgres-double-share-numeric-cast.R` | [#1898](https://github.com/sayuks/marginplyr/issues/1898) |

#1895 and #1896 carry `bug` and `ready-for-agent`; #1897 carries
`documentation` and `ready-for-agent`; #1898 is closed as not planned.

The r2record lane answered the count a first-round refuter had left open,
five DBI dispatches against four recorded purposes for an accepted DuckDB
share call: the fifth was duckdb's own `dbConnect()`, which sends `SELECT
keyword_name FROM duckdb_keywords()` when the private connection opens.

## Covered without a finding

Counts are the investigators' reports.

- dtplyr nesting: about 330 value comparisons against a row-copy oracle over
  about 30 derived step shapes, 96 attribute comparisons, about 45
  by-reference and timing checks (a `:=` on the source between build and
  `collect()` was reflected as native `tidyr::nest()` reflects it, and the
  caller's table, key and indices were unchanged), and 80 sort, position and
  duplicate comparisons.
- duckplyr: about 60 probes of every Margin verb against the plain tibble of
  the same rows for about 25 column kinds, lavish, thrifty and stingy frames,
  pipeline and Parquet frames, on duckdb 2.0.1, 2.0.0 and 1.5.6.
- The private DuckDB connection: about 19 caller-connection variants on three
  versions (file, read-only, attached, settings, macros, several connections,
  a driver built with `config`), the dynamic-`PIVOT` private database over 4
  database kinds, 8 inputs and three versions inside a transaction (96 runs),
  and connection-observer events. With duckdb's opt-in connection pane on,
  both private connections fired open and close events; not counted.
- SQLite `compute()`: about 1,900 arms over the destination matrix, indexes,
  stale views and triggers in attached schemas, `legacy_alter_table`,
  `foreign_keys`, a caller transaction, and `STRICT`, `WITHOUT ROWID` and
  generated-column sources. The repairs of #1876 and #1882 held on every
  direct-result arm.
- Arrow: about 1,000 Dataset-against-Table differentials and about 130 checks
  against an independent oracle over three formats, 1 to 4 files per partition
  directory, explicit schemas, union datasets, single-use sources, 13 column
  types, and files rewritten or added between build and `collect()`. The
  refused verbs read no file. #1875's repair held on every overwrite shape.
- PostgreSQL: about 33 column types as a dimension (about 330 cells), 102
  value checks of typed-`NULL` and labelled results over 17 types, 15 label
  collision cases, 19 share sources, about 12 shapes under a `LATIN1` client
  encoding, a nondeterministic ICU collation and zero-row typed inputs.
- Share plans: 288 comparisons of Total shares over about 11 plan shapes on
  four backends, 96 of Parent shares over deep and composite rollups, 72 over
  constant and all-`NA` dimensions, and 7 kinds of derived lazy input. The Rd
  and ADRs 0010 and 0017 refuse a Parent share outside one pure `rollup()`,
  and every backend refused it.
- sf: about 30 summary shapes, 15 expansion shapes, 14 nesting shapes, shares
  with a geometry summary, and `agr` attributes.
- Second round: 46 mutate-by-root cells and about 70 pipelines of the dtplyr
  proxy by name, class, type, levels and time zone, with 28 refused shapes
  confirmed and about 165 verb calls on admitted steps; the formals of 22
  generics over about 15 classes in about 6,000 probe calls; 169
  package-written casts and arithmetic sites listed, with about 14 DuckDB
  share types on two versions, 7 PostgreSQL types, 10 SQLite cases and about
  60 label conversions; the DBI-level trace against `last_sent_queries()` in
  54 fresh processes over three DuckDB versions, with private connections
  counted by startup and shutdown at 20, 100 and 300 calls.

## Not covered

No MySQL, MariaDB, SQL Server, Oracle, Snowflake or Redshift server was run,
and no odbc or pool connection. Declared minimum dependency versions and Arrow
older than 26.0.1.1 were not run. No lane used a time limit or an interrupt.

The offer this hunt was sized from named the nesting verbs over DuckDB Parquet
and attached SQLite inputs. The nesting verbs accept a local frame or a dtplyr
step only, so that lane became dtnest. DuckDB's own types (`ENUM`, `STRUCT`,
`UNION`, `MAP`) as dimensions, and the label collision check per class on
DuckDB and SQLite, were not run.

The dtnest lane did not count evaluations of the step per call, or run a
non-UTF-8 session. The duckcols lane ran `read_parquet_duckdb()` and not
`read_csv_duckdb()`, and did not isolate the latin1 re-marking it saw. The
duckpriv lane modelled the connection pane with a fake observer, and did not
run a failed open of the private database or duckdb's debug option. The
sqlitecompute lane did not run a read-only attached database, a second
connection holding a lock, or virtual-table shadow tables. The arrowfiles lane
could not build a dictionary-typed partition field (arrow 26.0.1.1 answers "No
dictionary provided for dictionary field"), and did not run a non-local
filesystem or `to_duckdb()`. The pgtypes lane did not run composite, range or
custom base types, client encodings other than `LATIN1`, or a server whose
encoding is not UTF8. The shareplans lane did not run duckdb 1.5.6 or 2.0.0,
or a native per-grain control on SQLite. The sf lane did not run polygon
geometries, where a union dissolves boundaries, or `.duplicates` with sf.

In the second round, r2proxy did not run root columns of `integer64`, hms or
sf classes, or `lazy_dt()` of a rowwise frame; r2formals did not run
PostgreSQL or duckdb 1.5.6; r2ratio did not run `NaN` or infinite share
sources; r2record did not reach an unanswered DuckDB question with the private
connection open, a reentrant cold question, or the nesting verbs.

Twenty-seven agents ran against a plan of about 24: 8 finders and 10 refuters
in the first round, 4 finders and 5 refuters in the second, with no retry and
no duplicate lookup; the plan had estimated eight first-round cause groups.
