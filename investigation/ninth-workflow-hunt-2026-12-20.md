# Ninth workflow hunt: the changes since the eighth hunt, grouped inputs, process state, the guides on other backends and Arrow sort order

Investigated: 2026-12-20
Repository snapshot: `3f8078f5828f46b4e9d30c3a95eefe6835aae1aa`

The hunt followed `design/agents/bug-hunt.md` at freshly fetched main. No
package implementation, package test, dependency, public specification or
generated documentation was changed, and no repair was implemented. The
snapshot was built outside the checkout and installed into a private library,
and every investigator observed that installed build: R 4.6.2 on macOS
aarch64, dplyr 1.2.1, dbplyr 2.6.1, tidyr 1.3.2, rlang 1.3.0, vctrs 0.7.4,
dtplyr 1.3.3, data.table 1.18.6.1, arrow 26.0.1.1, duckdb 2.0.1, duckplyr
1.2.2, RSQLite 3.54.1, RPostgres 1.5.0 against PostgreSQL 17.11, sf 1.1.4.

The request named neither a focus nor a size. The coordinator took the shape
of the hunt before it, eight first-round lanes and at most four in the second
round, and chose the focus: what had changed since the snapshot of
`eighth-workflow-hunt-2026-12-08.md` (538 commits, and dbplyr 2.6.0 to 2.6.1,
sf 1.1.3 to 1.1.4, RPostgres 1.4.10 to 1.5.0, vctrs 0.7.3 to 0.7.4 in the
library), and starting points no earlier note had used. Eight fresh-context
investigators worked read-only and reported before any candidate was shared:

| Lane | Starting point | Oracle | Model and effort | Candidates |
| --- | --- | --- | --- | --- |
| state | Package and caller state across calls in one process, and a lead from the sweeps: four dtplyr tests failing after another test file | The same call made first in a fresh process | claude-opus-5-5, high | 1 |
| dbplyr261 | dbplyr 2.6.1's NEWS, and the decided shapes that rest on "native dbplyr fails alike" | Native dbplyr `summarise()` per grain on the same connection | claude-opus-5-5, high | 1 |
| grouped | `grouped_df`, `rowwise` and grouped lazy, dtplyr, Arrow, duckplyr and sf inputs under the five verbs | The contract's sentence; the native verb per grain with the input's groups as fixed keys | claude-sonnet-5-5, high | 2 |
| unionpath | The diff of `R/grouping-adapter-union.R` and its neighbours since the eighth snapshot | Native dtplyr or dbplyr per grain; each issue's acceptance criteria | claude-opus-5-5, high | 3 |
| selrefuse | The diff of `R/summary-selections.R`, `R/contextual-helpers.R` and `R/utils.R` | Plain `dplyr::summarise()` per grain | claude-opus-5-5, high | 1 |
| sfnew | sf 1.1.4, the sf repairs since the eighth snapshot, and what earlier sf lanes left unrun | sf's own dplyr methods per grain | claude-opus-5-5, high | 1 |
| arrowsort | `.sort` order against Arrow input forms and column types | `collect()`, then plain dplyr sorted by the documented key | claude-sonnet-5-5, high | 2 |
| guides | The sentences of the vignettes, the README and the examples, on the backends they do not run | The guide's own sentence; the other side of an equivalence it states | claude-opus-5-5, high | 2 |

The coordinator (claude-fable-5-2) replayed all thirteen first-round
candidates in a fresh R process; each reproduced. The state lane's candidate
was the coordinator's own driver (below) and got no refuter. The other twelve
shared no cause site and went to twelve fresh-context refuters, each on a
model other than its finder's (claude-fable-5-2 for four found at P2,
claude-opus-5-5 for the three found on claude-sonnet-5-5 below that,
claude-sonnet-5-5 for the five found on claude-opus-5-5 at P3 or P4). Each
argued that the candidate was not a defect and judged the hits
`tools/hunt/known-issues.R` had attached; none of the attached issues held a
candidate.

The coordinator then replayed in memory the remedy each decision adopted,
against the package's own tests where a test file pinned the neighbourhood.
Two of those replays changed what was filed:

- A first patch for the dropped grouping column of #2108 asked `names()` of
  every lazy input and failed "PostgreSQL renders native SQL under strict
  translation"; the check is decided for Arrow classes only.
- The first rule for #2120 also sent a summary whose translation raises to
  the portable adapter. It moved the diagnostic of
  `x = grouping_bit(a) + no_such_column` and failed
  `test-execution-conditions.R`'s "a native label two dots share is left as
  dplyr wrote it". The rule filed routes only when the render returns.

A third replay failed for a reason of the driver's. #2116's remedy failed two
tests of `test-dtplyr-special-names.R` because the patch file had bound `i`
in the global environment, the state lane's finding once more. With nothing
but the driver's own object bound there, the file passed, and every replay
the issues cite was run that way.

## Sweeps before the search

Each family with a mechanical oracle was swept at the snapshot and none
missed:

| Family | Run on | Result |
| --- | --- | --- |
| Names DuckDB binds with no call head (`tests/testthat/test-duckdb-implicit-reach.R`) | duckdb 2.0.1 | Passed. duckdb 2.0.0 and 1.5.6 were not in the package's cache directory, so those two arms were not run |
| dplyr verbs that own a data mask (`tests/testthat/test-nested-data-masks.R`) | dplyr 1.2.1 | Passed, run alone in a fresh process |
| Reads of an earlier share by a name not written (`tools/hunt/share-reader-sweep.R`) | The installed build | 64 calls refused, 277 ended in an error, 76 returned a value that did not follow the input column, none followed it |
| Depth of what a caller supplies (`tools/hunt/depth-sweep.R`) | The installed build | No depth plain dplyr took and the Margin verb did not |
| Column classes under the nesting verbs on a dtplyr step (`tools/hunt/dtplyr-nest-sweep.R`) | The installed build | No probe the oracle took and the Margin verb did not |
| Column classes on a duckplyr frame (`tools/hunt/duckplyr-class-sweep.R`) | The installed build | No probe that differed from the plain frame's |
| A dimension's name deciding the outcome (`tools/hunt/dimension-name-sweep.R`) | Five backends | No probe whose result changed with the name |
| `.` and `..` names on sf inputs (`tools/hunt/sf-dot-dot-sweep.R`) | sf 1.1.4 | 3,448 cases, no miss |
| Column order against sf's own verbs (`tools/hunt/sf-native-order-sweep.R`) | sf 1.1.4 | 548 cases, no miss |
| A key read outside an aggregate, native against portable adapter (`tools/hunt/adapter-parity-sweep.R`) | duckdb 2.0.1 and PostgreSQL 17.11, in six shards each | 9,206 probes native returned on DuckDB and 2,408 on PostgreSQL, no miss |

The first run of the two test files put them in one process behind a driver
loop written `for (f in files)`, and four tests of
`test-nested-data-masks.R` failed with `could not find function "f"`. The
state lane was given that as a lead and found the cause in the driver, not in
the order of the files: see *Reported and not counted*.

The hunt returned three candidates from one family, a held grouping key read
outside an aggregate on a dtplyr step that #1969's check let through. The
family has an oracle, the number of rows native dtplyr's `summarise()` makes
at each grouping set's keys, so `tools/hunt/dtplyr-key-read-sweep.R` was
added and step 2 of `design/agents/bug-hunt.md` lists it. At the snapshot it
ran 548 probes: 120 returned another number of rows than native dtplyr, each
through one of the three holes #2118 names, and 232 were refused where native
dtplyr returned, which is #1969's rule. With #2118's remedy applied in memory
it found no miss and 352 refusals, and the 100 probes over `first()`,
`last()`, `max()`, `unique()` and `n_distinct()` of the key that returned
kept their rows.

## Confirmed findings

Each script under `investigation/2026-12-20-ninth-workflow/` is run from the
repository root, prints the observed behaviour and exits zero. A script that
needs an optional package says so and runs nothing where it is absent, and
the scripts with a PostgreSQL arm skip it unless `PGHOST` names a server.

| Boundary | Established effect | Script | Issue |
| --- | --- | --- | --- |
| A local frame: an unnamed argument of `tibble()` or `data.frame()` injected as a quosure (`{{ x }}` in a wrapper, `!!q`) that holds `c_across()`, `if_any()`, a nested `across()` or a Grouping helper | `name_rewritten_frame_arguments()` skipped a quosure, so the column was named from the rewritten expression (`sum(...)`) where #1972 names a written argument from the caller's spelling. Two embraced arguments collided, and an injected `grouping_bit()` was refused under a plan with a margin row. Values were right. | `frame-constructor-quosure-argument-name.R` | [#2110](https://github.com/sayuks/marginplyr/issues/2110) |
| A data-frame-backed sf whose geometry is not the last column, under `nest_with_margins()` and `nest_by_with_margins()` | The payload order came through sf's `select()`, which moves geometry columns last, so every nested cell held its sfc columns last. `?nest_with_margins` promises "input order" for `.keep = TRUE`, and sf's own `nest()` and `nest_by()` kept it. Tibble-backed, grouped and dtplyr inputs were unaffected. | `sf-data-frame-backed-nest-cell-column-order.R` | [#2111](https://github.com/sayuks/marginplyr/issues/2111) |
| A `lazy_dt()` step: `across(v, list(\(x) weighted.mean(x, w)), .names = "wm_{.col}")` | The dtplyr branch of `rewrite_across_selection()` unwrapped the one-entry `list()` into a bare function literal, which dtplyr cannot evaluate when it reads another column: `object 'w' not found`. Native dtplyr and a local frame returned. The second round added `list("mean")`, unwrapped into a string dtplyr calls as a function. | `dtplyr-across-one-entry-list-names.R`, `dtplyr-across-string-function-entry.R` | [#2116](https://github.com/sayuks/marginplyr/issues/2116) |

All three carry `bug` and `ready-for-agent`.

## Filed with a decision

Six first-round findings were questions of specification as much as defects,
and each issue body carries the decision and its cost.

| Finding | Decision | What it costs | Script | Issue |
| --- | --- | --- | --- | --- |
| A grouped Arrow Table or RecordBatch lost its groups after one Margin verb or `inspect_grouping()` call, refused calls included: `margin_ungroup()` ran on the caller's R6 handle, which Arrow ungroups in place. `inspect_grouping()` reported `k` as a fixed key and the summary that followed on the same object pooled it. | No call changes the caller's object: the groups are removed from a fresh handle on the same data | This departs from Arrow's own verbs, which strip the groups of the same object; a caller who relied on the Margin verb to ungroup their Table no longer gets that | `arrow-grouped-table-groups-stripped.R` | [#2115](https://github.com/sayuks/marginplyr/issues/2115) |
| A grouped Arrow input whose `select()` left a grouping column out failed all five verbs with the internal "Unknown `.by` column" backstop, a bare `simpleError` naming a `.by` the caller did not write | Refuse with a Package condition naming the column and the two remedies. Native Arrow's `summarise()` and `count()` fail on the same query. | A call dplyr's own `select()` would rescue by re-adding the group stays refused on Arrow | `arrow-grouped-select-dropped-group-column.R` | [#2108](https://github.com/sayuks/marginplyr/issues/2108) |
| An Arrow query holding `arrange()` on a key Arrow cannot sort (a factor, a list) failed at `collect()` with Arrow's raw `NotImplemented`: the package put `collapse()` over the ordered query, where Arrow's `summarise()` drops a sort below an aggregate | Clear the order where no `head()` or `tail()` stands beside it, and do not collapse | Nothing that returned is refused; an expansion of such a query and an `arrange()` beside `head()` fail natively too and stay | `arrow-arrange-on-unsortable-key.R` | [#2109](https://github.com/sayuks/marginplyr/issues/2109) |
| The database guide named `count()`, `tally()` and `summarise()` as refused by PostgreSQL after a sorted lazy result and not `distinct()`, which PostgreSQL 17.11 refused alike | Documentation, as #1816 was | The call stays the database's error | `postgres-distinct-after-sorted-result.R` | [#2112](https://github.com/sayuks/marginplyr/issues/2112) |
| `?grouping_bit` said the helpers are refused in a later verb. On a lazy table the later verb is dbplyr's, and DuckDB has a `grouping_id()` of its own: `result \|> group_by(region) \|> summarise(g = grouping_id(region))` returned 0 in every row | Documentation: the sentence is qualified for a lazy result. Later verbs are not intercepted (ADR 0021). | The DuckDB call keeps returning the database's value | `duckdb-later-summarise-grouping-id.R` | [#2113](https://github.com/sayuks/marginplyr/issues/2113) |
| #1976's scan for `OVER` models the plain single-quoted literal. Behind an `E'...'` literal with an escaped quote, a dollar-quoted literal or a nested comment, a caller's window kept the native adapter and spanned every grouping set (14 where a per-grain `summarise()` gave 7) | Documentation in the guide and ADR 0009; the scan is not extended into a lexer | The silent cross-set value stays for those forms | `sql-over-behind-unmodelled-literal.R` | [#2114](https://github.com/sayuks/marginplyr/issues/2114) |

#2115, #2108 and #2109 carry `bug` and `ready-for-agent`; #2112, #2113 and
#2114 carry `documentation` and `ready-for-agent`. ADR 0009 rejected
documentation alone for #1976's main case; #2114 accepts it for the three
literal forms because each form added to a text scan is a place where a
mistake changes a value.

## Rejected candidates

- On an Arrow Dataset, a filtered and `head()`-limited query under
  `summarize_with_margins()` never returned once Arrow's IO thread pool was
  short. The refuter showed the caller's own query, with no Margin verb,
  stalling at one IO thread, and a native `union_all()` of the same four
  summaries stalling as the Margin verb did. The stall is Arrow's; the
  candidate's script is not kept because it does not return.

## Second round

Four investigators searched next to the confirmed findings, each given the
first round's issues as known:

| Lane | Starting point | Model and effort | Candidates |
| --- | --- | --- | --- |
| r2scalar | Every other name in the DuckDB and PostgreSQL scalar tables, each argument position holding a Grouping helper (next to the `c()` finding) | claude-sonnet-5-5, high | 1 |
| r2dtkey | The positions a summary expression can hold a key read on dtplyr, through `reads_dtplyr_key()` and `check_dtplyr_key_read()` (next to the function-literal finding) | claude-opus-5-5, high | 2 |
| r2handle | Every input the package holds by reference, compared before and after each verb (next to #2115) | claude-sonnet-5-5, high | 0 |
| r2dtacross | Every dtplyr-only branch of `rewrite_across_selection()`, read as a rewrite of the caller's call (next to #2116) | claude-opus-5-5, high | 2 |

All five candidates reproduced in the coordinator's replay and went to five
refuters (claude-fable-5-2 for r2scalar and both of r2dtkey,
claude-sonnet-5-5 for both of r2dtacross). Two families each reached the
point where the procedure files a rule and not one more shape:

| Family | Decision | What it costs | Scripts | Issue |
| --- | --- | --- | --- | --- |
| On dtplyr, three reads of a held key the static walk can see passed #1969's check and returned one row per input row: a `function` literal entry of `across()`'s `list()` (first round), a value whose first extent is 1 such as `t(g)`, and a one-argument `first()` or `last()` over something other than a column | The three holes close together: the literal entry is checked as the `~` entry is, the check measures `length()` beside `NROW()`, and the `first()`/`last()` exemption holds only for a column read. What no static predicate sees (a function held as a value, `get("g")`) stays unchecked under #1652. | Each clause refuses calls native dtplyr computes, as #1969 accepted | `dtplyr-key-read-function-literal-entry.R`, `dtplyr-key-read-first-extent-one.R`, `dtplyr-key-read-first-over-non-column.R` | [#2118](https://github.com/sayuks/marginplyr/issues/2118) |
| On the native adapter of DuckDB and PostgreSQL, a Grouping helper in an argument dbplyr evaluates in R stopped being SQL with no condition: under `c()` it was the text `GROUPING(h)` (first round); as PostgreSQL `round()` digits it was `NULL` and every row `NA`; as DuckDB `str_pad()` width or `grepl()` pattern likewise | The routing asks the translation and not a list of heads: a summary whose written helper does not reach the rendered SQL as SQL takes the portable adapter. A translation that raises keeps raising, so #1978's three refused positions stay. | One more render per call that writes a helper, with no query; a routed summary reads the input once per grouping set | `sql-helper-under-c.R`, `sql-helper-in-r-evaluated-argument.R` | [#2120](https://github.com/sayuks/marginplyr/issues/2120) |

One further second-round finding was filed on its own: on dtplyr, an
`across()` whose `.names` expands to an empty name was accepted and the
output took the source column's name, where native dtplyr, plain dplyr and
the Margin verb on every other backend refuse it. #2119 (`bug`,
`ready-for-agent`, `dtplyr-across-empty-names.R`) skips the rewrite there and
leaves dtplyr's own refusal to answer. #2118 and #2120 carry `bug` and
`ready-for-agent`.

The `c()` half of #2120 was found from dbplyr 2.6.1's NEWS, and its finder
called it a regression. Its refuter ran the same calls under dbplyr 2.6.0 and
got the same text and the same two database errors. That library was a build
another session had left outside this hunt's environment, read and not
installed, so the observation is the refuter's and no script here repeats it;
the issue is not filed as a consequence of one release.

## Reported and not counted

- The state lane's one candidate was the coordinator's driver. A global `f`
  made four tests of `test-nested-data-masks.R` fail, and a global `i` two
  tests of `test-dtplyr-special-names.R`: dtplyr resolves a name a summary
  binds locally against the quosure's environment chain, which reaches the
  global environment, and native dtplyr's `summarise()` fails alike. No
  package state crossed a call. It is filed as test isolation, #2117
  (`dtplyr-summary-local-resolves-global.R`), since an interactive
  `devtools::test()` with an `f` or an `i` bound reads like a package defect.
- The r2handle lane saw a lavish or thrifty duckplyr frame become
  materialized by any call that reached `dplyr::ungroup()`, refused calls
  included. A duckplyr frame is a local input, no text promises deferral for
  it, and native `ungroup()` materializes it too.
- The guides lane saw the recipe sentence on column names held as strings,
  "go through ... `.data[[ ]]`", refused on Arrow, where `.data$` and
  `!!sym()` run. ADR 0025 holds the limit as Arrow's own; it was not made a
  candidate.
- The grouped lane saw the `.drop = FALSE` refusal, which `?margin_verbs`
  words for "grouped local data", apply to Arrow, duckplyr, sf and dbplyr
  inputs as well.
- The dbplyr261 lane found limit 6 of PR #1799 in
  `tools/hunt/decided-shapes.md` no longer holding: an expansion without
  `.id` rendered, collected and computed under `sql_options(cte = TRUE)` on
  all three engines. The coordinator's replay collected one on DuckDB and
  SQLite, and the hunt's section of that file records the report.
- Three schemas of the grouped and guides lanes, `hunt_grouped_lwspye`,
  `hunt_guides_v1_91690` and `hunt_guides_v3_92402`, were left on the
  PostgreSQL cluster. The coordinator dropped them and found no schema
  matching `hunt%` afterwards.
- The hunt ran 29 agents against a plan of about 25: 12 investigators and 17
  refuters, none retried. The plan had counted nine first-round cause groups
  and four in the second round, and the candidates made twelve and five. One
  further agent, a fork of the coordinator, drafted the two coverage sections
  below from the lanes' reports.

## Covered without a finding

Counts are the investigators' reports.

- State: the test-order lead bisected over about 10 full-process runs; about
  30 audited sequences on DuckDB and SQLite for the `last_sent_queries()`
  record; caller-state sweeps over data.table (16 calls), a reused dtplyr
  step (21 calls), SQLite connection state (22 calls, in and out of a
  transaction), DuckDB and PostgreSQL transactions, the RNG stream (8
  backends by 10 verbs), Arrow options, sf and duckplyr prudence; dbplyr's
  `na.rm` warning (2 backends by 15 orders) and the lifecycle `cte`
  deprecation (2 by 7). No package state crossed a call against its contract.
- dbplyr 2.6.1: about 90 Margin-against-native comparisons of a summary named
  like the function it calls, 168 label calls and 42 encodings, 60 caller
  `c()` cells and 42 helper-in-`c()` cells, 72 `Inf` and cast cells, and 14
  shapes by 4 paths by 3 engines under `sql_options(cte = TRUE)`, on DuckDB,
  SQLite and PostgreSQL. The neighbours of #1777, #1816, #1853 and #1915
  behaved as decided, except that an expansion without `.id` rendered and
  ran under `cte = TRUE`.
- Grouped inputs: about 1,500 comparisons of five verbs on grouped local,
  lazy, dtplyr, Arrow, duckplyr and sf inputs against a per-grain oracle or
  the `.by` path, about 1,300 fixed-key-name cells (110 names by 12 shapes on
  8 backends), 14 key types on six backends with 11 PostgreSQL column types,
  the refusal matrix for `rowwise`, `.drop = FALSE` and colliding names, and
  16 upstream shapes by 3 Arrow input forms.
- Union path: about 120 Margin-against-native-dtplyr cells over about 45
  key-read spellings, 17 reducing reads by 2 plans beside an integer
  `median()`, 13 Arrow pronoun spellings by 2 plans, 40 `case_match()`
  subject cells, the #1976 tokenizer over 7 spellings, 8 SQLite fragment
  words of #1971, and 174 SQLite Boolean-word input cells.
- Selection refusals: about 30 shapes of the refusals added since the eighth
  hunt, about 25 pipe shapes on local and 6 on dtplyr, about 10
  `group_indices()` shapes, 9 parenthesized selection heads on local, dtplyr
  and DuckDB, about 30 frame-constructor naming shapes, and 11 selections in
  owned unmasked arguments.
- sf: 72 summary cells (6 geometry shapes by 2 CRS by 2 backings by 3 plans),
  about 40 share runs, 120 precision cells, about 30 `agr` comparisons, 12
  `.sort` cells, zero-row sf over 8 sfc types by 2 backings by 4 calls, about
  20 dtplyr calls carrying an sfc column, the vctrs classes of sf 1.1.4, and
  replays of #1933, #1938, #1939, #1943, #1950, #1952, #1954 and #1955.
- Arrow sort: roughly 1,200 order checks over about 25 scalar types and about
  9 dictionary value types, about 60 cells of input forms and composed
  queries against a hand-written oracle, 9 reader, 11 construction and 11
  lazy-result shapes, and about 70 name-collision cells. Arrow's bytewise
  utf8 order matched the documented C-locale order.
- Guides: about 30 recipe and guide claims on six engines, 60 sorted or
  filtered summary shapes and 7 share shapes on five lazy backends, 11 later
  verbs after `.sort` on three SQL engines, documented refusals on six
  backends, and the queries sent while building for 9 calls by 5 backends,
  read from `last_sent_queries()` only.
- Second round: the source of every DuckDB and PostgreSQL scalar translator
  read for arguments evaluated in R, with about 60,000 placeholder renders
  and about 250 executed comparisons (r2scalar); about 120 dtplyr summary
  spellings against native row counts (r2dtkey); about 600 Arrow
  before-and-after snapshots, 54 call and input pairs for process state and
  70 keys by 4 call orders, with catalog snapshots on SQLite, DuckDB and
  PostgreSQL (r2handle, no candidate); about 25 `across()` shapes, 13 name
  templates by 4 backends and about 30 share-source cells (r2dtacross).

## Not covered

No MySQL, MariaDB, SQL Server, Oracle, Snowflake or Redshift server was run,
and no simulated dialect beyond rendering. duckdb 2.0.0 and 1.5.6 were absent
from the package cache, so the implicit-reach sweep ran on DuckDB 2.0.1 only
and no lane used an older DuckDB. dbplyr 2.6.0, sf 1.1.3 and Arrow other than
26.0.1.1 were not in the hunt's library, so no lane compared a behaviour
across those releases; the one dbplyr 2.6.0 observation is the refuter's,
under *Second round*. Time limits and interrupts, SQLite Boolean-word joins
as a starting point and `inspect_grouping(.format)` were not planned. The
dbplyr261 lane walked caller `c()` and `Inf` expressions under summaries
only, the unionpath lane ran key reads under summaries only, and the
r2scalar and r2dtacross lanes did not run `expand_with_margins()` or the
nesting verbs.

The state lane compared no full fresh-against-warm value after a mixed
prelude, did not exercise the dynamic-PIVOT probe's options pair, ran Arrow
Tables only, and did not run the DuckDB share probe against a file-backed or
read-only database. The dbplyr261 lane did not run `across()` with `.fns`
written as `c(sum, mean)` or `c()` inside `case_when()` arms holding helpers.
The grouped lane did not run NaN keys on SQLite or PostgreSQL, where the
write path stores NULL, shares on grouped input beyond `rollup(r, s)`, or
grouped sf with two geometry columns. The unionpath lane ran PostgreSQL for
one candidate only, Arrow Tables only, and no sf path of its diff; 15 cells
of its SQLite sweep had a broken oracle. The selrefuse lane ran no Arrow,
SQLite or PostgreSQL arm, and its duckplyr rows were void. The sfnew lane ran
no geometry on Arrow or SQL, no zero-row data-frame-backed sf with the
geometry first under the nesting verbs, and no invalid geometry. The
arrowsort lane ran no custom extension type, fixed `.by` keys for three types
only, and did not measure the cost of a forced full sort on a large Dataset.
The guides lane had no independent DBI trace of statements sent while
building, and did not run the Rd examples of seven topics on other backends.

In the second round, r2scalar did not run helper-bearing heads inside
`across()` lambdas or three or more nested scalar calls; r2dtkey ran `.by`
and `rollup(h)` only, with no grouped `lazy_dt`, `.duplicates`, `.id` or
`.sort`; r2handle did not run file-backed duckplyr relations or Arrow Tables
with extension types; r2dtacross ran the shared `.names` resolution on DuckDB
only among SQL engines, and read without running a `.fns` symbol bound to a
caller-function argument.

The coordinator's replays did not repeat the unattached-dplyr arm of #2118's
remedy, which its refuter ran, and did not cover the documentation issues.
