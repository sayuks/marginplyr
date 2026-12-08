# Eighth workflow hunt: caller-written formulas through the rewrite, parentheses, operands the package replaces, text readers, `sql()` fragments and SQLite Boolean names

Investigated: 2026-12-08
Repository snapshot: `f974495f5994b7154f42fca77bcd09ae75c16850`

The hunt followed `design/agents/bug-hunt.md` at freshly fetched main. No
package implementation, package test, dependency, public specification or
generated documentation was changed, and no repair was implemented. The
snapshot was built outside the checkout and installed into a private library,
and every investigator observed that installed build.

The request named two focuses and no size: the neighbourhood of the previous
hunt and of the commits since it, and formulas, after #1582 (the caller's
parentheses on SQL) and #1569 (`grouping_id()` under arithmetic). The
coordinator took the shape of the hunts before it, eight first-round lanes and
at most four in the second round. Six lanes started from an expression the
caller writes that passes through a rewrite; two started from the repairs
merged since `seventh-workflow-hunt-2026-12-04.md` (pull requests #1932,
#1942 and #1947). Arithmetic the package itself writes had been walked by the
sixth and seventh hunts and was not a starting point. Eight fresh-context
investigators worked read-only and reported before any candidate was shared:

| Lane | Starting point | Oracle | Model and effort | Candidates |
| --- | --- | --- | --- | --- |
| ops | Generated operator trees, every infix operator dbplyr renders as text against pair placement, on DuckDB, SQLite and PostgreSQL, both SQL adapters (#1582 had compared 29 hand-written expressions) | Native dbplyr `summarise()` of the same expression per grain on the same connection | claude-sonnet-5-5, high | 0 |
| pos | Ten pair-sensitive formulas moved through every position a summary expression reaches the rewrite from (direct, `across()` lambdas, share sources, later-summary reads, upstream verbs) on six backends | Native `summarise()` per grain on the same backend; a hand division for a share | claude-opus-5-5, high | 1 |
| subst | Every operand the package replaces under a caller's operator: key reads after #1930's repair, Grouping helpers, later-summary references, share sources | Native dbplyr per grain; #1930's decision for a key read outside an aggregate | claude-opus-5-5, high | 1 |
| pairs | ADR 0019's *a rebuilt call keeps the caller's pair*, read the other way round: where a pair that is kept, re-added once, or dropped under the three exceptions changes what a consumer does | Plain `dplyr::summarise()` given the caller's exact expression per grain on the same backend | claude-opus-5-5, high | 4 |
| helpers | `grouping_bit()` and `grouping_id()` inside caller arithmetic on every backend, PostgreSQL executed (#1569 had executed DuckDB only) | The mask computed by hand from the Grouping plan, then R arithmetic | claude-sonnet-5-5, high | 2 |
| sqliteb | Values, not failures, on SQLite inputs with Boolean-word column names after #1927, #1940 and their follow-up commits | The same pipeline on a twin table with the columns renamed; native dbplyr per grain | claude-opus-5-5, high | 1 |
| repairs | The condition each repair of #1915 to #1930 and #1933 to #1937 added, probed just outside it | The native verb of the same backend per grain; each issue's acceptance criteria | claude-opus-5-5, high | 0 |
| deparse | What a function that reads the expression, a name or an environment returns from a rewritten summary where R evaluates it | Plain `dplyr::summarise()` per grain, `identical()` after dropping environments | claude-opus-5-5, high | 3 |

The coordinator (claude-fable-5-2) replayed all twelve first-round candidates
in a fresh R process; each reproduced. Three pairs shared a cause, which left
nine groups. Each group went to one fresh-context refuter on a model
other than its finder's (claude-fable-5-2 for six groups found on
claude-opus-5-5, claude-sonnet-5-5 for the dtplyr nested-verb candidate found
there, claude-opus-5-5 for the two found on claude-sonnet-5-5), which argued
that the candidate was not a defect and judged the hits
`tools/hunt/known-issues.R` had attached. Every attached hit was a closed
issue sharing a function or a word with the candidate, and none held it.

The coordinator then replayed in memory the remedy each decision adopted,
against the package's own tests where a test file pinned the neighbourhood.
Two of those replays changed what was filed:

- The refuter of the dtplyr nested-verb candidate had replayed exempting
  dtplyr from the independent-mask shield altogether. With that patch in
  memory, `test-nested-data-masks.R`'s "filter_out() and nest_by() own them on
  a dtplyr input (#1819)" failed. A narrower rule, no shield where the nested
  call's input reads the enclosing `pick()`, passed that file,
  `test-generated-summary-namespace.R` and `test-pipe-parenthesized-rhs.R`,
  and is what #1974 decides.
- The dtplyr size check #1969 decides was written by hand around each
  key-reading summary. It refused the five duplicating calls and kept the
  reducing reads, and it also showed the cost the issue names: a key-reading
  summary leaves GForce, so an integer `median()` beside it fails as native
  dtplyr's does.

The other replays confirmed what the refuters had proposed: the token test of
#1971 over ten fragment spellings, the `case_match()` subject wrap of #1973
on eight backend configurations, the call-head pair of #1970 against the
fifteen test files that pin parenthesis handling, and the `OVER` token rule
of #1976 on DuckDB and PostgreSQL.

R 4.6.2 on macOS aarch64; dplyr 1.2.1, dbplyr 2.6.0, tidyr 1.3.2, tibble
3.3.1, duckdb 2.0.1 (2.0.0 and 1.5.6 from the package cache directory),
dtplyr 1.3.3, data.table 1.18.6.1, arrow 26.0.1.1, RSQLite 3.54.1, RPostgres
1.4.10 against PostgreSQL 17.11, duckplyr 1.2.2, sf 1.1.3, tidyselect 1.2.1,
rlang 1.3.0, vctrs 0.7.3.

## Sweeps before the search

Each family with a mechanical oracle was swept at the snapshot and none
missed:

| Family | Run on | Result |
| --- | --- | --- |
| Names DuckDB binds with no call head (`tests/testthat/test-duckdb-implicit-reach.R`) | duckdb 2.0.1, 2.0.0 and 1.5.6 | Passed on all three |
| dplyr verbs that own a data mask (`tests/testthat/test-nested-data-masks.R`) | dplyr 1.2.1 | Passed |
| Reads of an earlier share by a name not written (`tools/hunt/share-reader-sweep.R`) | The installed build | 466 reading calls: 71 refused, 319 ended in an error, 76 returned a value that did not follow the input column, none followed it |
| Depth of what a caller supplies (`tools/hunt/depth-sweep.R`) | The installed build | No depth plain dplyr took and the Margin verb did not |
| Column classes under the nesting verbs on a dtplyr step (`tools/hunt/dtplyr-nest-sweep.R`) | The installed build | No probe the oracle took and the Margin verb did not |
| Column classes on a duckplyr frame (`tools/hunt/duckplyr-class-sweep.R`) | The installed build | No probe that differed from the plain frame's |
| A dimension's name deciding the outcome (`tools/hunt/dimension-name-sweep.R`) | Five backends | No probe whose result changed with the name |
| A key read outside an aggregate, native against portable adapter (`tools/hunt/adapter-parity-sweep.R`) | duckdb 2.0.1 and PostgreSQL 17.11, in six shards each | 10,562 probes native returned on DuckDB and 2,846 on PostgreSQL, no miss |

The adapter-parity sweep did not finish as one process inside thirty minutes
and was run as six shards per backend.

The first round returned three candidates from one cause, a held grouping key
read outside an aggregate on a backend that is not SQL. Two of them were the
same dtplyr call reached from two lanes, so the hunt held two shapes of the
family, the dtplyr duplication and the Arrow `.data[[k]]` read, below the
three findings in one hunt at which the procedure adds a sweep. With #1930
they were filed as #1969, the rule that ends the family (refuse outside SQL),
instead of as shapes. No sweep was added; `adapter-parity-sweep.R` holds the
SQL side only.

## Confirmed findings

Each script under `investigation/2026-12-08-eighth-workflow/` is run from the
repository root, prints the observed behaviour and exits zero. A script that
needs an optional package says so and runs nothing where it is absent;
`postgres-grouping-id-division-paths.R` runs nothing, and
`sql-case-match-helper-subject.R`, `sql-fragment-window-clause-adapters.R`
and `sql-fragment-relation-scoped-name.R` skip their PostgreSQL arm, unless
`PGHOST` names a PostgreSQL server.

| Boundary | Established effect | Script | Issue |
| --- | --- | --- | --- |
| DuckDB and SQLite, both SQL adapters: a call whose head the caller wrote as a parenthesized qualified name, `(base::as.integer)(2.7)` | `rebuild_static_call()` dropped the pair around the rebuilt `::` head, so dbplyr translated a call it evaluates in R when the head is computed. `sum(v) + (base::as.integer)(2.7)` returned 6, 7, 10 where native `summarise()` on the same table returned 5, 6, 9; `(base::max)(1, 2)` rendered as an aggregate with its second argument lost; `(base::trunc)(-2.5)` was refused with "No known SQL translation". A share over such a summary divided the changed values. | `sql-parenthesized-qualified-head.R` | [#1970](https://github.com/sayuks/marginplyr/issues/1970) |
| A local data frame, tibble, data.table, grouped data frame or duckplyr frame: an unnamed summary written as `tibble()` or `data.frame()` whose unnamed argument holds `c_across()`, `if_any()`, `if_all()`, a nested `across()` or a Grouping helper | The constructor named the column from the rewritten expression: `sum(...)` for `tibble(sum(c_across(c(v, w))))`, the branch constant for a helper. Values were right; a later summary reading dplyr's name failed, two such arguments collided, and a helper in that position was refused under a plan with a margin row ("consistent field names across grouping sets"). `pick()` equalled native in every shape. | `unnamed-frame-argument-name-c-across.R`, `unnamed-frame-argument-name-helper.R` | [#1972](https://github.com/sayuks/marginplyr/issues/1972) |
| DuckDB, SQLite and PostgreSQL: `grouping_bit()` or `grouping_id()` as the subject of `case_match()` | The rewrite replaced the helper with a bare `sql` fragment or a bare integer, and dbplyr's `case_match()` refused a subject that is neither a name nor a call. The same call returned on a local frame, dtplyr and Arrow, and with the helper inside `as.integer()`. | `sql-case-match-helper-subject.R` | [#1973](https://github.com/sayuks/marginplyr/issues/1973) |
| A `lazy_dt()` step: a nested dplyr verb whose input is the enclosing summary's `pick()`, `nrow(dplyr::filter(pick(v), v > 1))` | The independent-mask shield hid the nested call in a closure head dtplyr could not translate, and `collect()` failed with "Must only be used inside data-masking verbs". A data frame, a data.table and dtplyr's own `summarise()` returned 1, 1 and 2. | `dtplyr-nested-verb-over-pick.R` | [#1974](https://github.com/sayuks/marginplyr/issues/1974) |

All four carry `bug` and `ready-for-agent`.

## Filed with a decision

Three first-round findings were questions of specification as much as
defects, and each issue body carries the decision and its cost.

| Finding | Decision | What it costs | Script | Issue |
| --- | --- | --- | --- | --- |
| On a `lazy_dt()` step, `x = paste0(g, "!")` with `.by = g` returned one row per input row of each group (3 rows for 2 groups, the total over `s` inflated). On Arrow, `.data[["k"]]` of a held key outside an aggregate was `NA` on every row, where a bare `k` was refused. Each branch groups by a private copy of the key, so the caller's column is ungrouped there (#1930's cause). | The rule for the family: outside SQL a held key read outside an aggregate is refused. dtplyr checks a key-reading summary for one value per group; Arrow gives `.data[[k]]` what the bare name gets. Recorded as an amendment to ADR 0044. | dtplyr and Arrow refuse a call their own `summarise()` computes; on dtplyr a key-reading summary leaves GForce, so an integer `median()` beside it fails as native dtplyr's does | `dtplyr-key-read-outside-aggregate.R`, `arrow-key-read-data-pronoun.R` | [#1969](https://github.com/sayuks/marginplyr/issues/1969) |
| On SQLite, a caller's `sql()` fragment naming a Boolean-word column (`"TRUE"`, `` `TRUE` ``, `[true]`, a bare `TRUE`) was evaluated above the derived table in which the package had renamed the column, and read a string literal or 1 instead, with no condition | Refuse when the input has such a column outside the grouping columns and a fragment holds the word as a token outside a single-quoted literal. Rewriting the fragment was rejected (ADR 0009 treats `sql()` as opaque); SQLite carries the name through no subquery, projection or CTE column list. | A fragment using the Boolean literal itself on such an input is refused although it returned a right value | `sqlite-sql-fragment-boolean-word.R` | [#1971](https://github.com/sayuks/marginplyr/issues/1971) |
| ADR 0019 said "R evaluates the rebuilt tree the same either way" of a rebuilt call with or without the caller's pair. A function reading its argument's text saw one pair where the caller wrote several (`tibble(((v * 2)))` named its column `(v * 2)`, so a read of `((v * 2))` found nothing) and none around a `list()` or `c()` | Documentation: the sentence is corrected to what holds, the same value from the operands; a text reader sees the staged expression. The pair rules themselves were decided by that ADR and stay. | Nothing | `text-readers-doubled-pair.R`, `text-readers-dropped-collection-pair.R` | [#1975](https://github.com/sayuks/marginplyr/issues/1975) |

#1969 and #1971 carry `bug` and `ready-for-agent`; #1975 carries
`documentation` and `ready-for-agent`. #1970 above also trades behaviour: with
the pair kept, `(base::sum)(v, na.rm = TRUE)` on SQL and `(dplyr::n)()` on SQL
and dtplyr, which returned as a by-product of the drop, are refused as native
dbplyr and dtplyr refuse them.

## Rejected candidates

- On PostgreSQL, `grouping_id(a, b) / 2L` returned 0.5 and 1.5 on the native
  path, whose mask is rendered with a double multiplier, and 0 and 1 on the
  portable path, whose mask is an integer literal
  (`postgres-grouping-id-division-paths.R`). ADR 0033 lets a helper's type
  differ by path, `?grouping_bit` says expressions around a helper "follow the
  type rules of their backend", and PostgreSQL's own two-argument `GROUPING()`
  divided as the portable path did.
- The two text-reader shapes of the pairs lane (a doubled pair read as one, a
  dropped pair around a collection) were refuted as defects in the rewrite:
  ADR 0019 decides both. What they contradicted was that ADR's sentence, which
  became #1975.

## Second round

Four investigators searched next to the confirmed findings, each given the
first round's issues as known:

| Lane | Starting point | Model and effort | Candidates |
| --- | --- | --- | --- |
| r2kind | Every dbplyr translation that checks the R kind or the text of an argument the package replaces (next to #1973) | claude-sonnet-5-5, high | 1 |
| r2head | Every spelling by which a caller tells a lazy backend where a piece of an expression is evaluated (next to #1970) | claude-opus-5-5, high | 0 |
| r2frame | The other ways a summary's value carries names or shape that depend on the expression text or on which rewrite ran (next to #1972) | claude-opus-5-5, high | 1 |
| r2sqlfrag | What a caller's `sql()` fragment can name through the layers the package puts above the caller's table (next to #1971) | claude-opus-5-5, high | 2 |

All four candidates reproduced in the coordinator's replay and went to four
refuters (claude-fable-5-2 for r2frame and the r2sqlfrag window candidate,
claude-sonnet-5-5 for the other r2sqlfrag candidate, claude-opus-5-5 for
r2kind).

| Finding | Decision | What it costs | Script | Issue |
| --- | --- | --- | --- | --- |
| On DuckDB and PostgreSQL with two or more grouping sets, a `sql()` fragment with a window clause (`SUM(v) * 1.0 / SUM(SUM(v)) OVER ()`) ran over the rows of every grouping set on the native adapter (0.1, 0.4, 0.5 under `rollup(g)`) and within the grain on the portable adapter and in a native per-grain `summarise()` (0.2, 0.8, 1.0), with no condition | The per-grain value is the reference. A summary whose translated expression holds a fragment with `OVER` as a token outside a single-quoted literal takes the portable adapter, as a Grouping helper inside an aggregate does (ADR 0009). | One read of the input per grouping set for such a call; a caller-written `OVER (PARTITION BY GROUPING(g))`, right on the native adapter, becomes the database's error | `sql-fragment-window-clause-adapters.R` | [#1976](https://github.com/sayuks/marginplyr/issues/1976) |
| On the portable adapter a `sql()` fragment naming the table qualifier or the row identifier (`rowid`, `ctid`) was refused by the database, since the key-copy derived table hides both; the native adapter and a native per-grain `summarise()` returned | Documentation: no contract text promises that a fragment resolves against the source relation, dbplyr hides both names behind any upstream `mutate()` alike, and the refusal is the database's own | The split between the adapters stays | `sql-fragment-relation-scoped-name.R` | [#1977](https://github.com/sayuks/marginplyr/issues/1977) |
| On native grouping sets a helper as the `start` or `stop` of `substr()`, `substring()` or `str_sub()` was refused by dbplyr's whole-number check on the `sql` fragment; the portable adapter, whose helper is an integer literal, returned | Documentation in `?grouping_bit`, as #1897 was: branch on the helper with `if_else()` or `case_when()`. Routing to the portable adapter was rejected: the list of constant-only arguments cannot be derived from `dbplyr::sql_translation()`. | The bare-helper spelling works on the portable adapter only | `sql-helper-constant-only-argument.R` | [#1978](https://github.com/sayuks/marginplyr/issues/1978) |
| With #1972's repair replayed in memory, `dplyr::tibble(sum(c_across(c(v, w))))` stayed named `sum(...)`: the `tibble_frame` family in `static_spelling_rules()` lists the `tibble` namespace only. `tibble::tibble_row()`, `tibble::lst()` and `cbind()` named the argument from the staged expression too. | Folded into #1972 as one more acceptance criterion for `dplyr::tibble()` and `dplyr::data_frame()`, the registered functions under a re-exporter's qualifier. The others were rejected: they belong to the open class of text readers #1975 describes, which no list of spellings closes. | Nothing | `unnamed-frame-argument-name-unregistered-constructors.R` | [#1972](https://github.com/sayuks/marginplyr/issues/1972) |

#1976 carries `bug` and `ready-for-agent`; #1977 and #1978 carry
`documentation` and `ready-for-agent`.

## Reported and not counted

- The deparse investigator saw `list(~ across())`, `rlang::exprs(across())`
  and `alist(across())` store the package's generated tree where plain dplyr
  stores the caller's, and `(function(x) deparse(substitute(x)))(across(v,
  sum))` refused with "`x` must be size 1, not 65". Both are a caller's reader
  seeing the rewritten tree, the reading #1975 writes down, and were not made
  candidates.
- The ops investigator saw RPostgres abort the R process, or garble the
  error text, when the server's error message held a percent sign (`sum(d) %%
  1.5`), under native `summarise()` on the same connection too; depth-3
  random trees holding `%%` were left out on PostgreSQL. The aborted
  processes left 24 `hunt_ops_` schemas behind, which the investigator
  dropped, and the coordinator found no `hunt` schema at the end.
- The r2head lane's brief named PostgreSQL and the shared finder brief
  limited it to four first-round lanes, so that lane did not connect.
- Issues #1962 to #1968 were opened by other work while the hunt ran; none
  held a candidate.

## Covered without a finding

Counts are the investigators' reports.

- Operators: about 100,000 Margin-against-native cells (DuckDB about 35,000,
  SQLite about 40,000, PostgreSQL about 25,000) over generated expression
  trees, five plan shapes and both SQL adapters, with about 1,400
  rendered-text comparisons per dialect. Dropping every pair changed the
  native value in 2 to 5 percent of random trees, so runs restricted to
  pair-sensitive trees carried the evidence, and an inserted wrong value was
  flagged. #1582's repair held.
- Positions: about 2,100 per-grain comparisons of 35 formulas through six
  positions on six backends, about 1,100 share values against a hand
  division, and four upstream pipelines by four Margin verbs.
- Replaced operands: 56 to 68 key-read expressions in two modes on SQLite and
  on both adapters of DuckDB and PostgreSQL, 63 held-key expressions on each
  of local, dtplyr and Arrow, about 41 helper cases on seven backends, and 13
  multi-term share sources on five.
- Pairs: about 25 plain-call shapes on five backends, 28 `across()`,
  `if_any()`, `if_all()` and `pick()` shapes, 24 helper-in-arithmetic shapes,
  14 share shapes, 29 `.by` and `.grouping` selection shapes, and about 50
  language-capture shapes.
- Helpers: 11 helper spellings by about 60 formulas by four plans on eight
  backend configurations, 56 two-helper and precedence shapes, and the
  rendered native SQL. #1569's repair held on PostgreSQL as executed.
- SQLite Boolean names: about 24 input shapes by seven verbs and ten
  set-operation and collapse shapes by three verbs against a renamed twin,
  with native controls for eleven join and `compute()` shapes. No symbol read
  returned another column's value.
- Repairs: about 60 dtplyr calls around #1920 and #1928, about 45 selection
  shapes around #1929, 33 Arrow refusal cells around #1917 to #1919, 3,120
  internal-name cells around #1915 and #1916. #1923 was read and not
  executed.
- Text readers: about 2,100 default-name comparisons over 60 probes, six
  backends and six rewrite variants, and an eleven-reader by six-argument
  matrix.
- Second round: about 150,000 `translate_sql()` calls over about 300
  translation heads on three dialects, in which `substr()`'s family was the
  only head that checked the kind of a replaced operand apart from
  `case_match()`; about 1,300 Margin-against-native comparisons of
  evaluation-site spellings on five backends; about 250 naming, unpacking and
  zero-row shapes of frame-valued summaries; about 30 fragment or
  untranslated-call shapes through seven layers on three engines.

## Not covered

No MySQL, MariaDB, SQL Server, Oracle, Snowflake or Redshift server was run,
and no odbc or pool connection. Declared minimum dependency versions and
Arrow older than 26.0.1.1 were not run. Only `summarize_with_margins()` was
walked by most lanes: `expand_with_margins()`, `nest_with_margins()` and
`nest_by_with_margins()` with caller formulas were not. No sf input was run,
and duckplyr frames only in the deparse and r2frame lanes.

The ops lane compared no rendered text for SQL Server (its comparison matched
nothing), ran `%%` on PostgreSQL in the wrap-shape sweep only, and did not
run `%/%` on PostgreSQL or SQLite, where dbplyr has no translation. The pos
lane did not compare the wording or timing of about 80 cells in which both
sides failed. The subst lane did not run a key read inside `sql()` or inside
an untranslated call, which the guide leaves to the database. The pairs lane
did not run `do.call()` with a parenthesized collection, data.table's own
readings of a pair in `j`, or a `{` block as a pipe's right-hand side. The
helpers lane did not run a helper in a `case_match()` arm or under `.sort`.
The sqliteb lane did not run `tbl()` with caller-supplied `vars`, the nesting
verbs, or the SQLite simulator. The repairs lane executed nothing on
PostgreSQL. The deparse lane did not run Arrow expressions R evaluates after
absorption, or `cube()` and `grouping_sets()` for its candidates.

In the second round, r2kind executed nothing on PostgreSQL and no window
translation end to end; r2head did not run PostgreSQL, `clock` functions, or
`cube()` for most spellings; r2frame did not run Arrow, sf, or
`purrr::map_dfc()` and `rlang::dots_list(.named = TRUE)`; r2sqlfrag did not
run a join as the input of a fragment summary, a correlated subquery naming
the outer relation, or simulated dialects.

duckdb 2.0.0 and 1.5.6 were run by the sweeps and by the r2sqlfrag window
candidate (1.5.6) only. The coordinator's replays did not cover the Arrow arm
of #1969 beyond the refuter's own, any remedy for #1972 inside the package
beyond the refuters' two, or the documentation issues.

Twenty-five agents ran: 8 finders and 9 refuters in the first round, 4
finders and 4 refuters in the second, one refuter per cause group, with no
retry and no duplicate lookup. Every planned lane ran.
