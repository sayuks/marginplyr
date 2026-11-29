# Fourth workflow hunt: the share-name binding, two builds compared, a second PostgreSQL session, unintercepted consumers, call sites, session locales and the query record

Investigated: 2026-11-29
Repository snapshot: `c59cc558e92c72ee279c3ca2c2c00875f5294378`

The hunt followed `design/agents/bug-hunt.md` at freshly fetched main. No
package implementation, package test, dependency, public specification or
generated documentation was changed, and no repair was implemented. The
snapshot was built outside the checkout and installed into a private library,
and every investigator observed that installed build.

The starting points were chosen from what
`family-sweeps-2026-11-28.md`,
`third-eight-lane-workflow-hunt-2026-11-27.md` and
`second-eight-lane-workflow-hunt-2026-11-26.md` had not used. Seven
fresh-context investigators worked read-only and reported before any candidate
was shared:

| Lane | Starting point | Oracle | Model and effort | Candidates |
| --- | --- | --- | --- | --- |
| binding | The share-name binding PR #1848 added for #1845, on calls that never read the share | Plain `dplyr::summarise()` per grain with the share an ordinary earlier summary | claude-opus-5-5, high | 1 |
| diff | The pinned build beside the build of `56c7679f`, the 2026-11-27 snapshot: 149 commits, 7 merged pull requests, 14 files under `R/` | A closed issue's acceptance criteria or an ADR amendment for each difference; the native control for what nothing asked for | claude-sonnet-5-5, high | 1 |
| pg | A second connection, session settings and long server-side statements on PostgreSQL 17 | Native dbplyr on the same connection under the same event or setting | claude-opus-5-5, high | 2 |
| consumers | Generics the lazy result classes do not intercept, and hand-offs between engines | The same generic on a native composition of the same kind, and what each ADR promises after which consumer | claude-sonnet-5-5, high | 3 |
| callsite | The same correct call written through a wrapper, a caller or argument matching | The direct call, and dplyr's own verb through the same indirection | claude-opus-5-5, high | 1 |
| locale | Sessions that are not UTF-8, not English or not collated like C | The same call in an `en_US.UTF-8`, `LANGUAGE=en` child, and native dplyr in the same locale | claude-sonnet-5-5, high | 3 |
| record | `last_sent_queries()` as the subject | A trace below the DBI generics, and the documented shape of the record | claude-opus-5-5, high | 0 |

An eighth lane was not planned: the request allowed up to eight, and the
starting points left over after the three notes were read (minimum declared
dependency versions, other database servers, extensions that could not be
loaded) had no engine to run on.

Two of the eleven first-round candidates named one cause site and were checked
together, which left ten cause groups. Each went to one fresh-context refuter
on a model other than its finder's (claude-fable-5-2 for a candidate found on
claude-opus-5-5 and for the one claim at P2, claude-opus-5-5 for the rest, at
high effort), which argued that the candidate was not a defect and judged the
hits `tools/hunt/known-issues.R` had attached. The coordinator
(claude-fable-5-2) replayed every candidate in a fresh R process before its
refuter ran and again before deciding, read the code each mechanism names, and
replayed a remedy in memory where a decision rested on one. A second round then
searched next to the confirmed findings with three investigators; *Second
round* says how it was checked. The plan was `lanes + cause groups`: 7 lanes,
with a second round of at most 4 and a ceiling of 30 agents in all. The hunt
ran 10 investigators and 17 refuters, 27 agents: 10 cause groups in the first
round, 6 in the second, and one candidate the coordinator took from a lane's
notes. No refuter failed or was moved to another model.

Versions were R 4.6.2 on arm64 macOS, dplyr 1.2.1, dbplyr 2.6.0, dtplyr 1.3.3,
data.table 1.18.6.1, duckdb 2.0.1, RSQLite 3.53.3, RPostgres 1.4.10, DBI 1.3.0,
arrow 26.0.1.1, tidyr 1.3.2, rlang 1.3.0, vctrs 0.7.3, tidyselect 1.2.1, cli
3.6.6, sf 1.1.3, haven 2.5.5, glue 1.8.1, purrr 1.2.2 and tibble 3.3.1. From
the package's cache directory duckdb 1.5.6 and 2.0.0 answered, and the DuckDB
json extension loaded on 2.0.1, 2.0.0 and, for the first time in a hunt, 1.5.6.
A temporary PostgreSQL 17.11 cluster the maintainer had started was reached
over a Unix socket; every object lived in a `hunt_*` schema the investigation
created and dropped, and a listing of those schemas after each phase returned
none. One lane's first probes had registered `on.exit()` at script top level,
where it never runs; it dropped the 27 schemas they left before reporting.

## Sweeps before the search

Each family with a mechanical oracle was swept at the snapshot and none
missed:

| Family | Run on | Result |
| --- | --- | --- |
| Names DuckDB binds with no call head (`tests/testthat/test-duckdb-implicit-reach.R`) | duckdb 2.0.1, 2.0.0 and 1.5.6 | Passed on all three |
| dplyr verbs that own a data mask (`tests/testthat/test-nested-data-masks.R`) | dplyr 1.2.1 | Passed |
| Reads of an earlier share by a name not written (`tools/hunt/share-reader-sweep.R`) | 17 packages, 21 argument shapes | 466 reading calls: 71 refused, 319 ended in an error, 76 returned a value that did not follow the input column, none followed it |

`family-sweeps-2026-11-28.md` had left the JSON forms unmeasured because no
extension loaded. `duckdb-json-operator-reach.R` binds each of the extension's
57 function names (42 on 1.5.6) as a caller macro and runs six JSON forms over
a table and over no relation. Only a macro named `->>` was reached, by
`j ->> 'a'`; with a relation the statement was refused, and with none it was
admitted, which is the shape ADR 0020 admits (#1780). The script runs the
installed DuckDB; the 1.5.6 runs were made from the session's scratch
directory with that version's library in front. On 1.5.6 with its json
extension, a `.json` relation and `read_json()` were refused,
`json_execute_serialized_sql()` was refused, and a `.geojson` file name was not
a replacement scan at all: DuckDB itself answered "No extension found that is
capable of reading the file".

## Method and independent expectations

Expected values never came from marginplyr internals or from agreement between
two marginplyr paths. Summaries and shares were compared with ordinary dplyr
summaries at each explicit grain, divided by hand and bound in Grouping-plan
order; a consumer's result with the same consumer applied to a stored table of
the rows `collect()` returned, and with a native composition of the same kind;
PostgreSQL results with native dbplyr on the same connection; a locale's
result with the same call in an `en_US.UTF-8` child and with native dplyr in
the same locale. The two-build comparison was a lead only: a difference
counted when the newer behaviour was wrong against the contract.

The refuters' controls changed the standing of eight of the seventeen cause
groups. Three were refuted. Four were narrowed, one of them to documentation.
One was widened: the refuter of the duplicate-drop failure found that the
trigger was a column name's missing encoding mark and not the session's
encoding, so the failure reproduced in ordinary UTF-8 sessions.

## Confirmed findings

Each script under `investigation/2026-11-29-fourth-workflow/` is run from the
repository root, prints the observed behaviour and exits zero. A script that
needs the json extension or PostgreSQL says so and runs nothing where they are
absent; three scripts start child processes under another locale, and
`duplicates-drop-unmarked-name.R` holds non-ASCII identifiers and needs a UTF-8
session.

| Boundary | Established effect | Script | Issue |
| --- | --- | --- | --- |
| A list value nested about 3,600 to 4,000 levels beside a share, on a local data frame | `held_share_marker()` recursed once per level, and the call ended in base R's `nodeStackOverflowError` although the summary read no share; dplyr and the same call without the share returned the value to at least 100,000 levels. Found by two lanes independently. | `share-marker-walk-deep-list.R` | [#1851](https://github.com/sayuks/marginplyr/issues/1851) |
| An exact option name reaching the dots through `!!!`, `!!nm :=` or a glue name | Refused, as documented, but with the near-miss wording: "`.sort` is not an argument of `summarize_with_margins()`" and "Did you mean `.sort`?". | `option-name-spliced-into-dots.R` | [#1852](https://github.com/sayuks/marginplyr/issues/1852) |
| An unsorted SQLite Margin result that was a top-level `UNION ALL`, as the right operand of a set operation | `union()` and `setdiff()` returned wrong rows with no condition, and `setdiff(r, r)` returned twice the result: dbplyr wrote the compound operand with no boundary. On the generic path and on PostgreSQL `union(x, r)` doubled the rows. | `sqlite-set-operation-compound-result.R`, `postgres-union-over-compound-result.R` | [#1853](https://github.com/sayuks/marginplyr/issues/1853) |
| A column name the session's encoding could not represent (`LC_ALL=C` with a non-ASCII name) | A symbol's text was read as an escape and compared with the UTF-8 column names: `grouping_bit()`, `grouping_id()` and bare `grouping_id()` refused a dimension of the plan, a computed `.by` got tidyselect's raw error, and a nested position holding a name that was also a caller's specification binding silently used the binding. | `symbol-name-non-utf8-session.R`, `nested-name-non-utf8-session.R` | [#1855](https://github.com/sayuks/marginplyr/issues/1855) |
| `compute()` of a sorted SQLite Margin result whose columns spelled the rowid aliases with U+0130 | Refused as shadowing all three aliases: the names were folded with `tolower()` where SQLite equates ASCII case only. | `sqlite-rowid-alias-unicode-fold.R` | [#1856](https://github.com/sayuks/marginplyr/issues/1856) |
| A direct sorted SQLite Margin result as `y` of `rows_append()` or `rows_insert()` with `in_place = TRUE` | Refused with "8 values for 3 columns": the embedded render carried the internal order columns. | `sqlite-sorted-result-rows-append.R` | [#1858](https://github.com/sayuks/marginplyr/issues/1858) |
| `.duplicates = "drop"` over `grouping_sets()` with a non-ASCII column name that carried no encoding mark | Base R's "Character encoding must be UTF-8, Latin-1 or bytes" from a radix sort of the names, in every session, for `data.frame()` and `read.csv()` inputs. | `duplicates-drop-unmarked-name.R` | [#1859](https://github.com/sayuks/marginplyr/issues/1859) |
| A summary expression nested about 475 calls, or a caller's error under about 3,600 parents | The package's own walks overflowed R's stacks where dplyr took about 2,447 levels and at least 20,001 parents. | `deep-expression-and-condition-chain.R` | [#1860](https://github.com/sayuks/marginplyr/issues/1860) |

Those in this table carry `bug` and `ready-for-agent`.

### The marker walk

PR #1848 had made every ordinary summary value of a call holding a local share
pass through `held_share_marker()`. The binding lane found the overflow by
reading that function and growing a list; the diff lane found it as the one
unasked difference judged wrong among about 17,800 calls run in both builds.
The refuter measured the threshold between 3,600 and 4,000 levels, reproduced
it with `as.dendrogram()` of 4,500 chained points, and replayed a walk with an
explicit worklist, which returned the rows at 5,000 and 100,000 levels and
kept every pinned refusal.

### A compound exposed as the public query

`sqlite_typed_result()` left the graph later verbs read a `lazy_union_query`
whose first arm was the zero-row type anchor, so `other EXCEPT anchor UNION ALL
body` was evaluated left to right. The condition was the top-level node and
not the number of grouping sets: an expansion over one set was affected, and a
summary with `.id` or a share, a single `SELECT`, was not. A `union_all()`
chain the caller writes failed alike, which is dbplyr 2.6.0's rendering; the
finding stood because the caller had written no union and #1136's tests
already held the Boolean-word branch to set semantics on either side. The
refuter replayed sealing the public graph: every set operation was right in
both positions, with the direct render byte-identical.

### Names read from symbols

In a session that cannot represent a name, `as.character()`, `all.vars()` and
`deparse()` return a symbol's text as `<U+5730><U+57DF>`, and
`rlang::as_string()` turns it back. A name read from a file or a database
arrives marked UTF-8 whatever the locale, so the escape never matched it.
dplyr's data mask binds the same lossy symbol, which is why the native call
returned. A non-ASCII name typed in a script under such a locale is another
symbol, which native dplyr does not find either; that was not counted.

### An unmarked name under a radix sort

`grouping_membership_key()` sorted a set's names with `sort(method =
"radix")`. A name taken from a symbol carries no mark, and base R's radix sort
refuses a non-ASCII string without one in a UTF-8 session too. At the snapshot
the package's tests spelled non-ASCII names as `\u` escapes or string
literals, both marked, so no test reached it.

## Filed with a decision

| Finding | Decision | What it costs | Script | Issue |
| --- | --- | --- | --- | --- |
| On Arrow, a sorted Margin result on the left of a join or of a union failed at `collect()` with Arrow's sort-key or schema-mismatch error; on the right of either it ran | Documentation, as #1816: the guide says a later join drops a Margin order, which is dbplyr's behaviour. Native `arrange(x * -1) |> left_join()` failed alike. | Ending the Arrow order with `collapse()` ran every failing case in the refuter's replay and was not taken: re-expanding a sorted Arrow result would then sort inside every branch, on an order Arrow does not promise through a projection. | `arrow-sorted-result-join.R` | [#1854](https://github.com/sayuks/marginplyr/issues/1854) |
| The share dialect answer measured on a connection whose `sum()` over a string is the caller's own was reused for every later connection of that dialect | Not planned: ADR 0020 keeps one answer per dialect per session. | In such a session shares on later connections are refused until the opt-out is set. A record per connection would send up to two statements per connection and reverse three contract texts. | `share-dialect-answer-per-dialect.R` | [#1857](https://github.com/sayuks/marginplyr/issues/1857) |
| A named summary reading a column with an accented Latin name failed at planning under `ja_JP.eucJP` on macOS | Not planned: R's `deparse()` returns a string its own `gsub()` rejects, and native dplyr fails the same way for every unnamed argument and every diagnostic there. | In that session the named summary fails where dplyr's returns. | `eucjp-accented-name-label.R` | [#1861](https://github.com/sayuks/marginplyr/issues/1861) |

Four of the confirmed findings also carry a decision in their body. #1853
seals the public graph on SQLite and on the generic union path; later verbs
gain one `SELECT` layer, and a derived `union_all()` over dimensions missing in
every row collects `logical` where it collected the declared types, which ADR
0031 promises for the direct result only. #1858 states the rule that ends its
family, after #976 and #1179: the internal order columns appear in the
top-level render of a direct result only, and it rests on dbplyr passing `lvl`
for an embedded render. #1859 keys a set's membership by its names' bytes and
not by `enc2utf8()`, which under `LC_ALL=C` writes a high byte as the text
`<e9>`. #1860 states the rule for its family, of which #1851 was the first
case, as an amendment of ADR 0044: a walk over a structure the caller supplied
holds its own worklist. The
alternative, a Package condition suggesting a flat spelling, would refuse calls
the reference runs and, for a condition chain, replace the caller's condition.

## Rejected candidates

- A sorted SQLite Margin result with a column named `TRUE` lost its Margin
  order under `head()` and `filter()`, where another column name kept it
  (`sqlite-boolean-word-order-after-head.R`). ADR 0018 and ADR 0031 promise the
  order for the direct result only, #1095, #1136 and #1179's amendment decided
  it for Boolean-word results, and the line that drops the order says so.
- The first share request on a dialect closed a result set the caller held
  open on RPostgres, and the driver's warning was muffled
  (`share-probe-closes-open-result.R`). A one-result driver closes the result
  for any statement, the reference announces the question, and
  `?last_sent_queries` documents that its warning is muffled.
- An unnamed top-level `across("sh", f)` after a share named `sh` got
  tidyselect's raw error (`share-string-unnamed-across.R`). A second-round
  investigator saw it outside its lane, the coordinator replayed it and wrote
  its candidate file, and it had a refuter of its own; #1832's Decision names
  that form as not repaired, as does the header of
  `expression_alias_dependencies()`.

## Second round

Three investigators searched next to the confirmed findings, each given the
candidate and refutation it started from:

| Lane | Next to | Model and effort | Candidates |
| --- | --- | --- | --- |
| r2-compound | #1853: other results that are compounds and other consumers, on PostgreSQL, DuckDB 2.0.1 and 1.5.6, the generic path and SQLite | claude-opus-5-5, high | 1 |
| r2-encoding | #1855: every other site that compares a symbol's text with names from the data | claude-opus-5-5, high | 3 |
| r2-depth | #1851: the other functions in `R/` that call themselves over what a caller supplied | claude-sonnet-5-5, high | 2 |

All six candidates reproduced and went to refuters as in the first round; five
stood and one was widened. #1858, #1859, #1860 and #1861 came from this round,
and the nested-position site became a comment on #1855, since it was a third
site under that issue's rule and the first to change a result. The two
candidates of the depth lane had different sites and one cause, and with #1851
made three findings of one family in one hunt, so they were filed as one issue
and `tools/hunt/depth-sweep.R` was added: at the snapshot it reported nine
depths plain dplyr took and the Margin verb did not. The sweep loads the
installed build, because `pkgload` loads uncompiled closures, which overflowed
at 2,000 parents where the installed build held to about 3,600.

The compound lane ran PostgreSQL, which the first round had not. The one
compound result it found there was a summary under `.duplicates = "keep"` with
a repeated grouping set, and `union(peer, r)` returned 6 rows for 3; that
became a comment on #1853. `collect(cte = TRUE)` returned the right rows on
every engine.

## Reported and not counted

- A value derived from the share-name binding without holding its token: a
  runtime `across(where(is.list), length)` inside a caller's function after a
  share added a column `len_sh = 1`, where the build of `56c7679f` had added
  one named with the internal alias. #1845 decided that only a value holding
  the token is refused, and a function held as a value is outside the walk
  (#1652).
- On PostgreSQL, with any ordinary connection asked first, a share from the
  caller's own numeric `sum(text)` over a text column was computed under the
  default check. The check exists for a dialect that converts silently; the
  aggregate was the caller's.
- A text-returning `sum(text)` made the dialect question end in "could not be
  asked" although it was sent and answered.
- `.by = {inner_verb_error; g}` was refused as a computed expression where the
  inner Margin verb's own error had caused the failure, in both builds.
- The label of a numeric Margin dimension was `1` on a local frame and `1.0`
  on SQLite and DuckDB, in both builds.
- `render_sent_query_sql()` sets `rlib_warning_verbosity = "quiet"`, so the
  render-phase summary held base warnings only; the caller still received the
  warning from the real render. dbplyr's subquery-name counter ended at a
  different value with the audit on, visible only as `q01` against `q02` in a
  later native error's text.
- dbplyr 2.6.0 returned the same lazy query for an identity `select()` or
  `mutate(r, s = s)`, so a result stayed direct through them although the Rd
  says it is direct "until another dplyr verb is applied to it".
- Expression walks cost about 2.3 ms per node on a local input (4,096 leaves:
  9.3 s against 0.02 s natively). It was linear and was not counted.
- `arrow::to_duckdb()` of a Margin result, which
  `summary-spec-share-second-pass-hunt-2026-11-11.md` saw raise
  `std::exception`, ran at arrow 26.0.1.1; the order it lost, native Arrow lost
  too.

## Covered without a finding

Counts are the investigators' reports.

- Share-name binding: about 120 calls, most run in both builds: 14 whole-mask
  reads after a share, 16 share-name collisions, 30 calls over input classes
  (grouped, `sf` with two geometry positions, data.table, a tibble subclass,
  zero and one row), every `.sort`, `.duplicates` and label position, and 15
  conditions of a later summary for class, blamed call and argument label.
- Two builds: about 17,800 public calls over local frames, data.tables,
  dtplyr, Arrow, SQLite and DuckDB 2.0.1 compared for value, class, order,
  attributes, conditions and recorded statements, and about 1,000 hand probes
  of what the 14 changed files do.
- PostgreSQL: 20 session settings over 4 dimension pairs against the native
  per-grain oracle; a cancel or a terminate during a long label query, in
  autocommit and in a transaction; `LOCK TABLE` under `lock_timeout` over 7
  shapes; 18 cold share questions inside `dbBegin()` under 9 settings. With
  RPostgres's default `check_interrupts = FALSE` neither `setTimeLimit()` nor
  an interrupt landed inside a server statement; only a server-side cancel, a
  terminate and `statement_timeout` did.
- Consumers: 103 generics with a method on the classes behind a lazy result,
  96 of them not intercepted, about 110 run; about 85 consumers over 9 to 10
  result shapes on SQLite and DuckDB, 90 on dtplyr and 60 on Arrow, with 20
  hand-off calls; row order under 20 order-keeping consumers.
- Call sites: about 230 call shapes: 40 indirections of summary dots, 30
  forwardings of the contextual helpers, 45 of specifications (functions
  returning them, serialisation across processes, reuse across frames,
  shadowed constructors), `do.call()`, `exec()`, `inject()`, forked workers,
  `group_modify()`, partial and positional matching, and 20 conditions through
  wrappers against dplyr's argument bullet and blamed call.
- Locales: the 107 locale-sensitive lines of `R/` read in context; about 40
  call shapes in 8 locales on local frames, 12 on SQLite and DuckDB in 6, and
  20 condition shapes under `LANGUAGE` en, ja, de and fr. The one comparison
  of a driver's message text, `"no such table: "`, is SQLite's own and is not
  translated.
- The record: all 12 functions of `R/sent-queries.R` against the Rd and ADRs
  0027, 0036 and 0037; about 110 audited calls against a DBI-level trace on
  DuckDB 2.0.1 and 1.5.6, SQLite and PostgreSQL; 36 option and view
  combinations, 20 fault injections, 4 nested-call modes, fork, `gc()` and
  disconnect, and a growth run of about 12,000 calls.
- Second round: six set operations in three operand positions over 10 result
  shapes on PostgreSQL and four engines more, about 900 checks; 28 later verbs
  and consumers over 10 shapes on five engines against a stored table; 6
  in-place `rows_*()` verbs over 4 shapes on 4 engines; about 30 sites that
  compare a symbol's text with data names, with about 300 runs in five
  locales and an encoding-mark mismatch matrix; 79 self-recursive functions
  sorted by what they walk, with 11 expression shapes bisected, specification
  nesting to 3,000, environment chains to 2x10^5 and lazy chains of 600 to
  1,500 steps.

## Not covered

No MySQL, MariaDB, SQL Server, Oracle, Snowflake or Redshift server was run,
and no odbc or pool connection. No glibc locale was run, so the Turkish
direction of the rowid fold and EUC-JP's JIS X 0212 handling on Linux were
read and not measured; no Windows session was run. PostgreSQL was not run in a
non-UTF-8 session. DDL between building and collecting a PostgreSQL result,
and names or operators other than `sum` shadowed through `search_path`, were
reasoned from the rendered SQL and not run. The two-build comparison did not
run PostgreSQL or duckdb 1.5.6, and about 8,000 of its 22,000 queued cases did
not complete. The consumers lane did not run `rows_*()` with `in_place =
TRUE` (the second round did, for SQLite, DuckDB, the generic path and
PostgreSQL), DuckDB 1.5.6, or `RecordBatchReader` inputs. The call-site lane
ran DuckDB 2.0.1 and SQLite only for its lazy shapes, and no R6 class. The
record lane injected interrupts from a tracer and did not send a real one, and
did not run PSOCK workers. The binding lane did not run `cube()` with Parent
shares or a share inside a nested specification. In the second round, set
operations on a sorted result were left as the decided loud failures; the
encoding lane did not reach the dtplyr and SQL paths where the native backend
already fails on such a name, the share `across()` selection's reorder read,
or `caller_identity_argument()`'s formals; the depth lane did not run DuckDB
or PostgreSQL inputs, 10^6-element lists beside a share, or cyclic structures
that need `parent.env<-`. Which single walker sets the 475-level ceiling was
narrowed by the refuter to `rewrite_summary_selections()` for a chain with no
selection helper and was not established for other expressions.
