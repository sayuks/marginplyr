# Ask before reading a lazy input

marginplyr sends no query that reads a lazy input's data unless the caller
asked for one. A Margin verb applied to a lazy input builds a query and returns
it unexecuted; `dplyr::show_query()` runs nothing, and no row is read until the
caller executes the query themselves. `nest_by_with_margins()` is the one
exception, and it is one by its return type rather than by this decision: a
row-wise data frame is a local object, so the verb collects to build one at
all. It is documented as collecting, and it is not a lazy result that reads
without being asked.

Two queries are exempt, enumerated rather than derived from a shape. Neither
reads the caller's data, and each is justified separately because a single
justification covering both would be false of one of them:

1. **The zero-row read of the input**, `collect(head(.data, 0L))` in
   `grouping_selection_proxy()`, sent only to backends whose
   `collect_selection_proxy` capability grants it. Granting that capability to
   a further backend extends this exemption and is justified per backend at
   that point. Its warrant is that marginplyr decomposed the factors it
   restores — combining grouping sets by union forces one common type across
   branches, so a factor dimension is converted to text — and the levels and
   column prototypes it is rebuilt from have no other source. Returning no rows
   is not the warrant: a zero-row read still references the caller's table, and
   `investigation/query-cost-across-lazy-backends.md` records that no vendor
   documentation exempts `LIMIT 0` from BigQuery's rule that a `LIMIT` does not
   reduce the bytes a non-clustered table is billed for.
2. **At most two queries per SQL dialect**, sent the first time a share is
   requested on that dialect, asking whether the dialect converts non-numeric
   values to numbers rather than refusing them. Neither references a table of
   the caller's — `SELECT SUM('x') FROM (SELECT 1 AS z)` — so no reading of
   either touches their data, and the answer is a property of the dialect and
   is reused for every later connection sharing it. The bound stated here is
   amended below: only an answer is remembered, so it is per share request
   until the dialect answers.

   The second is a control, and it is sent only when the first raises. A
   raised query is how a refusing dialect is recognized, but it is also what a
   dialect whose scaffolding is invalid produces — `SELECT 1 AS z` has no
   `FROM`, which Oracle and SAP HANA both reject — and what a dropped
   connection or a permissions failure produces. Reading any of those as the
   refusal records the verdict that *proceeds*, so the rule would be switched
   off for the whole dialect precisely where it could not be applied. The
   control asks the one thing no dialect can refuse, summing the number the
   scaffolding already selects; a control that does not answer means the
   question could not be put here, and the share is refused.

The predicate for "no external system is involved" is `is.data.frame(.data)`,
and it is exact rather than an approximation of cheapness. Nothing
`grouping_backend()` reads distinguishes a local DuckDB file from a hosted
DuckDB service, an in-memory Arrow table from a dataset in object storage, RDS
PostgreSQL from Aurora Standard, or SQLite from BigQuery; the first of each
pair charges nothing per query and the second may charge for every read.

*Two claims in that paragraph no longer describe the code: "exact", and the
Arrow pair. The amendment* Two of the four pairs, and the word exact *below
corrects them; the paragraph is left as it was written, as ADR 0014's amendment
leaves the text it supersedes.*

One rule sets every default: **a check that reads the caller's data is asked
for, and a check that does not is not.**

- `.check_margin_label` scans the grouping columns, so it defaults to
  `is.data.frame(.data)`.
- `.check_share_source` reads nothing on any backend, so it defaults to `TRUE`.

The same rule splits the Margin-label collision check in two. A label equal to
a *declared* factor level is found in metadata that ADR 0002 already acquires,
so that collision is rejected on every backend whatever `.check_margin_label`
says. A label equal to an *observed* value is found only by reading, so that
collision is what `.check_margin_label` controls.

## Amendment: only an answer is remembered, so the bound is per request

Exemption 2's queries are unchanged, and so is which verdict refuses a share.
What changed is its bound: **at most two queries per share request until the
dialect answers**, not two per dialect.

"The answer is a property of the dialect and is reused for every later
connection sharing it" is true of the two outcomes
`investigation/share-source-eligibility-on-coercing-dialects.md` measured —
the dialect refused summing a string, or it converted it to a number — and each
of those is still recorded and still asked only once per dialect. It is not
true of a question that went unanswered, which is a fact about one attempt: a
dropped socket, a permissions blip, or a warehouse that was resuming produces
it on a connection whose dialect would answer perfectly well. Recording it
refused shares on that dialect for the rest of the session, on every later
connection carrying it, and left the caller only
`.check_share_source = FALSE` — which opts out of the rule rather than retrying
the question (#198). Nothing of that kind is recorded now, so the next share
request asks again.

Whether an unanswered attempt was transient is not asked, because it cannot be
read from a raised query. That is the same fact the control query above exists
because of, and it is why asking again is the whole of the remedy.

The cost falls only where a request is refused anyway. A dialect that genuinely
cannot answer — Oracle and SAP HANA, whose scaffolding this exemption's probe
lacks a `FROM` for — is asked twice per refused request and never on one that
succeeds, so no calculated share pays for it.

This is the line the design already drew one step earlier, for the same reason.
A connection that *cannot be asked* — a `dbplyr::simulate_*()` one, which
executes nothing — records nothing, precisely so that a live connection
carrying the same dialect does not inherit it. A transient failure on a live
connection belongs on that side of the line.

## Amendment: isolate RPostgres caller transactions (#774)

Exemption 2 retains its two table-free questions and measured-only cache. Its
statement bound expands inside a transaction begun through DBI with RPostgres:
**at most six statements per unanswered share request**, comprising at most two
questions and four savepoint controls. No statement reads the caller's tables.
Autocommit and cached answers retain their existing bounds.

PostgreSQL puts a transaction into an aborted state when the string probe
raises. Catching that R condition does not recover the transaction, so the
numeric control cannot answer and a caller's later commit cannot preserve
earlier work (#774). A savepoint isolates the questions from that earlier work.
After a failed probe, rollback to the savepoint precedes the numeric control;
every exit rolls back to and releases that savepoint. These are named-savepoint
controls, never termination of the caller's transaction. An unanswered attempt
is still not cached, and a failed cleanup cannot install a measured verdict.

RPostgres's public `postgresIsTransacting()` reads its DBI transaction state
without a query. It identifies the boundary this amendment protects; it does
not identify transactions begun with raw SQL. Simulators execute nothing, and
RPostgres's Redshift driver is excluded because Redshift lacks savepoints.
The savepoint statements are Sent queries during construction and are recorded
before sending when audit is enabled, under ADR 0027.

The live acceptance runner, `tools/postgres-share-transactions.R`, starts a fresh
R process per case and observes transaction state independently before caller
recovery. It covers standard driver mapping, cold and warmed connections,
Parent and Total shares, count and sum, audit on/off, read-only and SELECT-only
callers, commit and rollback, and retry after an unanswered attempt. The
driver-boundary tests cover cleanup failures without requiring a database in
CRAN checks.

## Amendment (#1871): the probe runs inside one interrupt suspension

The #774 amendment's rollback and release on every exit is an exit action, and
one on a frame entered with interrupts enabled can be left before it sends
either statement (`design/architecture.md`, *Exit actions and interrupt
suspension*). The whole probe, at most two questions and four controls,
therefore runs in a frame inside one suspension. No statement is added and the
bounds above are unchanged.

## Amendment: two of the four pairs, and the word exact

The rule, the exemptions, and the predicate are unchanged. What is withdrawn is
a claim made in support of the predicate, in the paragraph above beginning "The
predicate for": that nothing `grouping_backend()` reads tells an in-memory Arrow
table from a dataset in object storage. It does — what it reads is the class
attribute, and `Table` and `RecordBatch` are different values of it from
`Dataset`. What that site does with them is a separate matter, and the reason
this is a withdrawn claim rather than a changed line: `grouping_backend()`
collapses all four into one `is_arrow`, because one backend kind is the right
answer for the question it asks. The distinction is available to it and it
declines to draw it, which is not the same as its being unavailable. Arrow's own
reading of a query's source separates a query over a table from a query over a
dataset, so all five Arrow shapes are told apart from the object alone (#254). A
`Table` is in this process's memory by definition, and there is no remote one
for it to be confused with.

The consequence is that "exact" was too strong for the predicate as a whole.
`is.data.frame(.data)` is `FALSE` for an in-memory Arrow table, where no
external system is involved, so it answers conservatively there rather than
exactly. Conservative is the right direction and the predicate stands: the
three pairs left above are genuinely indistinguishable, a rule that tracks four
vendors' pricing pages is the option this ADR already rejected, and widening
the predicate to admit a class as local would be a claim about a vendor's
product made from an R class.

What the correction costs is an argument, not a rule. ADR 0025 refuses a summary
an Absorbing backend would read the caller's input to compute, and it cannot be
justified by this ADR's cost reasoning, because the inputs that absorb are
exactly the ones no external system is involved in. It rests on this ADR's other
half instead — that when the caller's data is read is the caller's to decide —
and on what absorbing takes from them: every column of the input, chosen by
nobody. Leaving the sentence uncorrected would have made that argument look
available when it is not, which is the whole reason a supporting claim is worth
correcting on its own.

## Considered options

**Treat PostgreSQL as refusing without asking it.** Rejected for #774: that
would replace a measured outcome with a dialect name and withdraw the control's
distinction between refusal and an unanswered attempt.

**Open or terminate a transaction around the probe.** Rejected for #774: the
transaction already belongs to the caller. The savepoint protects earlier work
without acquiring its commit or rollback decision.

**A capability for backends whose queries are cheap.** Rejected: it cannot be
computed. `kind = "duckdb"` covers a hosted service reached through the same
driver, `kind = "arrow"` covers a dataset in object storage, and `kind = "sql"`
covers both SQLite and BigQuery. A capability table encoding cost would be a
table of guesses about which product a connection addresses.

**Pricing the backends.** Rejected on maintenance grounds before correctness.
`investigation/query-cost-across-lazy-backends.md` records four billing models
in use across the backends dbplyr reaches — per byte scanned, per unit of time,
per provisioned capacity with no per-query charge, and per I/O request — with
two of them appearing under a single `grouping_backend()` kind. A rule that
prices backends is a rule that tracks four vendors' pricing pages; a rule that
asks the caller before reading their data tracks nothing.

**An absolute rule with no exemption.** Rejected: withdrawing the zero-row read
withdraws factor levels and column prototypes on every lazy backend that has
them, so ADR 0012's factor contract stops holding on DuckDB and dtplyr by
default, and the declared-collision rejection above stops being free there. The
cost of the exemption is one query per operation that reads no rows; the cost of
removing it is a contract.

**Bounding reads by the rows they request.** Rejected as a cost argument, and
recorded here because ADR 0010 rests on it. A read bounded in rows is not
bounded in what it costs: a `LIMIT` does not reduce BigQuery's bytes billed on
a non-clustered table, a one-row query that starts a Snowflake warehouse costs
a minute of credits, every read on Aurora Standard is a billable I/O request,
and Athena bills a failed query like a successful one. Rows are the wrong unit.

**Require the runtime gate's controls to use qualified calls.** Rejected: the
catalog identifies an execution entry point by package and name, not by how a
caller reaches its binding. A qualified-only rule would leave the counter blind
to the attached `package:*` binding and make that blindness a condition every
later control has to remember. The gate traces both the namespace binding and
any distinct attached binding instead (#303).

## Documentation consequences

The reference carries a *When marginplyr queries your data* section stating
what is sent unrequested and what is not, because a caller cannot read it off
the argument list: the two exemptions are invisible at the call site, and the
differing defaults of the two `.check_*` arguments read as arbitrary without
the rule that produces them.

`vignettes/database_backends.qmd` states plainly what is given up when
`.check_margin_label` is left at its lazy default: a grouping column holding
the label yields two rows that cannot be told apart, and neither a reader nor
downstream code can recover which is the margin. It also names the two things
that reduce the exposure at no cost — the declared-level rejection, and keeping
`grouping_bit()` or `grouping_id()` in the result.

## Test strategy

The rule is not readable from any one file, so it is asserted rather than
described. A snapshot records the internal functions that reach an execution
entry point, and a second snapshot records the set of entry points scanned for,
so a scan that stopped covering `compute()` fails rather than reporting a clean
result. A third records which backend kinds hold `collect_selection_proxy`, so
extending exemption 1 is visible in a diff.

The runtime counter traces every binding a qualified or bare call can reach.
When a subject-tested entry forces its caller's promise, tracing is re-enabled
for that force alone, so an execution entry point nested in the argument remains
visible. Positive controls cover both shapes (#303).

Snapshots run only where `NOT_CRAN` is true: the `structure` and `backend` jobs,
the local Review-ready check, and the CI coverage run (ADR 0030). A plain CRAN
check does not execute this gate.

## Related decisions

ADR 0002 acquires the typed metadata this decision's first exemption exists to
obtain. ADR 0003 orders label validation relative to execution and is amended
by this decision only in what it may run without asking. ADR 0010 introduced
the one-row share-source read and is amended separately, since its decision
stands and only its cost justification is withdrawn. ADR 0012's factor contract
is what exemption 1 protects. ADR 0014 selects the per-kind entry that reads
the source, and is amended separately too: its two lookups stand, but the
second no longer selects a sampler, because there is nothing left to sample.
ADR 0025 applies this decision's other half to a read this package does not
issue, and is what the amendment above was written for. ADR 0027 records the
SQL marginplyr sends, and is where a third exemption for `EXPLAIN` was put to
this decision and refused; nothing here changed as a result.

Evidence: `investigation/query-cost-across-lazy-backends.md` and
`investigation/share-source-eligibility-on-coercing-dialects.md`.

## Amendment: declared factor levels are not metadata on Arrow

The declared half of the Margin-label collision check still contacts nothing
where marginplyr holds factor-level metadata. #492 narrows the former
all-backends statement for Arrow: an Arrow result carries a non-missing Margin
label as character rather than as a factor.

Arrow therefore does not reject a label equal to an unused declared factor
level, whatever `.check_margin_label` says. That level has no row in the
result, so it cannot itself make a source row and a margin row
indistinguishable. A source value equal to the label is an observed collision,
and Arrow rejects it when the caller sets `.check_margin_label = TRUE`.

This adds no read. ADR 0003's amendment *one half of the collision check
contacts nothing* is superseded only in its "every backend" clause.

## Amendment: inspect a direct Arrow reader through an unexecuted query

`inspect_grouping()` accepts a direct `RecordBatchReader` and normalizes it to
the same `arrow_dplyr_query` a caller would build with
`dplyr::select(reader, dplyr::everything())` (#510). Inspection compiles and
formats one Grouping plan; it builds no grouping-set branch, so it has none of
the reuse hazard that keeps a reader out of a Margin operation.

The normalization runs after general input admission and before
`prepare_grouping_plan()`. It constructs a query and does not call `collect()`,
`compute()`, or `arrow::as_arrow_table()`, so no batch is consumed. Summary and
expansion still reject a direct reader or a query whose source graph contains
one, and nesting still asks the caller to collect either shape.

`arrow::as_arrow_table()` joins the execution-entry-point catalog in
`test-query-policy.R`: it consumes a reader while materializing it. The runtime
gate has a positive control for that entry and asserts that direct-reader
inspection invokes no catalogued entry point. The public-verb test compares its
Grouping plan with the plans from a `Table` and a manually wrapped reader query,
then consumes the original reader to show every batch remains.

## Amendment (#625): a zero-row result does not permit full-source dtplyr work

The first exemption permits acquiring typed metadata without processing the
caller's source rows. It does not permit a dtplyr step to evaluate its upstream
operations over the full input and apply `head(0L)` only afterwards. Such an
evaluation reads the caller's data and may run their functions before they
collect the Margin result or finish inspecting the Grouping plan. The exemption
is therefore about the work performed, not only the row count returned.

For dtplyr, Margin operations and typed `inspect_grouping()` may use source
schema or a zero-row evaluation only where it faithfully preserves the input's
derived column types and factor levels. An arbitrary transformation over empty
roots does not establish that fidelity: its output metadata may depend on the
source values. When faithful metadata cannot be obtained without processing
source rows, the call refuses with a Package condition explaining the risk and
directing a caller who wants the work now to collect the input explicitly and
pass the resulting data frame. No implicit full-input evaluation or silent
substitution of empty-input metadata is allowed.

Name-only inspection does not acquire typed metadata. The existing refusal of
Mutable steps by Margin verbs and the protection of caller-owned tables during
inspection remain in force. This amendment narrows the dtplyr instance of the
first exemption; it does not alter DuckDB's zero-row metadata read or the
second exemption.

## Amendment (#1506): CSV auto-detection is source work during DuckDB binding

The first exemption does not permit CSV auto-detection to sample source values
while DuckDB binds a zero-row query. Captured SQL calls to the CSV readers,
`read_csv()`, `read_csv_auto()` and DuckDB 2.0's `read_single_csv_file()`
(#1776), must explicitly disable auto-detection with a literal
`auto_detect = false` before marginplyr requests typed metadata. An explicit
schema alone does not disable dialect or header inference. If that opt-out is
absent, a Package condition directs the caller to supply an established schema
or collect explicitly. Name-only inspection still uses captured names without
opening the source. Ordinary tables, explicit-schema CSV metadata, the dynamic
PIVOT refusal and the single typed snapshot remain unchanged.

## Amendment (#1519): CSV filename replacement scans also infer source values

DuckDB binds CSV filename relations such as `FROM 'path.csv'` through
`read_csv_auto`, so the CSV sampling refusal also applies to those captured
relations. It covers CSV and TSV suffixes, gzip and zstd compression, glob
patterns, and equivalent quoted or escaped spellings in relation positions.
Scalar strings and non-CSV relations do not establish an inferred CSV source.
Name-only inspection still uses captured names without opening a file; typed
inspection requires an established reader schema or explicit collection.

The accepted suffixes follow `ReadCSVReplacement` in the
[DuckDB 1.5 source][csv-replacement].

[csv-replacement]: https://github.com/duckdb/duckdb/blob/v1.5.0/src/function/table/read_csv.cpp

## Amendment (#1516): JSON schema and record inference are source work

The first exemption also excludes JSON sampling during DuckDB binding, for
`read_json`, `read_json_auto`, `read_ndjson`, `read_ndjson_auto`, DuckDB 2.0's
`read_single_json_file` (#1776) and JSON file replacement scans. JSON requires
established types and an established record mode. A literal schema disables
type inference; more than one literal column also establishes record mode.
With a single column, record mode must be explicit, even with
`auto_detect = false`: automatic record detection still samples objects.
Unresolved readers are refused before binding and direct the caller to
established metadata or explicit collection. Name-only inspection continues to
use captured names.

A JSON file replacement scan is named by the suffix `.json`, `.jsonl`,
`.ndjson`, `.geojson` or `.geojsonl`, in any case, optionally followed by
`.gz` or `.zst`, or by `?` and more text, as measured on DuckDB 2.0.1, which
added the GeoJSON pair (#1814); `.geojsonseq`, `.ndgeojson`, `.topojson`,
`.jsonld`, `.json5` and `.jsonc` are not replaced. The suffixes are matched on
every supported version, so on DuckDB 1.5 an unresolved `.geojson` relation,
which fails to bind there, is refused instead.

DuckDB's [JSON loading reference][json-loading] documents its inference options.
The additional record-mode boundary is implemented by
`JSONMultiFileInfo::BindReader` in the
[DuckDB 1.5 source][json-binding], and live tests distinguish schema-only binding
from sampling using malformed JSON contents.

[json-loading]: https://duckdb.org/docs/1.5/data/json/loading_json
[json-binding]: https://github.com/duckdb/duckdb/blob/v1.5.0/extension/json/json_multi_file_info.cpp

## Amendment (#1524): resolve relations before classifying filename fallback

A CSV or JSON suffix names a replacement scan only when DuckDB cannot resolve
the captured relation as a CTE or catalog relation. CTE visibility follows its
SQL scope. Under `WITH RECURSIVE` a CTE also sees its own name in its
recursive term, after the body's top-level `UNION`; in the anchor term, or in
a body without `UNION`, the name resolves as it would without the CTE (#1649). Its definition is
still checked for unsafe readers and unresolved filenames. Typed metadata
preflight may read DuckDB's system catalog names, stored view definitions,
macro names and configured search path once per operation to distinguish
existing relations from filename fallback.
That query binds no caller relation and reads no source values. It is not a
second input-type snapshot under ADR 0002 or a further exemption for reading
the input. Name-only inspection performs neither catalog nor typed reads.

Identifier comparison uses ADR 0032's ASCII-only equivalence throughout captured
SQL, decoded names, common table expressions and catalog lookup. Distinct
non-ASCII spellings remain distinct; the caller's SQL is unchanged.

A stored view's name alone does not establish safety. Preflight follows its
definition and nested views in their own catalog/schema search context, without
inheriting the caller's common table expressions. Existing reader checks apply
inside those definitions. Cycles, macro calls and table functions whose safety
is not established are refused before binding, with the option to supply
established reader metadata directly or collect explicitly. A table function's
safety is not established when authored SQL refuses it: `query()`,
`query_table()` and the json extension's `json_execute_serialized_sql()`
(#1812), which bind a statement given as a value, and a CSV or JSON reader
that has not disabled inference. Any other table function, such as
`read_parquet()`, `range()` or `unnest()`, is admitted inside a view as it is
when written directly (#1651). View definitions
and macro names belong to the same catalog acquisition, not additional queries.
After macro admission, stored-view arguments also accept DuckDB's parenthesized
named arguments, literal Boolean casts and literal `struct_pack` schema form.
These are recognized syntactically without evaluating expressions. Other
expressions do not establish a disabled inference option or a literal schema.
Macro lookup distinguishes call positions from stored table-alias and common
table expression column declarations. Declaring a name does not exempt an
actual call to the same name elsewhere in that definition.
The same catalog query includes DuckDB's keyword inventory from
[`duckdb_keywords()`][relation-keywords]. In stored view SQL,
[`FunctionExpression::ToString`][relation-function-printer] writes function names
through `KeywordHelper::WriteOptionallyQuoted`. Its
[default keyword category][relation-keyword-default] and
[quoting rule][relation-keyword-quoting] quote every keyword, including unreserved
ones. Unquoted keyword heads in that stored representation are therefore syntax,
while quoted function names remain eligible for macro lookup. This rule is
restricted to stored view SQL; it is not applied to authored captured SQL.

The catalog query is a Sent query under ADR 0027, including when an unresolved
filename is subsequently refused. The existing zero-row input query remains
the sole typed snapshot. `dbExistsTable()` is unsuitable here: DuckDB's DBI
method binds `SELECT * FROM <name> WHERE FALSE`, which can itself trigger the
replacement scan being guarded.

Catalog resolution follows `GetCatalogEntries` in DuckDB's
[catalog implementation][relation-catalog] and `SetPathsInternal` in its
[search-path implementation][relation-search-path].
View lookup follows `Binder::GetSearchPath` and `Binder::Bind(BaseTableRef&)` in
the [view binder][relation-view-binder], and `SetSearchPath` in the
[catalog entry retriever][relation-entry-retriever].

[relation-catalog]: https://github.com/duckdb/duckdb/blob/v1.5.0/src/catalog/catalog.cpp
[relation-search-path]: https://github.com/duckdb/duckdb/blob/v1.5.0/src/catalog/catalog_search_path.cpp
[relation-view-binder]: https://github.com/duckdb/duckdb/blob/v1.5.0/src/planner/binder/tableref/bind_basetableref.cpp
[relation-entry-retriever]: https://github.com/duckdb/duckdb/blob/v1.5.0/src/catalog/catalog_entry_retriever.cpp
[relation-keywords]: https://duckdb.org/docs/1.5/sql/meta/duckdb_table_functions#duckdb_keywords
[relation-function-printer]: https://github.com/duckdb/duckdb/blob/v1.5.0/src/include/duckdb/parser/expression/function_expression.hpp
[relation-keyword-default]: https://github.com/duckdb/duckdb/blob/v1.5.0/src/include/duckdb/parser/keyword_helper.hpp
[relation-keyword-quoting]: https://github.com/duckdb/duckdb/blob/v1.5.0/src/parser/keyword_helper.cpp

## Amendment (#1583): a registered data frame is not a hidden definition

A view that DuckDB's client API creates stores no SQL, so the #1524 rule above
cannot follow its definition. A data frame registered with
`duckdb::duckdb_register()` is such a view, and binding it reads only the R
frame's column types, never source rows, so preflight admits it. The catalog
query is unchanged; whether a `temp.main` view without SQL is a registered
frame is read from the `_registered_df_<name>` attribute the duckdb R package
keeps on the connection pointer to hold the frame alive. That attribute is
undocumented, so its absence fails closed. Any other view without stored SQL,
such as a relation view over `read_csv()`, remains refused before binding,
with a diagnostic naming the missing definition.

## Amendment (#1654): DuckDB's own scalar macros, while no caller macro exists

The #1524 rule refused every call whose head the catalog lists as a macro, so
DuckDB's own scalar macros, such as `nullif()`, `date_add()`, `list_sum()` or
`current_database()`, were refused in authored SQL, `sql()` fragments and
stored views although expanding one reads no source. Preflight admits a call
when its first catalog match is a scalar macro (`macro`, not `table_macro`) in
database `system` and the operation's catalog snapshot holds no macro or table
macro outside database `system`. Every other macro call is refused as before.

Both conditions are needed. A system table macro can read source work:
`histogram_values()` is defined over `query_table()`, and `histogram()` calls
it. A system macro's body is fixed text whose free names resolve in the
caller's search path, so one caller macro can redirect it: a caller-defined
`list_aggr` reading a CSV makes the zero-row type of `list_sum([v])` follow
the file's data row. The admitted macro's arguments are authored text that the
relation, reader and call checks still read. A finer rule, admitting unless a
caller macro's name occurs in the system macro's stored definition, would
refuse less for callers who define macros; it is not adopted.

The name match is position-blind (#1781): a call head whose first catalog
match is a table macro is refused wherever it stands, so `histogram(v)` in a
select list is refused although DuckDB binds the aggregate there, and a caller
table macro named like a built-in, such as `sum`, refuses every call of that
name.

## Amendment (#1650): the rendered statement is checked too

The checks above read only the captured lazy query's `sql()` fragments and
table paths, so a caller macro or a CSV source reached through any other
dbplyr spelling was bound: a call dbplyr passes through
(`mutate(y = hidden_first(v))`), a call it translates to a macro's name
(`tolower(g)` renders `LOWER(g)`, which a caller macro named `lower`
replaces), and verbatim SQL carried as `DBI::SQL()` or `ident_q()`. A caller
macro reached by the zero-row metadata statement is refused in every spelling,
as its authored spelling already was, and the CSV and JSON rules hold for
verbatim fragments in the same way.

The rendered statement is the only text that shows what a translation emits,
so the same relation, reader and call checks run over it inside
`sql_render.marginplyr_duckdb_selection()`, which already receives it on the
audit and collect paths (ADR 0027); preflight still does not render. A
refusal there is raised before the statement is sent and leaves no
`selection_proxy` row, and a translation failure is raised and recorded as
before, since the render fails before the check runs. The catalog snapshot is
the operation's one catalog query; a call-shaped head in the rendered
statement can be what first needs it.

The cost is accepted: `mutate(y = add_one(v))` over a harmless caller macro
returns no typed metadata, as `mutate(y = sql("add_one(v)"))` did not;
`compute()` or `collect()` first is the remedy the diagnostic names.
Narrowing the documented guarantee to authored SQL was rejected, because the
sampling is marginplyr's own query and passing an unknown function through is
how dplyr calls a database function.

A caller macro named after a function DuckDB binds from syntax rather than
from a call head has no head for the scan to see (#1780): an operator such as
`+`, or `~~` behind `LIKE`, or a name its parser emits, such as `count_star`
for `COUNT(*)` or `struct_pack` for `{...}`. While the operation's catalog
snapshot holds such a macro, typed metadata is refused for the connection,
whatever the statement, with the DuckDB call condition; this is the shape the
value-function names of #1647 took. An operator is decided by the name's
characters (#1813): DuckDB binds an operator token it has no rule of its own
for as the function of that name, so the names a caller can reach that way are
open-ended, and a caller macro named only with operator characters refuses,
including the comparison operators DuckDB 2.0 does not reach from syntax,
since excluding them would be a second list measured on one version. The other
names are one hand-kept constant, `duckdb_implicit_functions`. A test holds it
from DuckDB's side (#1843): it shadows every function name of the system
catalog with a caller macro, binds a set of syntax forms, each of DuckDB's own
views, every function name and keyword as a bare word and each as a call
head, and fails when a statement reaches a macro the scan admits, or when a
listed name is reached by none of them and is not one the test names as beyond
the version or the extensions it runs with. The same reaches are asked again through a stored view of each
form, since DuckDB rewrites a view's definition. What stays admitted is a name
reached only from syntax those forms do not hold.

`SHOW`, `DESCRIBE`, its spelling `DESC`, and `SUMMARIZE` are decided by their
keyword instead: an authored statement or a stored view holding one is refused
while the snapshot holds any caller macro. The three reserved words stand for
something else only as an alias after `AS` or as a qualified name. `DESC` is
also a sort direction, so it counts where a statement can start: first, after
an opening parenthesis, or after a set operator, which is where DuckDB 2.0
accepts one. DuckDB rewrites each into a query over functions of its
own choosing, and the two supported versions choose differently -- `min` and
`approx_quantile` behind `SUMMARIZE` on both, `in_search_path` and
`current_database` behind `SHOW` on 1.5, `pragma_show` on 2.0 -- so their names
are DuckDB's to change. Listing them was rejected for a second reason: a caller
macro named `current_database` would refuse every statement on the connection,
where a statement holding none of these keywords does not reach it. The rule
names three statements rather than a syntax form, so it mirrors no grammar.

A name of two parts whose schema no search path holds is looked up in DuckDB's
own catalog last, as DuckDB resolves `information_schema.tables`, so that such
a view is read as the stored view it is. A name only one supported version reaches from syntax, such as
`factorial` behind postfix `!` on DuckDB 2.0 (#1818), is listed for every
version, and the test names the ones the version it runs on does not reach. The check reads only a snapshot the operation already took and adds
no query, so a statement that names no relation and no call head binds without
it. Refusing a caller macro named like any built-in function was rejected:
it also refuses statements that never reach the macro. Recognising each syntax
form in the scan was rejected: it mirrors DuckDB's grammar and still admits
forms it does not know.

## Amendment (#1834): the scan reads unquoted identifiers as DuckDB lexes them

ASCII-only equivalence compares names; it does not decide where a name ends.
DuckDB 1.5 and 2.0 read every character from U+0080 up as part of an unquoted
identifier, except a few code points they strip as whitespace, so the scan
reads unquoted names, call heads and search-path entries the same way, and a
view or macro spelled with a non-ASCII name is resolved and refused as its
ASCII twin is. Those whitespace code points are a second hand-kept constant,
`duckdb_unicode_spaces`, which a test asserts against the DuckDB under test.
SQL that is not valid UTF-8 after `enc2utf8()` is refused before any query,
since it cannot be read as DuckDB would. Refusing typed metadata whenever SQL
holds a non-ASCII character outside quotes was rejected: it refuses every query
over a table or column with such a name.

## Amendment (#640): SQLite typed-order execution follows an explicit request

ADR 0031's live SQLite result builds its typed compound query without executing
it. Direct `collect()` reaches `dbplyr::db_collect()` only when requested.
Direct `compute()` may query destination metadata to avoid an unsafe name, then
uses a private savepoint, `dbplyr::db_compute()`, and `DBI::dbExecute()` to
create and populate the requested typed table. The destination checks and
zero-row type projection run only at that explicit compute boundary. The
structural query-policy snapshot covers these execution entry points so a
future construction-time call becomes visible. Neither exemption for
unrequested reads changes.

## Amendment (#1272): Arrow expansion shares one evaluated input

Collecting or computing a multi-set Arrow expansion evaluates its input once
into an Arrow Table. The grouping-set branches read that same Table so that
volatile values and row membership agree across copies. Each execution gets
its own Table and retains Arrow's nested column types.

The expansion constructs a plan and a reader factory using only metadata.
Arrow opens the reader while building its execution plan. For plan display
the factory supplies a schema-only reader. For execution it calls
`arrow::as_arrow_table()` on the input before Arrow starts the outer plan,
so the input can itself run R callbacks. The runtime read gate covers
construction and plan display. The reader-source refusal still applies at
verb entry.

## Amendment (#1701): the row-wise nest checks a dtplyr step by default

The rule that sets every default is unchanged. What changed is the default it
gives one verb: `nest_by_with_margins()` defaults `.check_margin_label` to
`is.data.frame(.data) || inherits(.data, "dtplyr_step")`.

The opening paragraph's exception is why. Calling that verb on a `dtplyr` step
asks for the step's rows to be read, because the row-wise result is local and
the verb is documented as collecting. Under `is.data.frame(.data)` the caller
paid for that read and still received a result in which a source value equal
to the label and the margin row carry the same key. The observed check
evaluates the step's upstream operations once more, in memory, before the
nesting does; no external system is involved.

`nest_with_margins()` returns a lazy result on a `dtplyr` step and keeps
`is.data.frame(.data)`, as do the other Margin verbs. The declared-level half
of the collision check is unaffected.

## Amendment (#1868): a duckplyr `as_tbl()` view and duckplyr's own macros

A duckplyr frame is a data frame, so a Margin verb takes the local path and
this ADR does not reach it. A caller who wants DuckDB-native functions converts
it with `duckplyr::as_tbl()`, which binds the frame's relation as a
`temp.main` view without stored SQL and returns a DuckDB table over it. The
#1583 rule refused that view, and the #1654 rule refused every call on
duckplyr's connection, since duckplyr defines scalar macros there, operator
names among them.

Preflight admits a `temp.main` view without stored SQL whose name begins
`as_tbl_duckplyr_`, the prefix `as_tbl()` gives it. The caller's `as_tbl()`
call is the request: it binds the view itself, so the zero-row read repeats
work that call already did. What the view reads cannot be told without binding
it, so every such view is admitted, one over `read_csv_duckdb()` included,
whose file DuckDB re-sniffs once per Margin verb call. A SQL view over an
inferring reader stays refused whatever its name, since its definition is
stored and followed. The prefix is duckplyr-internal, as the
`_registered_df_<name>` attribute is for #1583, and any other view without SQL
stays refused.

A macro outside database `system` is not a caller macro when its name and
stored definition match an entry of duckplyr's non-exported
`duckplyr_macros`. DuckDB stores a normalized body rather than the text
duckplyr writes, so the entries are rendered by defining them in a private
in-memory DuckDB database. That database holds no caller relation and its
statements are not Sent queries; the query-policy snapshot records the two
functions that reach it.
Like DuckDB's own scalar macros, duckplyr's expand to fixed expressions, so
the #1654 conditions treat the two alike. When duckplyr is not loaded, the
object is missing or reshaped, or the private database fails, nothing matches
and every such macro refuses as before.

A Margin result over the converted table carries the input's
`duckplyr_scope_guard` attribute, since `as_tbl()` drops its view once that
guard is collected.

On a duckplyr frame itself, a summary calling `dd$name()` with `dd` unbound
where it is called is refused before any work, and a refusal duckplyr raises
while `summarize_with_margins()`, `expand_with_margins()` or
`inspect_grouping()` computes a prudent frame is restated as a Package
condition naming `as_tbl()`, with duckplyr's condition as its parent. That
refusal answers a materialization the verb's local path asked for, not the
caller's expression, so the caller avoids it by converting. The nesting verbs
keep duckplyr's condition, since they refuse the converted table.

Rejected: a `"duckplyr"` backend kind, an internal bridge, or an option that
converts for the caller, since the conversion is the request this amendment
reads; accepting duckplyr's `dd$` spelling on a DuckDB table, which dbplyr's
own `summarise()` does not, and ADR 0044 makes that the reference; admitting
duckplyr's macros by name alone, which a caller macro of the same name would
pass.

## Amendment (#1877): on DuckDB, the questions run on a private connection

**On DuckDB, a statement marginplyr sends expecting that it may fail is not
sent on the caller's connection.** The rule covers every such statement; the
dialect question is the first it governs.

DuckDB 2.0 invalidates a transaction on any binder error by default, and the
string question raises one by design. Sent on the caller's connection inside
a transaction they began, it aborted that transaction: the control could not
answer, the share was refused, and the caller's earlier uncommitted work was
lost when they ended it. DuckDB has no `SAVEPOINT`, so the #774 amendment's
isolation cannot be copied.

On a `duckdb_connection` that is not a simulator, exemption 2's two questions
are asked on a connection opened from the caller's driver,
`DBI::dbConnect(con@driver)`, which reaches the same database and none of the
caller's transaction state. It is opened for an unanswered question and
closed on every exit of the probe, inside the #1871 amendment's suspension;
marginplyr sends no statement to open or close it, and a recorded answer opens
none. A connection that cannot be opened leaves the question unanswered, so
nothing is recorded and the share is refused. The bounds above are unchanged,
and the two questions are still Sent queries under ADR 0027, recorded under
their purposes though they ran on the private connection; that connection is
the one `DBI::dbConnect()` has just returned, so ADR 0027's reading of those
rows as SQL by construction holds.

Which connection of a dialect answers was never part of the contract: the
answer is recorded per dialect class, and #1857 kept that. The cost is the
same decision seen from the other side. A caller's `TEMP MACRO sum` on their
own connection no longer reaches the question, so the share that it turned
into a "converts" refusal there is now calculated, as it already was when
another connection of the dialect answered first.

Rejected: bracketing the question with
`SET current_transaction_invalidation_policy`, since the setting was visible on
a sibling connection and on DuckDB 1.5.6 the `SET` itself aborts the
transaction; refusing a share inside a transaction, which contradicts the
reference and needs the driver's unexported transaction-state reader; and
deciding DuckDB by name, which *Considered options* rejected for #774.

## Amendment (#1883): the row-wise nest collects an ungroupable dtplyr step first

When a fixed key or Margin dimension of a dtplyr step is raw or list-based,
which data.table cannot group, `nest_by_with_margins()` collects the step and
nests the collected rows locally, instead of folding on the step and
collecting the result. No read is added: this verb already collects (the
exception the opening paragraph names), the step is read once either way, and
the collection happens only after the step has been admitted, so the #625
refusal of a step whose metadata cannot be obtained safely still applies.
ADR 0044 names collecting first as this verb's dtplyr reference. Every other
dtplyr call keeps the deferred fold, and `nest_with_margins()` never
collects.

## Amendment (#1881): a dynamic PIVOT is identified on a private database

The #1877 amendment's rule now governs a second statement: the zero-row read's
`system.main.query()` wrapper, which identifies a dynamic `PIVOT` only by
failing. Under DuckDB 2.0 that failure on the caller's connection aborted a
transaction they held, so the refusal's own remedy, `collect()`, then failed
there.

When the rendered wrapper contains the word `pivot` in any case, it is first
sent to a private, empty in-memory database that reads no file and loads no
extension, opened for that statement and closed on every exit of it. Opening
it sends one statement of its own, `SET enable_external_access = false`.
DuckDB raises the dynamic-`PIVOT` parser error before any catalog lookup, so an
empty database gives that answer without binding the caller's objects; the
error there becomes the existing Package refusal and nothing is sent on the
caller's connection. Every other outcome, such as the catalog error a static
`PIVOT` gives, leaves the zero-row read to proceed on the caller's connection
as before. A database that cannot be opened raises its error rather than
asking on the caller's connection. An empty database is preferred to #1877's
sibling connection because it never binds the caller's objects a second time.

Both statements are Sent queries under ADR 0027: the setting is recorded under
purpose `"dynamic_pivot_setup"` and the wrapper under `"dynamic_pivot"`. A
dynamic `PIVOT` therefore records the wrapper's row as errored and handled and
no `selection_proxy` row; a static one records it before its `selection_proxy`
row. #1461's record of the handled refusal is therefore the wrapper's row,
not a `selection_proxy` row. Exemption 1 is unchanged in what it reads: neither
statement reads data of the caller's. The cost is one private database per typed read whose
SQL holds the word, a table merely named for it included.

Rejected: a lexical test for a `PIVOT` without a literal `IN` list, which is a
hand-kept parser that must also catch `IN (SELECT ...)`; and bracketing with
`SET` of the invalidation policy, rejected for #1877.
