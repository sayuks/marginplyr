---
status: accepted
---

# Preserve SQLite typed dimensions under Margin order

The original decision below records the first implementation. The accepted
[B-direct amendment](#b-direct-amendment-2026-09-26) supersedes its
materialization mechanism and the explicitly identified boundaries. The shared
materializer for #661, #662, and #663 is implemented. The #665/#666 boundary
registers expansion identifiers and applies declarations to all-missing results.

Issue #640 exposes a conflict between two existing contracts. An all-missing
character, integer, or double dimension with a typed-missing Margin label keeps
its collected type when the source-column anchor is the first arm of the
outermost `UNION ALL`. A requested Margin order currently hides its internal
Grouping set identifier with an outer projection, after which RSQLite reports
the all-missing dimension as logical. The Margin order and the typed-missing
Margin label both remain part of the result contract.

## Decision

On a live SQLite connection, a sorted Margin result that needs the source-column
type anchor will use a dedicated lazy result class. This applies to ordinary
and contextual-share summaries and to expansions, for both `NULL` and
`NA_character_` Margin labels. Direct `collect()` and direct `compute()` must
retain the source dimension's collected type, the requested Margin order, and
the public result columns. No extra schema query or unrequested read of the
caller's data is introduced. Other SQL dialects retain their existing paths;
their type and ordering behavior is decided from evidence about each dialect.

The final SQL keeps the zero-row source-column anchor as the first arm of the
outermost compound `SELECT`. It projects collision-free internal ordering
columns from every arm and orders the compound query by those columns. Their
values implement ADR 0018's existing key, including fixed-key missingness,
Grouping bits, dimension missingness and values, and the Grouping set identifier
tie-breaker. SQLite permits a compound `SELECT` to order by output columns but
rejects a new computed Grouping-bit expression in its `ORDER BY`; an outer
projection that hides the internal columns removes the declared type on which
RSQLite relies. The internal columns therefore remain in the SQL result and
the dedicated class hides them at the R result boundary. Its public column
names, display, and collected data contain only the columns the Margin verb
already promised. `sql_render()` and the Sent query record show the SQL that
actually runs, including the internal columns, as ADR 0027 requires.

`compute()` first materializes that ordered compound query in a temporary
SQLite table. It creates the requested table with the public column types
from a zero-row source-column projection, then inserts the public columns
from the temporary table in Margin order. It removes the temporary table on
success or failure, and a failed insertion rolls back creation of the
requested table. The requested table has no internal columns. SQLite assigns
successive rowids as rows are inserted into the empty table, so the returned
lazy object explicitly orders by an unshadowed one of `rowid`, `oid`, or
`_rowid_`. If all three names are
public result columns under SQLite's case-insensitive name matching,
`compute()` refuses with a Package condition before
creating either table: SQLite then offers no name for the implicit rowid, and
silently returning an unordered materialization would break the promise.
Direct `collect()` still works in that case.

The dedicated class is a narrow exception to ADR 0016's delegation of result
class to dplyr. It owns the public projection because marginplyr constructed
the typed-missing values and the hidden sorting columns. A later dplyr verb
sees only the public columns and follows ordinary dbplyr behavior; the special
type and order guarantee applies to the Margin verb's direct result and its
direct materialization, as ADR 0018 places the Margin order. Direct `collect()`
also retains dbplyr's ordinary finite-`n` behavior while hiding the internal
columns. The extra table creation and copy of the result rows under `compute()`
are work the caller requested by materializing the result, not a read during
lazy construction (ADR 0020).

## Why this exception is needed

On live RSQLite, wrapping the typed union in `SELECT g FROM (...)`, selecting
`*` from it, putting it in a CTE, or casting the outer all-NULL column to
`TEXT`, `INTEGER`, or `REAL` all yield a logical R column. Leaving the typed
union outermost preserves the respective character, integer, and double
types. SQLite's [compound-SELECT ordering rule][sqlite-select] requires an
ordering expression to match an output column, and its
[column-declaration API][sqlite-decltype] cannot recover a base declaration
from a general expression or subquery. Neither [dbplyr's `collect()`][collect]
nor [DBI's `dbFetch()`][fetch] accepts a result prototype that could repair the
type. The generic SQL backend does not hold input column prototypes, so an R
side conversion would first need a new read that this decision excludes.

A `CREATE TABLE AS SELECT` from the ordered compound query does not declare
the missing dimension's source type on SQLite. The requested table instead
uses the zero-row source projection to declare its columns, then copies the
ordered rows into that empty table. SQLite's [rowid allocation][sqlite-rowid]
gives these inserts successive rowids; the returned object's explicit
`ORDER BY` uses that property rather than relying on an unordered table scan.

This decision changes the SQLite implementation mechanism in ADR 0018, not
the Margin order key or its scope. The class exception is limited to the live
SQLite case described here. The three shadowed-rowid names are the one
materialization refusal; the implementation must test it before doing work.

[sqlite-select]: https://www.sqlite.org/lang_select.html
[sqlite-decltype]: https://sqlite.org/c3ref/column_decltype.html
[sqlite-rowid]: https://www.sqlite.org/autoinc.html
[collect]: https://dbplyr.tidyverse.org/reference/collect.tbl_sql.html
[fetch]: https://dbi.r-dbi.org/reference/dbFetch.html
## B-direct amendment (2026-09-26)

The maintainer accepted B-direct after the
[2026-09-25 investigation][b-direct-evidence]. Its final prototype retained the
tested type, Margin order, and public-column guarantees while removing the
sorted result's full-result intermediate table. It also resolved the observed
destination, transaction, and downstream-projection defects. These measurements
support the decision; they are not production release validation. The
[implementation specification](../specs/sqlite-b-direct.md) owns the acceptance
matrix, unresolved validation, and existing Issue dispositions. Do not reopen
the A/B/C selection without new contradictory evidence.

### Retained guarantees and smaller materialization

Keep the direct collection boundary and the existing Margin order key. The
boundary has two responsibilities: preserving source-column types through the
zero-row anchor, and restoring types explicitly declared by the package. Its
scope includes applicable sorted and unsorted summaries and expansions, text
Margin labels, one-set plans, identifiers, and contextual shares. Character
text-label declarations, integer identifiers, and double shares also apply to
empty and nonempty all-missing columns. This does not infer new types for
ordinary aggregate expressions.

The #665/#666 extension declares expansion identifiers independently of the
materializer and applies existing declarations to all-missing finite results.

ADR 0033 adds direct Grouping-helper outputs to the declared-type boundary,
including zero rows, while retaining backend-specific numeric representations.
That extension is accepted and pending implementation in #706; it leaves this
amendment's collection, materialization, and downstream-delegation scope intact.

For direct compute, create the public destination with the zero-row type anchor
and insert the ordered public query directly once. Do not create a full-result
staging table. The destination contains only public columns. Sorted results
retain an explicit rowid ORDER BY, with empty window-order metadata so subsequent
ordinary dplyr selection and renaming remain usable. All three implicit-rowid
aliases being shadowed, case-insensitively, still refuses sorted compute before
writes. Direct collect remains available, and unsorted results do not acquire
that refusal. Later dplyr verbs retain ordinary dbplyr semantics; no additional
Margin order or direct-result type guarantee attaches to their derived results.

Preserve the established finite-collection validation and warning behavior.
The original claim of ordinary dbplyr finite-n parity is qualified: the tested
sorted dedicated boundary accepts a fractional positive limit that the measured
ordinary dbplyr path rejects; delegated collection retains its current behavior.
Neither this distinction nor ordinary aggregate
type inference licenses a regression in the existing result contract.

### Destination safety and explicit metadata exception

Carry one complete, correctly quoted destination identity through every
operation, including overwrite, index creation, insertion, analysis, and the
returned table. Refuse before writes an unqualified persistent destination
shadowed by temp, and an unqualified temporary overwrite whose name is absent
from temp but exists in main. Equivalent identifier spellings must not bypass
these checks. Explicit temp with temporary materialization is distinct from a
non-temp qualified schema. Rowid shadowing is therefore no longer the only
materialization refusal.

When a new destination name already resolves to a relation the result could
read (#1282 for temp, #1876 for a persistent schema), fill the destination
under a private name in the destination's own schema. Rename that same table
after the insert and use the requested name for indexes, analysis, and the
returned table. No full-result staging copy is made. The rename shares the
materialization savepoint and leaves unrelated views alone. Persistent
self-overwrite, where the destination exists in its schema, is not routed
this way.
An omitted name is allocated without shadowing a resolvable relation.
If safe renaming is unavailable, refuse a shadowing name before table creation.

Explicit compute may inspect destination metadata only as needed for safe
admission and resolution. This replaces the original blanket prohibition on
extra schema queries; it permits no new source-schema probe or data read during
lazy construction and adds no unrequested-read exemption to ADR 0020. One DBI
metadata call can send multiple SQL statements. Supported creation and index
behavior remains delegated to dbplyr, except for a destination with
Boolean-word columns (#826, #1882). A qualified-index request that ordinary
dbplyr cannot support may still fail, with state restored; the package does not
introduce a separate index implementation to expand that support.

### Transaction ownership and audit scope

One uniquely named private SAVEPOINT owns the mutation interval. Success
releases only that savepoint; failure rolls back and releases it, preserving
input, the previous destination, and unrelated caller work. The caller retains
commit and rollback ownership when an outer transaction exists. Both supported
in_transaction booleans retain this atomicity; FALSE does not mean no
transaction-control SQL. The inner dbplyr operation must not begin another
transaction. Preserve the causal error if rollback or release itself fails,
and do not claim recovery after connection or whole-transaction failure.
Successful self-overwrite is not added to the contract.

The [catchable-interruption amendment](#catchable-interruption-amendment-2026-09-30)
selects the implemented interruption guarantee.

The Sent query record describes the last tracked Margin verb or inspection
call during construction, with its result entry matching full direct rendering.
Finite LIMIT, destination metadata, DDL, INSERT, ANALYZE, and savepoints do not
become retrospective entries in that global record. Computing an older result
must not contaminate a newer call's record. Audit remains independent of
execution, warnings, and errors; it is not a complete DBI execution ledger.

The implementation reconciles ADR 0016's result-boundary account, ADR 0018's
materialization mechanism, ADR 0020's explicit-execution account and policy
gates, and ADR 0027's audit wording, together with the glossary and affected
public references. This amendment records the accepted decision; the historical
investigation retains its original evidence and conclusions as dated.

[b-direct-evidence]: https://github.com/sayuks/marginplyr/blob/e6046acd2933d943aba71b81630287f8599262b1/investigation/sqlite-b-direct-2026-09-25/review/README.md

## `.env` summary output amendment (2026-09-28)

Issue #721 extends the direct SQLite result boundary to a public summary
column named `.env`, whether it is an ordinary summary output or the requested
Grouping set identifier. The boundary applies even when no declared type or
Margin order would otherwise require it. dbplyr's generated projections and
ordering expressions can refer to that column as a bare `.env` symbol, which
its SQL translator reads as the lexical pronoun. The direct query quotes those
generated column references while leaving caller summary expressions intact.

For direct materialization, dbplyr's `compute()` selects every output by bare
symbol before table creation, reaching the same pronoun collision. The SQLite
materializer renders the type anchor and gives it to `dbplyr::db_compute()`
for this output name, then uses the existing public-column insertion and
destination safety path. Construction remains lazy; the materialization work
occurs only when the caller invokes `compute()`.

## `.env` grouping-key amendment (2026-09-28)

Issue #722 applies the identifier-safe direct SQLite boundary to a source
column named `.env` when it is a fixed `.by` key or Grouping dimension. The
portable summary adapter copies source keys into private grouping columns.
dbplyr's generated projection of the source `.env` column can then resolve the
bare name as its lexical pronoun when SQL is rendered. Direct dbplyr grouping
on that name has the same limitation. Route every public `.env` summary result
column through the existing quoted-reference path, including keys as well as
summary outputs and requested identifiers. Leave caller summary expressions under
their ordinary lexical meaning. Construction still sends no data-read query;
the caller's `collect()` or `compute()` executes the result.

## SQL expansion payload amendment (2026-09-29)

Issue #730 applies quoted generated `.env` references to portable SQL
expansion on every dbplyr dialect. The source column is ordinary payload,
including in branches that omit a different Grouping dimension. Quoting is
applied at the result boundary, after projections and Margin order are built,
so the returned query and its Sent query record describe the same SQL.

DuckDB's `compute()` selects each result column through tidyselect before
materializing it; a generated `.env` symbol resolves to the pronoun there.
For a DuckDB expansion carrying that column, render the public query
and pass it to `dbplyr::db_compute()` with the caller's materialization options.
The query remains lazy until `collect()` or `compute()` is requested.

## SQL summary grouping-key amendment (2026-09-29)

Issue #731 extends the quoted-reference path to `.env` fixed keys and Grouping
dimensions in SQL Margin summaries. The native `GROUPING SETS` adapter places
generated key references in both its summary SELECT and its GROUP BY. Quote
those two references while leaving the caller's summary expressions under their
ordinary lexical meaning. The portable adapter continues to use the direct
result boundary. Construction retains ADR 0020's source-row policy; the caller
executes the result by collecting or materializing it.

## Catchable-interruption amendment (2026-09-30)

Issue #755 adopts restoration of package-owned SQLite materialization work on
a catchable R user interrupt before successful savepoint release. With a valid
connection, a surviving transaction, and successful cleanup, restore the prior
destination and release the owned savepoint before propagating interruption.
Preserve earlier caller work and leave the caller's outer transaction open.
Cover acquisition handoffs, destination mutations, final result preparation,
and cleanup; keep the materialization itself interruptible. Successful release
ends this recovery responsibility, committing only when no outer transaction
exists. An interrupt after that boundary does not reverse completed work.

Leaving interruption recovery to the caller is rejected; #755 owns the
evidence and rationale. Native statement
cancellation, backend-aborted transactions, invalid connections, failed cleanup,
timeouts, and process termination do not gain an unconditional recovery promise.
[ADR 0035](0035-preserve-competing-conditions-at-interruption.md) selects
competing-condition precedence and reporting details under #756, within its
available-handler boundary.

The implementation and public-contract publication are complete in #755.
[Acceptance evidence](../../investigation/sqlite-interruption-recovery-2026-09-30.md)
records the verified snapshots and limits. The [specification's interruption amendment](../specs/sqlite-b-direct.md#catchable-interruption-amendment-755)
owns the observable acceptance matrix and publication requirements.

## Boolean-word public names amendment (#826)

Extend the direct SQLite result boundary to public columns named `TRUE` or
`FALSE`, including case variants, even when no declared type or Margin order
otherwise requires it. Keep those aliases private in intermediate summary
queries and restore their public spelling only in the outermost result. Keep
source-column anchors and declared output types at that same boundary. Finite
collection appends its limit without introducing another public-name subquery.

SQLite also loses these names under `CREATE TABLE AS`. Materialize the empty
type anchor with private names, read its declared types, and replace it with a
table created from an explicit column list of the public names and those types.
No column is renamed: SQLite revalidates every view and trigger of the
destination's schema and of temp on `RENAME COLUMN`, `legacy_alter_table`
does not exempt it, and an unrelated view or trigger that no longer resolves
must not refuse this `compute()`, as for the table rename above (#1882). The
package creates the requested indexes on that table over the public columns,
naming each as dbplyr would from the table name and the columns' private
aliases.
When publication is delayed, the private table is created the same way
before the insert and is renamed and indexed afterwards. All these writes
remain inside the existing owned savepoint and introduce no construction-time
query or source-data read under ADR 0020.

### `sql()` fragments naming a Boolean-word column (#1971)

The alias rewrite reaches column references and not the text of a caller's
`sql()` fragment, which stays opaque. SQLite carries no Boolean-word name
through a derived relation, and the portable summary reads its input through
one, so a fragment naming such a column reads the Boolean literal or a string
above it. On a live SQLite input with a Boolean-word column no grouping set
holds, a summary whose `sql()` text names that word as an identifier, in any
ASCII case and outside a single-quoted literal, is refused at construction
with a Package condition. A grouping column read inside `sql()` stays left to
the database.

Rewriting identifiers inside the fragment was rejected: it makes the package a
parser of caller SQL, and an unquoted `TRUE` cannot be told from the Boolean
literal. On such an input a fragment that uses the literal itself is refused
too. Documenting the behaviour alone was rejected because the wrong value is
silent.

## Public composition and direct CTE execution (#1179, #1180)

`collapse()` consumes the public lazy graph, rather than the direct companion's
physical ordering columns. Boolean outputs remain privately named in the
collapsed SQL and regain their public aliases in an outer projection. Subsequent
verbs retain the existing derived-query alias repair; collapse adds no direct
type or Margin order guarantee.

Materializing a derived Boolean-named result uses the existing savepoint and
private-column creation path with a zero-row projection of that derived
query. It supplies no carried source anchor, declared types or Margin order.

Direct CTE execution keeps the source-column anchor and final public aliases
outside CTE lifting. Privately named inputs beneath the final projections may
use CTEs. Collection and the public query inserted by materialization share that
rendering boundary, retaining the existing direct types, order and destination
safety. Construction, collapse and rendering execute no query.

## Operand renders amendment (#1858)

The internal ordering columns appear in one render only: the top-level render
of a direct result. That is what `sql_render()`, `show_query()` and the Sent
query record show and what direct `collect()` runs. A render requested as an
operand of another statement is the public graph's. Three consumers have read
a sorted result as an operand: re-expansion (#976), `collapse()` (#1179), and
dbplyr's in-place `rows_append()` and `rows_insert()` (#1858), which embed
`sql_render(y, lvl = 1)` under `SELECT *` beside `colnames(y)`.

dbplyr signals an embedded render only through `sql_render()`'s `lvl`
argument, so a render with `lvl` above zero takes the public graph. No dbplyr
text makes `lvl` a contract for embedding; a test of both in-place verbs fails
if they stop passing it. That path promises neither the inserted row order nor
the declared types, which the target table owns. It adds no query under ADR
0020. A `rows_*()` method is not an alternative, because those verbs dispatch
on `x`.
