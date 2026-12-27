# Compute Parent shares as a contextual summary

`share_of_parent()` will be an exported Contextual helper used only inside
`summarize_with_margins()`. It will take one previously defined, named numeric
scalar summary and return its ratio to the corresponding value in the
immediately less detailed grouping set. It will be supported only when
`.grouping` is a `rollup()`, including rollups with composite dimensions.
Fixed `.by` columns partition the calculation.

Calling `share_of_parent()` directly, from an ordinary `dplyr::summarise()`,
or from `dplyr::mutate()` is an error. The error will explain that the helper
requires the Grouping plan and staged Margin result owned by
`summarize_with_margins()`, and will point callers to a following
`dplyr::mutate()` when they intend to derive a value from an existing Parent
share.

## Decision

The root row has a Parent share of `1`. A missing numerator, zero denominator,
or missing denominator produces `NA_real_`; every other result is an
unclamped double. When duplicate grouping-set occurrences are retained, they
remain separate result rows but are skipped while finding the next strictly
less detailed parent set.

An eligible source is one scalar integer or double per grouping row, including
the corresponding integer, floating-point, and decimal numeric types on lazy
database backends. The result is always cast to a double, including ratios
whose source is an integer count. Logical, complex, date-time, duration,
character, factor, list, data-frame, and other semantic classes are not
implicitly converted. When the summary-result type is available from the
backend's existing metadata seam, a type error identifies the Parent share
output, the source summary, and its detected type; callers make any
intentional numeric conversion in the ordinary summary.

Scalar means exactly one value for each grouping row. A zero-length or
multi-value result is not eligible because it creates missing or multiple
rows within one grouping-set key and leaves no key for matching each child
statistic to the corresponding parent statistic. Multiple statistics are
defined as separate scalar summary columns and receive separate
`share_of_parent()` calls.

General dbplyr backends cannot reliably report an arbitrary summary
expression's result type without executing or probing the staged query.
marginplyr will not issue an additional schema query or implicitly collect
the result solely to improve this error. It will preserve laziness, generate
an explicit double cast and division, and allow an incompatible type to fail
with the database's error when the query is executed. Syntax, source-name,
dependency, and `across()` validation remains local and targeted on every
backend.

The same laziness boundary applies to cardinality that cannot be determined
statically. Backends with an available materialized result report a targeted
error naming the Parent share and source summary. A general lazy SQL query is
not executed early solely to prove scalar cardinality and may therefore fail
when the query is executed.

The portable value contract covers finite numbers, R missing values, SQL
`NULL`, and zero denominators. Local `NaN` is treated as missing. Infinite
values and database-specific `NaN` representations are outside the
cross-backend value guarantee because supported fallback SQL dialects do not
share a portable finite-value predicate or representation. The operation does
not collect a lazy result to validate them. Callers that can produce
non-finite summaries normalize them explicitly in the ordinary summary using
operations supported by their backend.

Parent-share calculation never synthesizes result rows. On an empty input
without fixed `.by` groups, the existing Margin-summary contract produces the
root grand-total row only; its Parent share is `1` even when the source
summary is zero or missing. On an empty input with `.by`, no fixed group
exists, so the result has zero rows and the Parent share column has the
declared double type. Missing detail or subtotal rows are not completed.

The source summary must precede the helper call. Its argument must be the bare
name of that ordinary summary; an aggregate expression, calculated expression,
string, or name that has not yet been defined is an error. When an ordinary
summary has the same name as a source-data column, the helper refers to the
preceding summary output, not the source-data column.

An eligible ordinary summary is either a top-level explicitly named summary
or a statically named column produced by a preceding `across()`. A named
`across()` is neither: dplyr packs its outputs into one data-frame-valued
column under that name, so the name stands for the pack rather than for one of
the columns in it, and the error says to drop the name instead of adding one.
A column expanded from an unnamed data-frame-valued summary is not eligible,
although such summaries otherwise retain their existing Margin-summary
behavior. The expanded column's provenance, type, and expression position are
not consistently available for static dependency validation across local and
lazy backends. The error shows how to rewrite it as top-level named summaries
or a preceding `across()`.

The eligible source name must be defined exactly once in the call before the
Parent share expression. Redefining a summary name makes its provenance and
dependency order backend-sensitive, even when local dplyr can evaluate it.
Such a name is not eligible as a Parent-share source. The error identifies the
duplicate source name and Parent-share output and recommends combining the
calculation into one uniquely named ordinary summary.

The eligible source expression must also be self-contained: it may aggregate
source-data columns, but it may not refer to another summary alias created
earlier in the same call. Although local dplyr can evaluate some sequential
summary aliases, many database backends cannot reuse an alias in the same
`SELECT`. This restriction applies only when a summary is used as a
Parent-share source; it does not redefine the package's general summary
expression contract. The error identifies the Parent share, its source, and
the earlier alias dependency, and recommends combining the calculation into
one ordinary summary expression.

Whether a source refers to an earlier alias is decided without running it,
and a shape the analysis cannot decide is refused (#130). A function literal
that freely references an earlier alias `X` reads `X` unless `X` stays bound
in the literal's defining scope for the literal's whole lifetime (#1676). A
literal created where `X` is unbound therefore reads `X` whether or not it is
ever called. A literal captures `X` when it is written in a scope, or in a
scope nested inside it, and resolves `X` to that scope's binding; removing
`X` from that scope reads `X` at the point of removal, again whether or not
the closure is ever called. A removal whose names or target environment the
analysis cannot read counts as removing every captured name, and replacing a
closure's enclosure through `environment<-` or `parent.env<-` with an
environment not proven to bind a captured name counts as removing that name.
A caller frame or evaluation environment the analysis cannot place on a frame
it walks, such as one counted past the frame `local()` or `eval()` evaluates
in, is unreadable in the same way: a removal aimed at it may remove its names
from any walked frame, and code evaluated in it reads an earlier alias from
the data mask whatever local binding shadows that name (#1679). A removal's
target is placed on a walked frame where the analysis can follow it there:
`rlang::caller_env()` as `parent.frame()` is placed, `parent.env()` of a placed
frame as its enclosing walked frame, and a local holding such an environment.
Any other target that is not an existing environment, such as a formal, is one
it cannot place, and is not taken to be the current frame (#1688). `with()`,
`rlang::with_env()`, `rlang::inject()` and `eval.parent()` place the
environment they evaluate in as `eval()` places its own; to `with()` and
`rlang::with_env()`, an argument the analysis cannot read as a data value
counts as that environment (#1684), and to `eval.parent()` a depth other than
a literal one is unplaceable (#1808).
A removal a literal's body makes from the frame that calls it, directly or
through any evaluator placed as `eval()` is, is attributed where the literal
is created, since from then it may be called from any frame: each name it
requests, or every name when the analysis cannot read them, may be removed
from any frame the analysis walks for the rest of the walk, so a later binding
of that name still reads the earlier alias (#1683). This adds to the removal a
call to the literal by name places where that call puts it, and does not
replace it. A literal invoked where it is written is held by no value, so its
removal takes effect where that call places it.
A body or default that `body<-` or `formals<-` writes is read where it is
written, as a literal is where it is created (#1682). A written value the
analysis cannot read counts there as a possible read of every name the closure
can reach, whether or not the closure is later called (#1687). Soundness
therefore never depends on knowing which closure a value holds: tracking
closures through calls only lets more sources be accepted. The same reading
decides when an ordinary summary uses an earlier share. The walk
reads the names a source writes in the same way on every backend. On a dtplyr
input no summary reads an earlier one, so a name it finds there is the caller's
variable or a column; the source is refused all the same, and renaming the
variable or the earlier summary avoids it (#2181).

A direct call must have an explicit output name distinct from its source
summary. `across()` is supported when its selection resolves to preceding
ordinary summaries. It must supply `.names` explicitly, and the resulting
names must be distinct:

```r
summarize_with_margins(
  across(c(revenue, units), sum),
  across(
    c(revenue, units),
    share_of_parent,
    .names = "{.col}_share"
  ),
  .grouping = rollup(region, store, product)
)
```

For an `across()` whose function is `share_of_parent`, `.cols` is evaluated
against only the ordinary summaries defined before that expression. Source
columns, fixed and variable grouping keys, and previously created Parent
shares are not in that selection context. Name-based tidyselect helpers such
as `ends_with()` and `everything()` therefore select only eligible ordinary
summaries. Explicitly requesting an ineligible or unknown column produces a
targeted error.

Only name-based tidyselect is accepted in this context. Direct names, ranges
and Boolean combinations, positive and negative selections, `all_of()`,
`any_of()`, `everything()`, and name-pattern helpers are supported.
Type- or value-predicate selection such as `where(is.numeric)` is rejected
because arbitrary summary-result prototypes are not reliably available before
executing every lazy backend. The error recommends an explicit name-based
selection.

The `.fns` argument must be the bare helper `share_of_parent` or its explicit
namespace-qualified form `marginplyr::share_of_parent`. Formulas, anonymous
functions, and function lists are not accepted, even when a list contains
only this helper. In particular, one `across()` cannot combine an ordinary
aggregate and `share_of_parent()` in a function list. Those forms conceal the
helper from the expression planner or make the dependency between the
ordinary summary and the later Parent share ambiguous. Callers instead use
two ordered `across()` expressions and control the Parent share names with
`.names`.

No additional arguments are accepted for the Parent-share function in
`across()`. Missing-value handling belongs to the preceding ordinary
aggregate. `.unpack` may be omitted or explicitly `FALSE`; `TRUE` is rejected
because each Parent share is already one scalar double column. An error names
each unsupported argument and shows the plain direct-function form.

Requiring `.names` avoids the ordinary `across()` default `{.col}`, which
would overwrite each source summary. The package does not silently add a
`_share` suffix because that would introduce a contextual naming convention
that differs from `across()`. Empty names, duplicate generated names, and
collisions with fixed or variable grouping keys, ordinary summaries, `.id`,
or other Parent shares are detected before query execution and reported with
the conflicting name.

The initial interface accepts `share_of_parent()` only as the complete
right-hand side of a named summary or as the function supplied directly to
`across()`. It does not accept arithmetic, conditionals, anonymous functions,
or other calls wrapped around the helper:

```r
# Supported
revenue_share = share_of_parent(revenue)

# Not supported
revenue_percent = 100 * share_of_parent(revenue)
revenue_share = share_of_parent(sum(revenue))
revenue_share = share_of_parent(revenue + tax)
revenue_share = share_of_parent("revenue")
```

```r
# Not a Parent-share source
summarize_with_margins(
  sales,
  tibble::tibble(
    revenue_total = sum(revenue),
    units_total = sum(units)
  ),
  revenue_share = share_of_parent(revenue_total),
  .grouping = rollup(region, store)
)
```

A later summary expression cannot refer to a Parent share created earlier in
the same `summarize_with_margins()` call, and a Parent share cannot be the
source of another `share_of_parent()` call. Parent shares are calculated after
ordinary summaries, so permitting those expressions would require another
ordered expression stage and would differ from ordinary dbplyr summary-alias
rules. Callers will use a following `mutate()` for scaling, rounding,
formatting, conditionals, and other derived values.

An independent ordinary summary may appear after a Parent share expression.
The implementation may evaluate all ordinary summaries in its first query
stage, but dependency validation follows the expressions' written order: a
Parent share can reference only an eligible ordinary summary written before
it. Final columns retain the user's expression order, including the expansion
position of an `across()` call; internal query staging does not reorder the
public result.

The helper is not available for `grouping_sets()`, `cube()`, or
`grouping_spec()`, because those specifications do not define one unambiguous
parent chain. It does not accept a subtotal-display option: every non-root row
uses its immediate parent.

## Execution consequence

Parent shares cannot be evaluated by an ordinary summary expression because
the denominator belongs to another grouping-set row. The executor will first
materialize the ordinary Margin summaries, then calculate all requested
Parent shares together using one shared parent mapping. This staging also
avoids relying on backend-specific support for referring to a summary alias
from the same `summarise()` call.

The staged calculation must preserve lazy execution and backend-independent
results. Internal grouping-set metadata, rather than displayed Margin labels,
will identify levels and parent rows. Genuine missing grouping values and
Margin labels therefore cannot be confused while matching parents.

Parent lookup uses missing-safe key identity. Missing values in fixed `.by`
columns belong to one fixed partition, and missing values in included
grouping dimensions match the corresponding missing-valued parent key.
Implementations must not rely on ordinary SQL `NULL = NULL`, nor use a
displayed Margin label as a join key. Internal grouping metadata distinguishes
a dimension omitted for a margin from an included dimension whose source
value is missing. Local, live DuckDB, and portable-fallback tests cover both
fixed and variable missing keys.

Validation will identify the unsupported output expression and the Parent
share column it references. Errors will state the supported replacement
rather than exposing the internal staging:

```text
`share_of_parent()` can only be used inside
`summarize_with_margins()`.
```

```text
`revenue_percent` can't use Parent share `revenue_share`
inside the same `summarize_with_margins()` call.
Create it in a following `dplyr::mutate()`.
```

```text
`revenue_percent` must call `share_of_parent()` directly.
Create scaled, rounded, conditional, or formatted values in a
following `dplyr::mutate()`.
```

```text
`revenue_share` must give `share_of_parent()` the bare name of a
previously defined ordinary summary.
```

```text
`revenue_share` can't use `revenue_total` because it was expanded from
a data-frame-valued summary.
Define `revenue_total` as a top-level named summary or with a preceding
`across()`.
```

```text
`revenue_share` can't use `revenue_total` because that summary name is
defined more than once.
Define it once with a complete ordinary summary expression before
calling `share_of_parent(revenue_total)`.
```

```text
`net_share` can't use ordinary summary `net` because it depends on
earlier summary `gross`.
Make `net` a self-contained ordinary summary, for example by combining
the aggregate expressions.
```

```text
`flag_share` can't use ordinary summary `flag_total` because it has
type <logical>; `share_of_parent()` requires a numeric scalar summary.
Convert it explicitly in the ordinary summary.
```

```text
`quantile_share` can't use ordinary summary `revenue_quantile`
because it returns more than one value per grouping row.
Create separate scalar summary columns and calculate a Parent share
for each one.
```

```text
`revenue` can't be selected for `share_of_parent()` because it is not
a previously defined ordinary summary.
```

```text
`share_of_parent()` must be supplied directly as `.fns`.
Use a separate `across(..., share_of_parent, .names = ...)`
after the ordinary summaries.
```

```text
`na.rm` can't be supplied to `share_of_parent()` through `across()`.
Handle missing values in the preceding ordinary summary.
```

```text
`.unpack = TRUE` can't be used with `share_of_parent()` because it
returns one double column per selected summary.
```

```text
`.names` is required when `across()` uses `share_of_parent()`.
Choose names that do not overwrite the source summaries, for example
`.names = "{.col}_share"`.
```

```text
`where()` can't be used to select summaries for `share_of_parent()`
because summary-result types are not portable before lazy execution.
Select previously defined summaries by name, for example with
`all_of()`.
```

The helper reference will document the direct-call grammar, numeric,
missing-value, and non-finite portability rules, root behavior, duplicate-set
behavior, empty-input behavior, expression and output ordering, and the
restriction to `rollup()`. Its edge-case table will distinguish an empty
ungrouped input from an empty input partitioned by `.by`, and will state that
the helper does not perform key completion. It will also show a missing fixed
key and a missing included dimension reaching their correct parents without
being confused with a Margin label.

The numeric-source section will define scalar cardinality, reject zero-length
and multi-value summaries with a quantile example, and show separate scalar
summary columns as the supported replacement.

The direct-call section will distinguish eligible top-level and `across()`
summaries from data-frame-valued summaries, define the latter in plain
language, include `.data` explicitly in every non-pipe example, and show the
supported rewrite next to the rejection. It will also explain that a
Parent-share source name must be unique within the call and show how to
combine an overwritten calculation into one ordinary summary expression. It
will define the self-contained-source rule, explain the SQL alias portability
reason, and show the combined-expression rewrite.

Its `across()` section is a required constraints section, not only an example.
It will:

- show the two ordered `across()` expressions;
- define the preceding-ordinary-summary-only selection context;
- enumerate supported name-based tidyselect forms, including negative
  selection and `all_of()`/`any_of()`;
- reject `where()` and other type- or value-predicate selectors, explain the
  lazy-type limitation, and show an explicit-name rewrite;
- list the bare and namespace-qualified direct `.fns` forms;
- reject formulas, anonymous functions, and function lists;
- explain why aggregation and Parent share cannot share one function list;
- reject additional function arguments and direct missing-value handling;
- allow only omitted or false `.unpack`;
- require an explicit `.names`;
- enumerate empty, duplicate, grouping-key, ordinary-summary, `.id`, and
  Parent-share name collisions; and
- give a supported replacement next to every rejected form.

The `summarize_with_margins()` reference and Get Started guide will show one
direct call, one `across()` call, and one post-summary `mutate()` example.
The summary reference's empty-input section will include the Parent share
column and its type for both fixed-key cases.
The grouping-identity article will explain that Parent lookup uses internal
grouping set identity and bits rather than displayed Margin labels, and link
back to the helper's full value and expression contract.
Database documentation will explain that the ordinary summaries and Parent
shares are separate lazy query stages without requiring callers to understand
their join implementation. It will also distinguish the guaranteed
finite/`NULL`/zero behavior from backend-native `NaN` and infinity semantics.
It will state that general dbplyr sources remain lazy and receive no extra
schema or cardinality probe, so an incompatible summary-result type or
non-scalar result may surface as a database error at execution even though all
statically detectable helper errors are targeted before execution.

## Amendment: where each backend proves the source contract

This decision divides backends into ones whose summary-result type and
cardinality are available before execution and ones whose are not, and it
assumed every backend falls on one side or the other of that line. Two do not,
and the implementation settled both. The value contract above is unchanged;
only where each backend enforces it is amended.

**Arrow rejects Parent shares entirely.** Arrow's schema seam can reject some
semantic types but cannot prove scalar cardinality, and the mechanisms that
would run validation inside the query — native UDFs, batch hooks, query
wrappers — either erase the Package condition class and the caller's call or
are not preserved by query-rebuilding verbs. Both alternatives to rejecting
were therefore unavailable: enforcing the contract weakly would let an
ineligible source through, and enforcing it by collecting would collect behind
the caller's back. A Parent-share request on an Arrow backend raises a Package
condition before ordinary summaries are staged, so no Arrow query is
constructed. Ordinary Arrow Margin summaries, expansions, and nesting are
unaffected. ADR 0005 records why that admission point is allowed to run after
the typed metadata snapshot.

**dtplyr validates at explicit execution.** dtplyr has no materialized result
to inspect while the query is built, but unlike a general SQL backend it
translates R expressions, so the check can be placed inside the ordinary
summary rather than beside it. Each referenced source summary is wrapped in a
validator that becomes part of the translated data.table expression and runs
only when the caller collects. It costs no validation-only query, keeps the
result a native lazy step, and raises the same Package condition — including
`marginplyr_share_cardinality_error` for a non-scalar source — naming the
Parent share, the source summary, and the original public call. An invalid
source therefore fails at collection rather than emitting a wrong row.

Local execution uses the same wrapper for the same reason: validating inside
the ordinary summary is what removes the full input rescan per grouping set
that a separate cardinality query would need. General dbplyr keeps the
relaxation this decision already granted it: no extra schema or cardinality
query, no implicit collection, and an incompatible type or non-scalar result
surfacing as a database condition at execution.

## Amendment: the eligible-type rule holds on every backend

The relaxation granted to general dbplyr above was written as a statement
about cost — no extra query — but it was read by callers as a statement about
the contract, and it was not one. Because the type rule was reached only from
the local adapter, which sources a call rejected became a property of the
dialect: DuckDB raised its own error naming the internal denominator column
`..marginplyr_share_value_1`, while SQLite silently returned an all-missing
share column carrying the grand total's own-denominator `1`, which reads as
100% (#106). Two backends disagreeing about whether a call is valid is not a
relaxation; it is the absence of a rule.

The eligible-type rule is therefore enforced on every backend, and no backend
calculates a share from a source shown to be ineligible. A general dbplyr
backend evaluates the source summary in the database, so the only thing that
can report its type is a value the database returns: when a share is
requested, marginplyr collects the planned ordinary summaries over a single
input row and rejects an ineligible source before returning the query. This
amends the "no additional query" half of the decision above, deliberately: one
read bounded in rows requested and returned buys the same rejection everywhere,
and the alternative was a contract that no two dialects agreed on. The staged
query itself is still not executed, `show_query()` still runs nothing, and no
further query is issued to improve an error.

What a read of one row cannot answer, it does not answer. A summary whose
sampled value is missing carries no type in a dialect that types values rather
than columns, and a summary the database refuses is left to the database, whose
own diagnostic at collection is the useful one; neither is treated as evidence
of an ineligible source. Cardinality is unamended and remains a local and
dtplyr rule: a SQL aggregate returns one value per grouping row by
construction, so the sample has nothing to disprove.

## Considered options

`rollup_share()` was rejected because it names the input structure rather than
the result's meaning. A `.subtotals = "one"` mode was rejected because forcing
subtotal rows to `1` is a presentation rule and obscures the immediate-parent
definition, especially in rollups with three or more dimensions.

A post-summary `add_rollup_share()` verb was rejected because the Grouping
plan and parent mapping are already available inside the Margin operation.
Allowing `cube()` or arbitrary grouping sets was deferred until an explicit
parent-selection model exists. That deferral is about selecting a parent, and
[ADR 0017](0017-calculate-total-shares-against-the-grand-total-set.md) records
why it does not reach a denominator that is not selected: `share_of_total()`
accepts any plan containing a Grand total set, while this restriction on
`share_of_parent()` still stands.

A denominator at a *named ancestor level* — what fraction of its region a
channel row is, in `rollup(region, store, channel)` — was rejected (#375), and
that deferral does not reach it either. ADR 0017's route is that a Grand total
set is not selected at all; this one is selected, by the caller, and a rollup's
parent chain is a total order, so the set two levels up is as unambiguous as
the immediate parent. There is nothing for a selection model to decide, and
refusing an ancestor denominator on parent ambiguity would copy a restriction
for a reason that does not apply to it.

It is refused because the value is already reachable, by the placement rule
ADR 0017 states in the other direction. A caller who wants a cross-partition
denominator moves that column out of `.by`; a caller who wants an ancestor
denominator moves it in. `.by = region` with
`.grouping = rollup(store, channel)` gives every row its share of its region
through `share_of_total()`, with no join and no key of the caller's own.
Placement is what chooses a denominator, and this is that lever run the other
way rather than a workaround for a missing helper.

What the placement costs is the rows above the ancestor: `region` becomes a
fixed key, so no set of the plan pools regions and the result loses its
all-regions row. A share against an ancestor level together with the rows
above it is therefore the residue, and it is a documented join rather than an
API. *Show each row as a percent of a level further up* in the recipes guide
owns what that join has to get right.

Naming the ancestor would also have to be an argument, and this decision
refuses additional arguments to the helper in `across()`, so the form would be
unavailable in the grammar column-wise shares are written in. That is a reason
not to prefer an argument over some other spelling; it is not why an ancestor
denominator is refused. The placement rule is.

A *scope wider than one call* for `.check_share_source` -- an option, a
connection attribute, or a `local_*()` helper recording the caller's assertion
once -- was rejected (#389).
[ADR 0027](0027-record-the-sql-marginplyr-sends.md) refuses the option form
already, by the distinction it draws between what decides whether a query is
sent and what decides whether a record is kept. What the other two vehicles
need, and what per-call rests on, is where the assertion has to be readable.
Where the dialect converts, `.check_share_source = FALSE` produces numbers from
values nothing has checked, and the call that produced them is the only place
that fact can be read. An option makes it a property of the session, a
connection attribute a property of an object built elsewhere, and a `local_*()`
helper a property of a frame that need not be the one the call is written in;
under all three, a reader with the call in front of them cannot tell a share
the rule was applied to from one it was not. A connection attribute is refused
for a further reason of its own: the connection is not marginplyr's object, and
recording marginplyr's meaning on it writes this package's state onto something
the caller built with DBI and shares with every other package reading that
connection.

The objection recorded beside `share_dialect_verdicts` does not transfer, and
the analogy runs the other way. That objection is that a *wrong* fact recorded
once governs every later connection carrying that dialect, and what answers it
is asking again, which [ADR 0020](0020-ask-before-reading-a-lazy-input.md)
confines to the attempt that went unanswered -- the case that could be wrong.
Asking again is available because the question is put to the dialect. Nothing
puts the question again to the caller: the only thing the package can do with
an assertion it declines to reuse is refuse the share, which is what the caller
opted out of. A measured answer, meanwhile, is keyed on the dialect class and
so is reused by every connection carrying that dialect for the rest of the
session, where a connection attribute would be keyed on one connection --
narrower than the scope the package already grants that measured fact. Nor is
the scope decided by the strength of the evidence behind the assertion:
strength decides whether to accept an assertion at all, and this one is
accepted. It is decided by where the consequence has to be visible.

None of this reaches what a caller writes in their own code. A wrapper of their
own that fixes the argument carries the same invisibility, and that is theirs
to weigh; what is refused here is the invisibility marginplyr's API would
impose on every caller.

*Per-share granularity*, so that a caller vouches for one share's source and
keeps the rule on another (#389), was rejected because nothing could act on it.
The argument reaches one checker, `check_dialect_share_sources()`, which every
dbplyr kind routes to; the local and dtplyr checkers take it and ignore it, the
rule being applied on their backends already. There, `FALSE` returns before the
dialect is asked anything, and where the dialect refuses, the database applies
the rule itself whatever the argument said. Where the dialect converts or could
not be asked, nothing is known about any individual source: the verdict is the
dialect's, and it is the same verdict for every source in the call. A per-share
opt-out would vouch for one source and leave the other refused, and a refused
source stops the call, so it reaches no result `.check_share_source = TRUE`
does not already reach and differs only in the diagnostic. What `FALSE` gives
up on such a dialect is the refusal and not a check, the rule being applied to
no source there whatever the argument says.

Calculating the vouched share and returning the other as `NA` is what per-share
granularity would have to mean to reach a result of its own, and it is rejected
as a decision of its own rather than as this one's granularity: the refusal
states that marginplyr will not produce a number nothing has checked, and an
`NA` in its place discards that statement into a value that reads like missing
data.

*`with()` on an unreadable argument as a data value*, so that
`with(dd, sum(prior))` on a data frame `dd` keeps reading the local `prior`, is
rejected (#1684). `eval()` already counts such an argument as an environment
it cannot place, and refuses the same read through `eval(quote(sum(prior)),
dd)`; reading it as data for `with()` alone would accept a removal through a
formal holding `environment()`. The cost is confined to a read or removal of a
local binding that shadows an earlier alias.

*Re-arming a caller removal only where the literal can escape*, so that
`r(); prior <- 2; sum(prior)` stays shareable after a by-name call, is rejected
(#1683). Whether a later call reaches the literal through a value is the
question the walk does not follow functions held as values to answer (#1652),
so the possible removal stays for the rest of the walk.

## Amendment: the eligible-type rule is established without reading a row

The decision above stands: the eligible-type rule is enforced on every backend,
and no backend calculates a share from a source shown to be ineligible. What is
withdrawn is the read that established it and the reasoning that admitted the
read.

"One read bounded in rows requested and returned" was offered as a cost
argument and is not one.
`investigation/query-cost-across-lazy-backends.md` records that a `LIMIT` does
not reduce the bytes BigQuery bills for a non-clustered table, that a one-row
query starting a Snowflake warehouse costs a minute of credits, that every read
on Aurora Standard is a billable I/O request, and that Athena bills a failed
query like a successful one — and the read was wrapped in a handler that
discards its error, so a query the caller pays for could produce nothing at
all. ADR 0020 replaces the reasoning with a rule that does not price backends.

The read also did not establish what it was taken to establish.
`investigation/share-source-eligibility-on-coercing-dialects.md` measures
`sum(<text column>)` returning a genuine `0` on RSQLite where DuckDB raises, so
the eligible-type rule receives an eligible type for an ineligible source and
accepts it; `share_of_total()` over such a source reproduces #106's own symptom
on the dialect #106 was filed about. A read of one row cannot answer the
question on a dialect that converts, and on a dialect that refuses, the
database's own refusal already answers it.

Eligibility is therefore established without reading a row of the caller's
data. Where the backend evaluates the summary and refuses an ineligible one,
that refusal is the answer and reaches the caller as the database's diagnostic
at collection. Where the dialect converts instead of refusing, no answer is
available and the share is refused rather than calculated —
`.check_share_source = FALSE` calculates it anyway. Which case a dialect is in
is measured by at most two queries that reference none of the caller's tables —
a probe, and a control sent only when the probe is rejected, so that a dialect
which refuses is told apart from one whose scaffolding or connection failed —
asked once per dialect that answers and asked again where the question could
not be answered, for the reasons ADR 0020 states; and the internal denominator
column is named after the
summary to rewrite, so that a database's own diagnostic names something the
caller wrote rather than an internal identifier alone, which
was #106's DuckDB half.

## Amendment (2026-09-23): Parent matching retains typed grouping keys

The staged Grouping set identifier selects the Parent occurrence, but it does
not identify a row within that occurrence. Parent matching also needs the
original typed values of the included grouping dimensions. A displayed Margin
label can convert distinct values to the same text, so it cannot supply that
identity even when the Grouping set identifier is retained (#600).

The summary adapters retain private copies of the typed dimension keys before
applying display labels. Parent mapping and its missing-safe join use those
copies, alongside fixed partition keys and the staged occurrence identifier.
They are discarded after shares are calculated. This applies to local,
dtplyr, native SQL, and portable SQL results without reading the lazy input.

## Amendment (2026-10-01): Parent matching preserves database equivalence

Retaining the typed value also means retaining the database's comparison
relation. Distinct stored strings can belong to one Parent group under SQLite
`NOCASE` or `RTRIM`; their retained spellings must match that group's denominator
(#767).

SQL Parent joins compare the retained columns directly, with occurrence
predicates deciding which dimensions constrain each child. They do not derive
conditional key values with `CASE`, which discards SQLite column collation.
The portable summary's zero-row anchor projects private Parent keys from their
source columns as well, so its first SELECT preserves that comparison relation.
Non-SQL adapters keep their missing-key representation. Fixed keys and missing
included values retain missing-safe matching.

This adds no query or collation API. The equivalence is that of the input the
caller supplies, including any expressions they applied before the Margin
operation; it promises no collation retention for later regrouping of a
materialized result.

## Amendment (#1442): direct SQL UNNEST checks source cardinality

DuckDB and PostgreSQL can return zero or several rows per group when a
set-returning expression accompanies an aggregate in the same projection.
For a direct SQL share source with a recognized, single-argument top-level
`UNNEST()`, both summary adapters check the array inside the result query.
They require one element before the projection expands it. A check on the
projected rows would miss a group eliminated by an empty array.

The array retains its type and is evaluated once per grouping row. The
database raises a cardinality error at caller-requested execution. The
construction-time read boundary remains ADR 0020's, and the check applies to
both Parent and Total shares independently of the dialect's type check.

## Amendment (#1845): the walk reads the callees it knows, and that set is open

The dependency walk finds a read of an earlier share's name where the name is
written, and where it is handed to a callee the walk knows by name: the base
and rlang evaluators and lookups, `do.call()` and its rlang and purrr
counterparts, a literal glue template, and the others #1807 to #1833 added one
at a time. A callee it knows, given a value it cannot read, counts as a
possible read and is refused. A callee it does not know is ordinary code.

`investigation/family-sweeps-2026-11-28.md` measured what that leaves on a
local data frame: thirteen calls across cli, glue, purrr, tibble and tidyr,
handed the name as text or as held language, returned a value calculated from
an input column of the share's name. Any package can export an evaluator, so
naming those callees does not end the family, and a further one is not a
finding of its own. What ends it is binding the name (#1845).

On a local data frame the share's dot position holds a marker, a one-element
list holding a token no other value is identical to, bound under the share's
public name from that position on; the column takes its internal alias once
the branch is evaluated. A later summary reading the name through any callee therefore reads the
marker, never an input column of that name nor a binding of the caller's.
Two rules finish the contract:

- An ordinary summary whose value holds a share's token, at any depth of its
  list structure, is refused with the earlier-share condition the walk raises
  for the written read.
- A value made from the token without holding it, such as the text a template
  renders for it, is not a number and is left.

Both rules, and the name conflict an ordinary summary creating a share's name
was before, are applied to each ordinary summary as it is evaluated: a frame
it returns, or the names a top-level `across()` builds. The result alone
cannot apply them, because dplyr replaces a same-named column where it stands,
so a later frame re-emitting the token under the share's name leaves the
binding's own column. The result is checked afterwards for what no evaluated
summary reported: a binding column not holding the token is the name
conflict, and any other column holding a token is the earlier-share use. The walk stays as it is. It is what gives the written spellings their condition before anything
is evaluated, and it no longer has to be complete for the result to be right.
A `dtplyr` input has no marker and needs none: there the same reads end in
"object not found" or a Package refusal.
