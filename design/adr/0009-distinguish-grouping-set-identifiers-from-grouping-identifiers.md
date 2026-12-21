# Distinguish Grouping set identifiers from Grouping identifiers

Margin verbs will use `.id` to add a one-based Grouping set identifier for
each grouping-set occurrence in Grouping plan order, while `grouping_id()`
will remain a contextual summary helper that encodes absent dimensions as a
SQL-compatible bit mask and `grouping_bit()` will remain its single-dimension
counterpart. The concepts are deliberately distinct: a set identifier is
stable only within one ordered plan and distinguishes duplicate occurrences,
whereas a Grouping identifier is stable for one chosen absence pattern and
may be non-consecutive. When `.id` must distinguish duplicate sets retained
with `.duplicates = "keep"`, a native summary may use the portable
`UNION ALL` adapter so every backend preserves the same identifier semantics.

`inspect_grouping()` always exposes this occurrence number in a column named
`set_id`. Given the same resolved `.by`, `.grouping`, and `.duplicates`,
`inspect_grouping()$set_id` is exactly the value produced by a Margin verb
whose `.id` names an output column. The caller may choose any non-conflicting
`.id` column name without changing its values.

This correspondence lets callers inspect which occurrence an output row came
from and is part of the comparison documentation for `.id`,
`inspect_grouping()`, `grouping_bit()`, and `grouping_id()`. It does not make
`set_id` a durable identifier across differently ordered or deduplicated
Grouping plans, nor a business key for joining otherwise unrelated results.

The rows returned by `inspect_grouping()` are guaranteed to be in Grouping
plan order, so `set_id` increases from `1L`. Margin-operation result rows have
no implicit order after removal of `.sort`: `.id` records plan occurrence but
does not promise that the physical rows arrive in `.id` or key order. Callers
use an explicit `dplyr::arrange()` when presentation order matters.

Documentation will include a dedicated `vignettes/grouping_identity.qmd`
article, linked from Get Started and the relevant function references. It
will compare `.id`, `inspect_grouping()$set_id`, `grouping_bit()`, and
`grouping_id()` in one table; show why a two-dimension rollup has identifiers
`0`, `1`, and `3` but not `2`; contrast the cube's `0`, `1`, `2`, and `3`;
and distinguish plan identity from Margin labels and physical row order. Each
function reference will retain a compact comparison and link to the complete
article rather than relying on the article alone.

## Amendment: the comparison table lives in the reference, not the article

The two sentences above place the single comparison table in the
`grouping_identity` article and give each function reference a compact copy of
it. That placement is superseded. Function references are the canonical
user-facing contract, and a shared reference section is inherited from one
canonical home rather than copied, so the table now lives only in the
`grouping_bit()` reference; `summarize_with_margins()`, `inspect_grouping()`,
`grouping_set()`, and the `grouping_identity` article carry prose plus a
cross-link to it. `tests/testthat/test-documentation.R` asserts that it has
exactly one home.

The distinction this ADR decides is unaffected. A Grouping set identifier is
stable only within one ordered Grouping plan and separates duplicate
occurrences; a Grouping identifier is stable for one absence pattern and may be
non-consecutive. Only where that comparison is written down has changed, and
the article still exists and still explains the concepts — it links to the
table instead of holding it.

## Amendment: row order is unspecified by default, not always

One sentence above reads "Margin-operation result rows have no implicit order
after removal of `.sort`". `.sort` exists again under ADR 0018, so that
sentence now holds only as a default: result rows have no implicit order
unless the caller asks for a Margin order, and callers still use an explicit
`dplyr::arrange()` otherwise.

What this ADR decides about `.id` is unchanged. `.id` still records which
plan occurrence a row came from and still promises nothing about physical row
order — a Margin order is produced by finalization from the Grouping plan's
structure, not by `.id`, and `.id` is neither required for it nor implied by
it. The two do meet in one place: when `.id` names a column, that column is
the Margin order's final tiebreaker, so duplicate occurrences retained under
`.duplicates = "keep"` come out adjacent and in plan order. That is a
property of the ordering, not a new guarantee about the identifier, which
remains stable only within one ordered plan.

`inspect_grouping()`'s guaranteed Grouping-plan order is likewise unchanged,
and is still not the same thing as a Margin order.

## Amendment: the second correspondence, between a bare `grouping_id()` and `inspect_grouping()$grouping_id`

This ADR fixes one correspondence: given the same resolved `.by`,
`.grouping`, and `.duplicates`, `inspect_grouping()$set_id` is exactly the
value a Margin verb's `.id` produces. `grouping_id()` had no counterpart to it,
because the columns it encoded were whatever the caller retyped rather than
anything the plan decided. A caller who wanted the plan's own mask wrote the
`.grouping` columns a second time, in the same call, and a later edit to
`.grouping` renumbered the levels while the retyped list kept returning the
older mask (#366).

`grouping_id()` written with no columns now reads every Grouping dimension of
the resolved plan, in plan order. That gives the second correspondence: a bare
`grouping_id()` is exactly `inspect_grouping()$grouping_id` for the grouping
set the row came from, as `.id` is exactly `set_id` for its occurrence. The
retyped spelling is unchanged and remains the way to encode a subset of the
dimensions, or to fix an order other than the plan's.

Fixed `.by` columns are excluded from that default. A `.by` column belongs to
every grouping set, so it contributes a zero bit wherever it appears, and
leading zero bits leave the value alone — the exclusion is observable only at
the 31-column cap, which is where it earns itself: a plan of 31 dimensions
beside a fixed column is one the default can encode. Passing a `.by` column
explicitly is still accepted and still contributes its zero bit.

Two edges follow the plan rather than the caller. A plan with no dimensions
gives `0L`, which is what `inspect_grouping()` reports for it. A plan of more
than 31 dimensions is refused with the same at-most-31 diagnostic the written
spelling raises; `inspect_grouping()` reports `NA_integer_` there and the bare
call deliberately does not adopt that, a silently-`NA` identifier being the
failure this default exists to remove.

What this ADR decides is unaffected. A Grouping set identifier is still stable
only within one ordered Grouping plan and still separates duplicate
occurrences; a Grouping identifier is still stable for one absence pattern and
may still be non-consecutive. A bare `grouping_id()` is a Grouping identifier
and inherits both properties — it cannot tell duplicate occurrences apart, and
a `rollup()` plan still skips identifier 2.

`grouping_bit()` is unchanged. It asks about one named column, so no-argument
has no reading for it, and it keeps refusing a call that names none.

## Amendment: a Grouping helper inside an aggregate takes the portable adapter

`?grouping_bit` promises that a backend substituting a literal and a backend
emitting SQL `GROUPING()` return the same flag, and when this amendment was
made it placed no restriction on where a helper may appear (#1978 later named
one). SQL does: `GROUPING()` is not allowed as an
aggregate's argument. A summary such as `sum(v * (1 - grouping_bit(b)))` was
therefore correct on every literal path and failed at `collect()` on DuckDB
with the engine's binder error (#1587).

A native summary whose Grouping helper sits inside an aggregate now takes the
portable `UNION ALL` adapter, where the helper is the branch's literal. This is
the trade this ADR already made for `.id` under `.duplicates = "keep"`: the
adapter yields to the semantics rather than the semantics to the adapter, and
the cost is paid only by the summary that needs it. The switch is silent,
because the values are the same and the recorded SQL (ADR 0027) shows which
adapter ran.

Which position counts as inside an aggregate is decided conservatively against
the connection's own `dbplyr::sql_translation()`. A helper stays native only
when every call between it and the top of its summary expression is in that
dialect's scalar table and in neither its aggregate nor its window table, read
by static spelling as ADR 0019 reads helper names. Anything else — a known
aggregate or window function, `sql()`, a function the dialect does not
translate — takes the portable adapter: misjudging that way costs speed, and
misjudging the other way is the failure being removed. `across()`, `if_any()`,
`if_all()`, a lambda's `~` or `function`, and the `list()` of `.fns` are
containers rather than calls around the helper and are not counted, so a
helper in a lambda body is judged by the calls in that body. The walk covers
exactly the parts the Grouping rewrite visits, so the decision and the rewrite
read the same expression.

Two alternatives were rejected. Refusing the position with a Package condition
on every backend would break a spelling that four backends already compute
correctly. Computing it natively — expanding the aggregate once per possible
combination of helper values under a `CASE` on `GROUPING()` — returns the right
value at the price of a rewriter that multiplies aggregates, for no gain in
meaning over the portable adapter. Sending every summary that holds any helper
to the portable adapter would also have been simpler to decide, and was
rejected because helpers outside an aggregate are correct natively.

What this ADR decides is unaffected. A helper outside every aggregate still
emits `GROUPING()` on the native path, with the numeric type and the
parenthesization it has today, and a Grouping identifier is still the same
value on every adapter.

The same switch takes a summary whose `sql()` fragment holds a window clause,
once the plan has two or more grouping sets (#1976). On the native statement
a window runs over the rows of every grouping set at once, so
`SUM(v) / SUM(SUM(v)) OVER ()` divided each grain by the sum over all of them,
while the portable adapter, and `dplyr::summarise()` at each grain, run it
within the grain. The per-grain value is the reference: it is what
`summarise()` returns, and the only value both adapters produce without
parsing the caller's SQL. A single grouping set stays native, its window
spanning that set's rows either way.

The check reads the `sql` leaves of dbplyr's translation of the summaries
rather than the dots, because a fragment held in a variable is a bare symbol
in the caller's code. A fragment holds a window when the word `OVER` appears
in it, in any ASCII case, outside a single-quoted literal, a comment and a
double-quoted identifier. Brackets hide nothing, since DuckDB and PostgreSQL
read them as list literals and subscripts. Literal forms other than the plain
single-quoted one, such as PostgreSQL's `E'...'` with a backslash-escaped
quote or a dollar-quoted literal, are not modelled, and neither is a comment
nested in a comment. Behind one of these a window can go unseen: the summary
stays native and the window spans every grouping set, with no condition. The
scan is not extended to them, since each lexical form added to it is a place
where a mistake changes a value rather than speed (#2114).

What it costs: such a summary reads its input once per grouping set, and a
caller-written `OVER (PARTITION BY GROUPING(g))`, which the native statement
answers per set, becomes the database's error, as it already is wherever the
portable adapter runs. What dbplyr evaluates in R, such as `local()`, runs
once more than there are grouping sets, the translation that decides being the
extra run, and its conditions are reported as ADR 0021's #1976 amendment
states. Routing every `sql()` fragment to the portable adapter
was rejected because it breaks a grouping-key read such as `sql("k || '!'")`
under `.by = k`, which is correct natively. Documenting the split alone was
rejected because
`?margin_verbs` promises the same result from both adapters and the split is
silent.

## Amendment: a Grouping helper the translation does not carry into the SQL takes the portable adapter (#2120)

A call in the dialect's scalar table can still evaluate an argument in R
before it renders it. A helper there is a SQL fragment the native adapter
substituted, and it stops being SQL: `c(grouping_bit(h))` was the text
`GROUPING(h)`, PostgreSQL's `round(sum(v), grouping_bit(h))` rounded to `NULL`
digits, and DuckDB's `str_pad()` width and `grepl(ignore.case = TRUE)` pattern
were lost likewise, with no condition from marginplyr.

A summary with a helper the translation does not carry into the SQL takes the
portable adapter, where the helper is a constant dbplyr translates as it
translates one the caller wrote. The calls above a helper cannot answer that,
so the translation is asked: the native summaries, as dbplyr captured them,
are rendered once more with a marker in place of each written helper, and the
native adapter is kept only when every marker is in the rendered text outside
a single-quoted literal, a comment and a double-quoted identifier. The literal
forms the window scan above does not model are not modelled here either. A
helper that reaches the SQL stays native.

That render decides only when it returns. A translation that raises keeps
raising from the native adapter with the diagnostic it had, so the positions
#1978 refuses stay refused. The render sends no query (ADR 0020) and
reports no condition but R's time limit. A summary it sends to the portable
adapter was already captured once, so its conditions are reported as ADR 0021's
#1976 amendment states.

What it costs: one more translation for each native call that writes a helper,
and one read of the input per grouping set for a summary it sends to the
portable adapter. An argument that is an expression around the helper, such as
PostgreSQL's `round(x, grouping_bit(h) + 1L)`, is not a constant on the
portable adapter either, and what dbplyr makes of it there is unchanged.
A helper lost with no effect on the value, as under an `across()` or `if_any()`
that selects no column or as `pmax()`'s `na.rm`, is routed too, so beside a
`sql()` fragment that reads a grouping key the database refuses a query it ran
before. Keeping those summaries native was rejected, because telling an empty
selection from an argument dbplyr evaluated would evaluate the caller's `.cols`
a second time.

Listing the calls, `c()`, `round()`, `str_pad()` and `grepl()`, was rejected:
the list cannot be derived from `dbplyr::sql_translation()`, so each spelling
it lacked would stay silent. Refusing them was rejected because the portable
adapter returns the value.

## Amendment: an aggregate over a helper alone aggregates a constant

The promise that a helper returns the same value on every backend covers the
helper's value, not what an aggregate computes from it. Where an aggregate's
argument varies with rows only through a helper, as in `sum(grouping_id(a, b))`,
the argument is a constant, and each backend aggregates it as its own
`summarise(sum(1))` does: once per group on the local and `dtplyr` paths, once
per row where the helper is a query literal (#1595). `?grouping_bit` states
this as a limit and names spellings that agree everywhere; no translation,
adapter selection, or condition changes.

Two alternatives were rejected. Passing a row-length vector inside aggregates
on the local path would make it disagree with its own native `summarise()`,
and that path has no dialect to decide what counts as inside an aggregate.
Refusing the spelling would need to detect a constant-only aggregate argument,
which static spelling cannot do reliably.

## Amendment: a pipe around a Grouping helper is judged by the call on its right (#2128)

The dialect's scalar table holds `%>%` itself, and the call a pipe hands a
helper to is beside the helper rather than above it. A walk that asked only
about the calls above a helper therefore kept
`(v * grouping_bit(h)) %>% sum(na.rm = TRUE)` native, and the database refused
`GROUPING()` inside the aggregate, while `sum(v * grouping_bit(h))` was sent to
the portable adapter.

Where a data pipe holds a Grouping helper on either side and its right-hand
side is a call, the summary now stays native only when that call, too, is one
the dialect translates as a plain scalar. A chain of pipes is judged at each
pipe that holds the helper. A pipe into a plain scalar stays native, as does a
pipe that holds no helper, such as the one in
`(v %>% sum()) * grouping_bit(h)`.

What it costs is what the call spelling already costs. A helper piped into a
function the dialect does not know, such as DuckDB's
`grouping_bit(h) %>% hex()`, moves to the portable adapter with the same value,
and beside a `sql()` fragment that reads a grouping key the database refuses a
query it ran before, as it does for `hex(grouping_bit(h))`.

Dropping `%>%` from the plain scalars was rejected, because it would send every
piped helper to the portable adapter, including one piped into a plain scalar,
which is correct natively.
