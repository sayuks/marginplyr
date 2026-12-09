# Expand a data-frame summary marginplyr named

An **Assigned summary name** is the column name marginplyr wrote for an unnamed
summary it rewrote, read from the caller's own expression
([ADR 0007](0007-capture-user-expressions-at-public-verbs.md) captured that
expression, and #430 decided that the name comes from it). It is never a name
the caller wrote, it exists only while the query is built, and it is the
subject of this decision.

Where a local summary returns a data frame, its columns enter dplyr's summary
mask immediately and the assigned name does not appear.
A name the caller wrote stays packed, exactly as `dplyr::summarize()` packs it.
Every other summary is unaffected.

## Why the decision cannot be made from the spelling

[ADR 0019](0019-resolve-contextual-helper-names-by-static-spelling.md) resolves
a Contextual helper by how it is spelled, and every rewrite marginplyr performs
is decided that way. This question is not one a spelling can answer.

dplyr expands a data-frame-valued summary's columns into the result while the
summary is unnamed, and packs them into one column under any name. So naming a
summary changes its result shape whenever its value is a data frame, and a
local branch must pass that value through an unnamed summary. Which summaries
those are is a question about the value's type, and two expressions one call
apart fall on opposite sides of it:

- `nrow(pick(v, w))` is scalar-valued and has to be named, or the rewritten
  `all_of()` literal names the column (#430's second reproduction).
- `range_frame(pick(x))` is data-frame-valued and has to not be, or its `lo`
  and `hi` come back packed under `range_frame(dplyr::pick(x))` (#435).

`name_rewritten_summary_dots()` excludes the data-frame-valued shapes a static
reading does reach — a summary written as `across()` or `pick()` itself, and
the `tibble()`/`data.frame()` family — because each names its own outputs and a
reading can say so. In the local branch, an unnamed argument of that family a
rewrite changed is named from the caller's spelling as the constructor names an
argument it receives, unless a `data.frame()` call holds a spelling longer than
a symbol can be, and is unpacked where its value is a data frame, which
the value alone says (#1972). What is left is a data-frame-valued expression
built from a function of the caller's own, which no reading separates from a
scalar one:
`range_frame` is an ordinary closure and its return type is not in the call.

So the summary receives an Assigned summary name during planning. For a local
branch, its rewritten expression is passed to dplyr as an unnamed summary that
returns a data frame. An actual data frame retains its own columns; a scalar
is put into a one-column frame under the Assigned summary name. dplyr expands
both while evaluating the summary, making their columns available to later
summaries in the same data mask. The former expansion after the branch had
finished did not preserve that ordering (#619).

Before wrapping a value, `local_assigned_summary_value()` combines its original
prototype with those already seen for that summary in the same grouping-set
branch, using vctrs' common-type rules without finalizing unspecified types.
Otherwise the scalar carrier hides a
frame/non-frame incompatibility and dplyr accepts separate, missing-filled
columns where it would have refused the original values (#1020). Each summary
has its own type state, created anew for each branch; the caller's expression
is evaluated only once per group. `wrap_local_frame_summaries()` supplies the
same check for unnamed summaries that receive no Assigned summary name.

`rlang::quos_auto_name()` applied before any rewriting was #430's own stated fix
direction, and it is rejected here for the reason #435 gives: it packs strictly
more than the shapes at issue, `across()` and `range_frame(x)` included, which
is a behavior change for summaries this decision leaves alone.

## Scope: a local input

The expansion is guarded by `is.data.frame()` and by nothing else. No backend
capability is declared, because there is no difference between backends to
declare — only a local case to repair.

Measured against arrow 25.0.1, duckdb 1.5.5, dtplyr 1.3.3, RSQLite 3.53.3,
dplyr 1.2.1, and dbplyr 2.6.0:

| Input | Before an Assigned summary name existed | Today |
|---|---|---|
| `data.frame`, `data.table` | expanded | expanded while the branch summarizes |
| Arrow | packed, named or not | packed |
| dtplyr | data.table's own error at `collect()` | unchanged |
| SQL | aliased, never expanded | unchanged |

Only the first row changed when #430 named the summary, so only the first row
is repaired. Expanding on any other backend would be a new behavior rather than
a repair, and the packed/expanded distinction is not dplyr's to make on a SQL
backend at all: DuckDB reaches a data-frame column by `struct_pack()`, which
no summary marginplyr names goes through.

[ADR 0020](0020-ask-before-reading-a-lazy-input.md) is not engaged. The local
value is already being evaluated by dplyr and sends no query; the guard is what
keeps it away from every input that could be asked one.

## Where the expansion runs

`summarize_margin_union()`, per branch, before handing its dots to
`summarize_margin_branch()`. Only local data frames use
`wrap_assigned_local_summaries()`; lazy branches retain their named dots. dplyr
then expands the local frame in the summary mask, before the next dot runs.

`summarize_margin_native()` is not a second site. `stage_margin_summaries()`
chooses it only where `supports_grouping_sets()` holds, which needs the
`native_grouping_sets` capability, which `backend_capabilities()` grants to the
`duckdb` and `postgres` kinds alone — both lazy.

The carrier is `new_summary_arguments()`, which holds a third vector parallel to
the dots and the caller labels: the Assigned summary name for each dot, `NA`
where marginplyr assigned none, under the same length invariant
([ADR 0015](0015-separate-package-conditions-from-internal-invariants.md)).
Share planning is the one step that moves a dot, so the new vector is
subscripted by the same origin positions the caller labels already are.

## What is checked

`check_summary_output_names()` reads the branch result after dplyr expands its
unnamed frames. An inner name equal to a grouping dimension is refused, and
one equal to the caller's `.id` is refused, in the wording those two already
use. No pre-execution reading knows what the frame will hold.

The composite is asked rather than its parts. The branch's internal key names
are present while it runs, and `set_id_is_internal` covers a Grouping set
identifier `add_grouping_set_id()` has yet to write. Asking only the other two
questions would leave an inner name equal to that column silently overwritten.

Where the package allocated that identifier it replaced the caller's `.id` with
it, so the adapter holds no name to ask the `.id` question with, and
`stage_margin_summaries()` asks it once over the staged result instead. The
caller's `.id` is renamed onto the result at the end, so an unasked collision
loses the summary rather than refusing it.

## Consequences

dplyr writes the expanded columns into its own result, so the result's class
and duplicate-name behavior follow dplyr's summary.
[ADR 0016](0016-delegate-result-class-and-attributes-to-dplyr.md) governs the
result's class and attributes.

The reference states the rule a caller needs and not this argument: an unnamed
summary expands, a name you write packs, and a name marginplyr assigns does not
appear.

One thing stayed outside this decision, following from #430 rather than from
it, and it was #439: an assigned name abbreviating a long expression the way
`rlang::as_label()` does rather than the way `dplyr::summarize()` does. It
applied equally to a scalar summary, which this decision does not touch, and
ADR 0022's amendment for #439 is where it is now settled. The second thing
named here was that `pick(x)` and `dplyr::pick(x)` take different assigned
names; #439 measured that `dplyr::summarize()` names those two differently as
well, so it was never marginplyr's to answer.
