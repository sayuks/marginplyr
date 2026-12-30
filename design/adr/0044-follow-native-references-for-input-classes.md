---
status: accepted
---

# Follow native references for input classes

Accepted and implemented on 2026-11-10 in #1563. Class behavior follows
explicit official reference operations within the scope below, rather than
whatever class loss an internal implementation happens to introduce.

## Reference operations

| Margin API | Reference operation |
| --- | --- |
| `summarize_with_margins()` and its alias | The corresponding backend's `dplyr::summarise()` |
| `expand_with_margins()` | Native `dplyr::mutate()` for each grouping set, followed by native `dplyr::union_all()` |
| `nest_with_margins()` | The corresponding supported `tidyr::nest()` method, subject to the generated-container boundary below |
| `nest_by_with_margins()` | Local `dplyr::nest_by()`; for dtplyr, collect the input before applying local `nest_by()` as the reference, subject to the generated-container boundary below |

Use the same input, grouping-set keys and payload selection, with native
combination in Grouping-plan order. These are the references used by
[ADR 0042](0042-preserve-variable-labels-through-margin-operations.md) and
[ADR 0043](0043-follow-native-column-element-names.md). They define expected
results, not an execution algorithm or identical method-invocation counts.
Package-owned processing must not introduce additional class loss within the
selected guarantee; do not restore an input class the reference transforms or
drops. Existing contracts for grouping, row counts, result shape, display
conversion, factors and package-declared output types take precedence.

## Supported inputs and uses

The frame-level guarantee covers plain data frames, tibbles, direct data.table
inputs and existing supported lazy backends. Arbitrary custom classes on the
input frame require individual support decisions. Such an extra class is not
itself a new reason for refusal, but acceptance does not promise complete class
equivalence to that frame class's own methods. This retains ADR 0042 and
ADR 0043's frame-scope boundary.

Within supported inputs, custom column vectors and objects stored in list-column
cells receive the reference guarantee for uses the corresponding official
operation can handle. There is no fixed list of supported column or cell
classes and no blanket exclusion based on S3, S4 or S7 membership. This includes
an original custom frame object carried inside a cell; it is distinct from the
input frame passed as `.data` and from a newly generated nesting container.
R6-specific guarantees are outside this decision; existing backend support is
unchanged.

Carrying an object, grouping on it, ordering it and evaluating a summary over it
are separate capabilities. A reference that can carry a fitted model in a cell
does not establish that the model supports grouping or aggregation. An ordinary
atomic column does not contain independently classed objects per cell.

## Class-owned state and column roles

Class-name equality alone is insufficient. State needed to use the result as
that class follows the reference through the class's and backend's own
operations. A money class without its currency metadata is not equivalent
merely because its class attribute matches. Do not satisfy the guarantee by
blindly reattaching input class names or copying every attribute. This adds no
independent validation or repair of defects in a class's own methods.
Descriptive attributes, variable labels and column-vector element names retain
ADR 0042 and ADR 0043's separate policies.

| Role | Class comparison |
| --- | --- |
| Fixed keys, expanded payloads and original nested columns | Follow the reference for that use; `.keep = TRUE` retains original inner key values rather than outer display replacements |
| Variable dimensions | Apply the existing Margin-label display conversion; a string may change an ordinary dimension to character, while typed-missing labels follow supported prototype rules |
| Factors processed by package reconstruction | Retain existing backend-specific level and ordered-status guarantees; these do not add restoration of arbitrary factor subclasses |
| Calculated summaries | Follow native evaluation and common-type combination, without inferring class from a reused input name |
| Package-created identifiers, helpers and shares | Retain separately declared type contracts, including empty-result responsibilities |

Unsupported operations retain existing Package condition and External condition
responsibilities under [ADR 0015](0015-separate-package-conditions-from-internal-invariants.md).
This decision authorizes no automatic conversion of unsupported inputs into data
frames, implicit local evaluation of lazy inputs, or additional source-row reads;
[ADR 0020](0020-ask-before-reading-a-lazy-input.md) remains in force.

## Generated nesting containers

Retain the existing container contract: the generated nesting column is a list,
and its elements are data frames with the promised payload and row counts.
Neither the exact subclass of that list nor the exact frame class of those
newly generated elements receives native-reference equivalence. This includes
empty and zero-column payloads. Do not normalize all generated elements to one
class across backends.

This exception concerns newly created containers. Classes of original columns
and original objects transported inside them retain the scoped reference
guarantee above. A generated inner frame can be a data.table while its original
Date column still follows the Date reference behavior.

Exact container matching would add conversions without strengthening the input
class guarantee and can conflict with existing row-count promises. The dated
[nesting-class investigation](../../investigation/native-nesting-classes-2026-11-10.md)
measured the native and Margin representations, including the dtplyr rowwise
reference and zero-column cells.

## Output boundary and consequences

The new guarantee covers returned results and direct `collect()`. It adds no
class guarantee to subsequent ordinary operations, `compute()`, persistence or
re-reading. Existing explicit materialization and declared-type guarantees,
including [ADR 0033](0033-preserve-declared-types-in-empty-margin-results.md),
remain in force. Classes lost before the input reaches marginplyr are outside
the guarantee. Native metadata lifetime and the construction-time schema
precondition continue to apply. Empty results follow native class behavior
alongside separately declared package output types.

This supersedes [ADR 0016](0016-delegate-result-class-and-attributes-to-dplyr.md)'s
class delegation within the selected scope: an internal implementation choice
alone does not justify extra class loss. Its generated-container boundary and
separate package-owned guarantees remain. Public help describes implemented
behavior. Verification compares native and Margin results by role, including
class-owned state, compatible custom columns and cell objects, empty results
and direct collection, while retaining the scoped
container exclusions.

## Amendment: a walk over caller structure reaches the reference's depth (#1860)

The reference guarantee extends to how deep a caller's structure may be. A
package walk over a structure the caller supplied -- a summary expression, a
summary value, the parent chain of a condition the caller raised -- holds its
own worklist rather than making one R call per level, so the depth at which
the Margin verb stops is the reference's and not the package's. R's node
stack and expression limit are not the package's to raise, and a walk making
one call per level reached them at a fifth of the depth `dplyr::summarise()`
evaluates. A walk may recurse for a bounded number of levels before its
worklist takes over, as `rewrite_language()` does (#2160): that costs the stack
the same however deep the structure is.

Its cases are the value walk for a share marker (#1851), the expression walks
of the summary path in `R/summary-selections.R`, `R/share.R`,
`R/grouping-context.R`, `R/static-bindings.R` and `R/duckplyr-input.R`, which
read through `search_language()` and `rewrite_language()`, and the
condition-chain walks `condition_chain()` and `restate_selection_layers()`
(#1860). A label `rlang::as_label()` cannot reach is the label of the
expression cut at a depth it does reach, through `expression_label()`, rather
than a refusal.

Catching the stack error and raising a Package condition instead was
rejected: for an expression it refuses calls the reference runs, and for a
condition chain it replaces the caller's condition, which ADR 0021 keeps.
Documenting a depth limit would be an exception the reference does not have.
`tools/hunt/depth-sweep.R` holds this from dplyr's side, on the axes its
header lists; a depth plain dplyr takes and the Margin verb does not is a
miss.

## Amendment: the reference for a duckplyr frame is the data-frame method (#1880)

For a duckplyr frame, the `dplyr::summarise()` the table names is dplyr's
data-frame method, so R evaluates every summary, as for the local data frame
the frame is. duckplyr's own method translates or falls back per call. The
values follow the data-frame method, while the class follows duckplyr's own
method: the result is a lavish duckplyr frame, which is what that method gives
a summary it evaluated in R. A caller who wants DuckDB's evaluation converts
with `duckplyr::as_tbl()` first.

## Amendment: every step on a duckplyr frame follows the plain data frame (#1888)

The #1880 amendment extends from the summaries to every step of
`summarize_with_margins()` and `expand_with_margins()`. Once duckplyr's
`ungroup()` has materialized the frame, or refused a prudent frame as ADR
0020's #1868 amendment restates, and the `dd$` check has run, the verb computes
on the plain data frame the frame holds and puts the duckplyr class back once,
on the finished result. For these two verbs on a duckplyr frame, the reference
for values, classes, units, levels, string encodings and row order is the same
call on that plain data frame; for the expansion this replaces native
`mutate()` and `union_all()` as duckplyr's own methods give them, which
translate the package's typed-missing label prototype and read difftime, hms
and a factor's `NA` level back in DuckDB's representation.

The class follows duckplyr's methods as before: a summary is a lavish duckplyr
frame, and an expansion keeps the input's duckplyr classes and prudence and is
refused when that prudence refuses to materialize its rows. A sorted expansion
now has the unsorted one's boundary: before, `.sort = "last"` or `"first"` was
also refused under cell budgets the unsorted call met. The
result is not `duckplyr::as_duckdb_tibble()` of the plain result, and a
caller's next duckplyr verb converts its columns as duckplyr always does, which
the output boundary above covers. The nesting verbs and `inspect_grouping()`
are unchanged.

## Amendment: an sf summary is evaluated through sf's grouped method (#1891)

This is the individual support decision *Supported inputs and uses* asks for,
for an sf input to `summarize_with_margins()`. A grouping set with no geometry
key is evaluated as `group_by()` followed by `summarise(.groups = "drop")`, sf's
grouped method, which unions each group's geometry. sf's `.by` path refuses
more than one row when no geometry is returned, so the reference the table
names would otherwise depend on how many groups the data holds. A set with a
geometry key, and a set with no key, keep `.by`.

Accepted costs: a caller-written `.by` with a grouping on an sf input succeeds
where native `summarise(.by = )` on sf refuses; under `.sort = "none"` a
summary with an explicit geometry output comes back in key order rather than
first appearance, an order the help page leaves unspecified; and the branch is
specific to one class. Grouping every local frame instead would change row
order and turn data frames into tibbles, and injecting a geometry union would
add an output the caller did not write.

## Amendment: a combined sf result keeps the input's backing (#1905)

The #1891 amendment decides how an sf set is evaluated; this one decides the
class of the result once two or more sets are combined. The reference is the
one the table names: each set's `summarise(.by = )`, or its `mutate()` for an
expansion, combined natively in Grouping-plan order. Every such per-set result
keeps the input's backing, and so does `dplyr::bind_rows()`, `rbind()` or
`union_all()` of them, so a tibble-backed sf input returns a tibble-backed sf
and a data-frame-backed one a data-frame-backed sf, as a single set already
does. The sf state the reconstruction carries — active geometry column, CRS
and precision — is sf's own `dplyr_reconstruct()` method's, as it is for
native combination.

sf's grouped method was rejected as the class reference: it returns a
tibble-backed sf for a data-frame-backed input, which is why the single-set
path already drops those classes again. sf does not join the frame classes
the guarantee above covers: generated nesting cells, whose metadata follows
those classes, take no sf state, and the nesting verbs, whose native
references drop sf, are unchanged.

## Amendment: a combined sf result carries the input's precision (#1953)

Where sf's own summary method injects the union of the geometry, a set with
keys evaluated as the #1891 amendment does carries the input's precision, and a
set with no key carries `st_union()`'s, which on geographic coordinates
(EPSG:4326) with s2 enabled is 0. Where the two differ, `dplyr::bind_rows()`
and `vctrs::vec_rbind()` refuse to combine the two sets' summaries. Injecting
`across(geometry, st_union)` into every set was rejected for the reason #1891 gave, an output the caller did not write.

When a keyed set is among the sets combined and every keyed set's summary
carries the input's precision, a key-less set whose geometry
`injected_sf_geometry()` counts as the one sf's method injects takes the
input's precision before they are combined. Every other key-less set keeps the
precision native gives it, including the mismatch native refuses when sets
disagree.

Precision 0 for the combined result was rejected: it would change the results
keyed plans return and make multi-set results disagree with them.
Evaluating the key-less set with the input's precision everywhere was rejected
too, since it would move a lone key-less set away from its native reference.
Coordinates, CRS, class, backing, row order and values are unchanged.

## Amendment: an sf result's bookkeeping runs on the column frame (#1924)

A step that only renames, subsets or reorders the columns of an sf result, or
orders its rows, for the package's own bookkeeping — the private key names
`summarize_with_margins()` restores to the caller's, the private names around
binding the sets, the aliases it gives a share's local binding, the
leading-column reorder of `reorder_margin_columns()`, and the row order `.sort`
asks for (#1955) — runs on the result's column frame, whatever the
number of geometry (`sfc`) columns and the backing, and the sf result is
rebuilt once, keeping the column order the step produced (#1950, #1954). What
the rule keeps is the relation's names, one for each non-geometry column in
column order, and the values the result reaches it with; it restores none an
sf method has reset (#1926).

An sf result with a dot-dot name (`...` or `..j`) among its outputs or as its
`.id` stays sf, as the same call with an ordinary name in that place does
(#1939). Selection cannot rename to the name, `names<-` leaves the active
geometry and the relations naming the old columns, and sf's
`dplyr_reconstruct()` refuses the name on a tibble backing, so such a result is
rebuilt by that method's conversions without the name check and by sf's own
constructor, `st_as_sf()` naming the active geometry with its crs and
precision. A plain tibble
with the sf state stripped was rejected, a class loss that comes only from the
package's processing, and so was refusing the name on sf, which would refuse
calls native runs.

A grouping key named `..` followed by a signed or spaced number, such as
`..+1` or `.. 1`, which native `summarise(.by = )` keeps on sf, is decided the
same way (#1952): the result is the same call with an ordinary key in its
place, with the name put back, whatever the order of the grouping sets, and
each set's key takes the column step above. The plain tibble and the refusal
were rejected on #1939's grounds. A `...` or `..j` key stays refused, as
native `summarise(.by = )` refuses it on every input.

This is not a repair of sf: the rule adds no restoration of its own, and the
guarantee above still adds no repair of defects in a class's own methods or
complete equivalence to its methods. It stops where native sf does. Where a
geometry summary stands and what the relation holds are decided elsewhere
(#1925, #1926, #1955). Refusing two geometry columns was rejected: it would refuse
calls that work.

## Amendment: a geometry summary's position follows sf (#1925)

`summarize_with_margins()` documents its summaries "in the order written".
The reference moves an explicit geometry summary followed by a summary that is
not a geometry: sf's `vec_ptype2()` method, which `vctrs::vec_rbind()`
reaches when the sets are combined, and `summarise(.by = )` on a
data-frame-backed sf move the `sfc` column out of the written order, as
`bind_rows()` of the native per-set results does too. This amendment takes
that position as the reference and the help page promises neither position
for a geometry summary.
The position is native's whatever the number of geometry columns: a result
with two or more, whose per-set results the package binds as column frames
(#1924), has its geometry columns put where sf's method would put them
(#1938). A result with a dot-dot name among its outputs or as its `.id`, or
with a grouping key such as `..+1`, puts its columns where the same call with
an ordinary name in that place does (#1939, #1952). A step the caller did not
write, removing groups from an input or a result that has none or ordering the
rows `.sort` asks for, does not move a data-frame-backed sf's geometry column,
so a single-set expansion keeps the input's order behind its leading columns,
as native `mutate(.by = )` does (#1955).

Restoring the written order was not adopted: it would depart from the native
reference and move a geometry summary in the single-set data-frame-backed sf
result, which stands where native puts it today. Accepted cost: a call with a
share keeps the written order, because the share path restores its outputs'
order afterwards, so the two paths differ and the help page says so.

## Amendment: a geometry Margin dimension takes no string label (#1933)

An `sfc` Margin dimension of a local or dtplyr input is refused under a
non-missing Margin label, on every Margin verb and whether or not a grouping
set omits it.
The display conversion in the table above comes before the native reference,
and a string label cannot represent a geometry key: converting one leaves an
sf result whose `sf_column` names a character column, or text that spells a
POINT and a one-point MULTIPOINT alike, the defect #1702 refused for
list-column dimensions. A geometry no set omits is not exempted, since `.by`
already says that every set holds it.

Accepted cost: calls that returned the converted text are now refused. This
refuses a label rather than geometry columns, so it is not the refusal the
#1924 amendment above rejected.

A dtplyr input holds the `sfc` column and reaches the same display conversion,
so it takes the same refusal (#1943). Its summary cannot group by an `sfc` key
under any label, as native `summarise()` over a dtplyr input cannot, so there
the refusal replaces data.table's error.

## Amendment: a held key read outside an aggregate on dtplyr and Arrow (#1969)

Outside SQL, a summary that reads a key its grouping set holds outside an
aggregate is not given the group's value, and the reads marginplyr recognizes
are checked, as below. This departs from the reference above: native
`summarise()` computes the read on dtplyr, and on Arrow for `.data[["k"]]`.
Each set's branch groups by private copies of the keys, so the caller's column
is ungrouped there, and the answers it gave were data.table recycling the
group's rows and Arrow pruning the column. SQL reads the group's value instead
(#1930).

- On dtplyr, a summary `reads_dtplyr_key()` accepts is checked when collected
  for one value per group, as dplyr checks every summary of a local data
  frame. One value is one row of length one, because data.table makes
  `length(value)` rows of a value such as `t(g)`. The summary is accepted for
  every read of a held key the static walk sees, such as `paste0(g, "!")` or
  `.data[[nm]]`, except `first()` or `last()` of the column alone, which
  a check would take out of GForce; `first(list(g))` is checked. In a top-level
  `across()` the walk is asked of a `~` lambda body, of a `function` literal in `list()`, and
  of a function given the key through `...`, such as `across(v, paste0, g)`,
  that `wrap_dtplyr_across_key_reads()` inlines into a lambda. It is also asked
  of the one-sided `~` lambda, or of the function given the key, that any other
  call written as `.fns` returns, as in `across(v, (~ .data$g))` or
  `across(v, identity(paste0), g)`. `check_dtplyr_evaluated_fns()` evaluates that
  call where dtplyr would (#2178). In a lambda
  marginplyr writes, but not in an argument owned by a data-mask verb nested in
  one that dtplyr does not translate (ADR 0019),
  the caller's `.x` and `.` mean what native dtplyr makes of them in the
  caller's own call, or, in a `function` literal or a parenthesized name that
  computes the source of a share in a `list()`, what the local data frame does,
  except that a `.` which a function, a one-sided `~` or a pipe binds inside a
  forwarded argument keeps that binding, where native dtplyr writes `.SD` over
  it (#2129), except as ADR 0019 has it for `%!>%` and `%T>%` (#2221). The
  literal's call is checked and not its body, so a body that ends in `return()`
  is covered (#2118). A reducing read such as `max(g)` returns. In a one-sided `~`
  lambda written as the `.fns` of `across()`, `if_any()` or `if_all()`, or as an
  entry of its `list()`, or returned by a call written as the `.fns` of a
  top-level `across()`, the walk does not read as a key of that name the `.x`
  and `.` symbols dtplyr writes the column over, `.data$.x` included;
  `.data[[".x"]]`, which dtplyr looks up by the string, is still read.
  So is, outside such a lambda, `.x` in the `~` of any other call, such as
  `purrr::map_dbl(v, ~ .x * 2)`: dtplyr leaves it as written, and R cannot tell
  a purrr lambda from a model formula, where `.x` is the key (#2134).
- On dtplyr, a `function` literal the caller wrote as the `.fns` of `across()`
  outside `list()`, in parentheses or not, is evaluated in the caller's frame,
  as native dtplyr evaluates it, also where it computes the source of a share
  or is given a key through `...` (#2141). Its body reads the caller's
  variables and no column, and a name the caller does not bind is R's own
  error. Where no share is taken from the `across()`, this also holds for a
  grouping key whose name data.table locks, such as `.BY`, and for any other
  call written there, such as `times(.BY)`, except that a `~` lambda the call
  returns, as `(f)` does, reads the key. With a share, such a key's name in the
  function still fails (#2207).
- On dtplyr, a call in the `list()` of an `across()` that computes the source of
  a share is evaluated in the caller's frame, as the local data frame evaluates
  it, so `list(a = times(k))` takes the caller's `k`. Of the functions the call
  makes, only one it returns whose environment is the one the call is evaluated
  in reads the columns, such as a `function` literal or a `~` lambda written in
  it as its result. A function written in the call that it does not return, as in
  `list(a = purrr::compose(\(x) sum(x * w), abs))`, reads the caller's variables,
  and fails where the caller binds no `w` (#2179). A `~` lambda in parentheses
  that computes the source of a share is read as the lambda without them (#2197).
- On Arrow, a data pronoun `rewrite_key_read()` redirects, such as
  `.data[["k"]]` or `.data[[nm]]`, gets what the bare `k` gets on the same
  input outside an aggregate: the Package refusal on a Table, a RecordBatch or
  a query over either, and Arrow's own error on a Dataset or a query over one.
  Inside an aggregate, one whose index Arrow's own mask translates keeps the
  refusal it got before this amendment.

Reads of a held key the walk does not see (#1652) are not checked and can
return extra rows on dtplyr or a missing value on Arrow: a read made by a
function held as a value, `get("g")`, `with(.data, paste0(g, "!"))`, or on
dtplyr a formal's default or a `.data[[name]]` spliced with `!!`, or in a `~`
lambda not written in the summary, as `across(v, (f))` takes from a variable and
`across(v, make_lambda())` from a function. Outside a top-level `across()`, as in
`unlist(across(v, (f)))`, no read in such a lambda is checked. In a top-level
`across()`, two shapes of `.fns` are not checked on dtplyr either: a call that
returns a name or a call other than a `~` lambda, as in
`across(v, quote(paste0), g)`, and a two-sided formula, as in
`across(v, y ~ paste0(g, .x))`.

Computing the group's value was rejected: R cannot tell an aggregate from a
scalar call, so one name cannot be the group's rows inside `sum()` and one
value outside it, and on Arrow it would need a `collapse()` #1875 restricted.

For a literal outside `list()`, reading a column where the caller binds no such
name was rejected (#2141): a share would still decide whether the summary
returns, and defining an unrelated variable of that name would change its value.
This does not reach a `~` lambda in parentheses (#2197): in dtplyr's reading and
in the local data frame's, a column comes before the caller's variable of its
name there.

Reading a `.fns` call through its parentheses instead of evaluating it was
rejected (#2178): it leaves `identity()` and every other call unchecked.

Accepted cost: both backends refuse calls their own `summarise()` computes. On
dtplyr the check takes a key-reading summary out of GForce, so
`m = median(i), t = max(g)` with an integer `i` fails with data.table's type
error, as native dtplyr does (#1920), and `matrix(c(first(g), "z"), nrow = 1)`
is refused as `c(first(g), "z")` is. On Arrow, `.data[["k"]]` inside an
aggregate, which was refused, returns what the bare `sum(k)` returns.

## Amendment: `.SD` holds native dtplyr's columns in each grouping set (#2148)

In a summary on a dtplyr step, `.SD` holds in each grouping set what it holds in
native `summarise()` grouped by that set's keys: the input's columns in their
order, without those keys. That covers the `.` dtplyr writes `.SD` for, and a
`.SD` read by name through `get()`, `mget()` or `eval()`. A key the set omits
stays in `.SD`, because native dtplyr does not group by it there. A call that
takes a held key from `.SD`, such as `split(.SD, by = "g")`, returned and fails,
as native's does.
`pick(everything())` and `across(everything())` leave out every column of the
Grouping plan instead, which is a contract about tidyselect selections.

The branch groups by private copies of the keys, and data.table leaves only the
grouping columns out of `.SD`, so the branch's `j` names its columns with
`.SDcols`.

Refusing `.SD` was rejected: it would take away calls that return, and no walk
sees every read of it, such as `eval(str2lang(".SD"))`.

The caller's own function under a name data.table computes itself can find code
the package adds in its argument's text, as `weighted.mean(v, nrow(.SD))` does
where `weighted.mean()` is one that deparses its arguments. Telling that call
from data.table's was rejected: it depends on the form of every summary in the
call, so the package would repeat data.table's own rules for all of `j`.

In a set that omits a key whose name data.table locks, such as `.BY`, `.SD` holds
that key's values under a private name.

## Amendment: a call nested beside `.SD` reads a held key as one value (#2219)

In a summary on a dtplyr step that reads `.SD`, a call that evaluates its
arguments beside a data frame reads a key the grouping set holds as the group's
one value, as native `summarise()` does, whether that frame has the group's rows
or not. Since #2148 the frame does not hold the key, and the group's rows, which
the name otherwise gives there, fit only a frame of as many rows:
`sum(with(filter(.SD, v > 1), v * nchar(g)))` was wrong without an error.

- The calls are dplyr's and tidyr's data-mask verbs (ADR 0019, *Amendment:
  independent data-mask ownership*), `tidyr::expand()` and `complete()`,
  `with()`, `within()`, `subset()`, `transform()`, `[`, an assignment to `[`,
  and magrittr's pipes into any of them, `%$%` and `%<>%` included. They are
  recognized by their spelling, and by whether their data is a data frame when
  they run.
- The key is read as `g`, `.data$g`, `.data[["g"]]`, `.data[[nm]]` or
  `get("g")`, and in an injected quosure.
- Native `summarise()` leaves some code as written, such as the call in
  `filter(...)$v` or the body of `(function(x) ...)(1)`. A pronoun or a quosure
  is left there too, so `.data$g` fails and a quosure's `g` is the variable of
  its environment, as native's are. Writing `g` for `.data$g` there was rejected:
  every way to bind a nearer `g` had to be recognized, and beside
  `assign("g", "b")` the value was wrong without an error.
- A nearer binding comes first: a column of the nested data, a function's
  formal, or a name the summary assigns.
- `.env$g` is the variable where `lazy_dt()` was called, and in an injected
  quosure that of its environment. Outside a quosure, in code native leaves as
  written, it is the group's value, as native's is.
- Everywhere else in the summary the key is the group's rows, as the #1969
  amendment has it: `length(g)` beside such a call or in its data argument.
- A key whose name data.table locks, such as `.BY`, is left as it was, because
  the name cannot be bound to the value.

So `length(g)`, `which(g == "a")` and `order(g)` in such an argument give what
native dtplyr gives, and `mutate(.SD, z = order(v, g))`, `.SD[order(v, g)]` and
`with(.SD, tapply(v, g, sum))` returned and fail, as native's do.
`rep_len(g, length(v))` for `g` returns.

The value is bound to the key's name in the frame data.table evaluates `j` in,
while the call runs and after its data argument is evaluated. Binding it in an
environment below that frame was rejected: an assignment in an argument, as in
`x[{ n <- 1; g == "a" }]`, would be lost. Putting the key back into `.SD` or into
the nested data was rejected because it undoes #2148, and repeating it to the
nested data's row count because it fails where that data is grouped.

Accepted cost: a function the summary defines reads the group's rows in
`filter(.SD, f(v))`, where no argument names the key. So does a call whose data
is no data frame, such as a list or another `lazy_dt()`, or is written `...`
(#2238), and an assignment whose data holds a call, as in
`kept[[at()]][g == "a", "v"] <- 0`, because the data is evaluated once more. A
call in an argument of a nested verb does not bind the key itself, because the
verb binds it and names an unnamed argument by its text; so the call reads the
group's rows where the verb's data is no data frame. Elsewhere, a function that
reads the text of its argument, as `data.frame(with(.SD, sum(nchar(g))))` does
for a name, finds the rewritten call. A bare `uniqueN()` is read as dtplyr's
translation of `n_distinct()`, whose argument native leaves as written, so a
pronoun or a quosure in one is left too; `data.table::uniqueN()` is not.

## Amendment: `.BY` holds the grouping keys under their own names on dtplyr (#2192)

In a summary on a dtplyr step, the elements of `.BY` are named after the keys the
grouping set holds, as native `summarise()` grouped by them names them: the keys
of `.by` first, then those of `.grouping` in the order in which the dimensions
first appear in it, so in `grouping_sets(key, c(h, key))` the second set gives
`key`, `h`.
The grand total of a call without fixed keys has no `.BY`, as native dtplyr has
none in an ungrouped summary.

data.table names the elements after the private copies of the keys each set is
grouped by, and fills the one list again for each group, so the branch's `j`
renames that list by reference before its first read.

Refusing a summary that reads `.BY` was rejected for the reasons the #2148
amendment gives for `.SD`: it would take away `.BY[[1]]` and `length(.BY)`, and
no walk sees every read. Grouping by the caller's own names was rejected:
data.table hides a column behind a `by` column of the same name, so
`length(key)` would read the group's one value instead of its rows. Writing a
renamed copy in place of each `.BY` was rejected: it misses `get(".BY")` and
`eval(str2lang(".BY$key"))`.

A read can still find the private names. A function `f()` of the caller's that
looks `.BY` up in the frame it is called from is not seen: `x = f()` finds them
in every group, and beside a later `y = length(.BY)` in the first group of each
grouping set. A function of the caller's under a name data.table computes
itself, such as `median()`, can leave unevaluated the argument that holds the
first read, and the renaming with it.

Accepted cost: a summary whose `eval()` or `get()` computes what it reads is
charged for the renaming in every group although it may not read `.BY`.

## Amendment: a Margin verb's own steps run dplyr's methods while duckplyr is attached (#2152)

`library(duckplyr)` calls `duckplyr::methods_overwrite()`, which registers
duckplyr's methods for every data frame. The #1880 and #1888 amendments hold in
that session too, and on every local input: the steps a Margin verb or
`inspect_grouping()` takes run dplyr's own data-frame methods, so R evaluates
every summary. A dplyr verb the caller writes, in `.data` or in another
argument, runs under the session's methods, as the rest of the caller's code
does.

R looks for a method in the namespace a generic is called from before it looks
among the registered ones (`?UseMethod`), and `NextMethod()` does the same.
`.onLoad()` therefore binds dplyr's data-frame methods in marginplyr's own
namespace, and nothing outside it changes.

Leaving the attached session unsupported was rejected. Attaching is the usual
way to use duckplyr, so the two amendments would not reach most callers who
hold a duckplyr frame, and duckplyr's methods also change the steps the package
adds: a factor dimension came back as character, and one with an `NA` level
stopped a summary on an internal error.

Exchanging the registered methods for the length of a call was rejected. It
also reaches the verbs a caller writes in an argument, but it writes in dplyr's
and generics' namespaces, and CRAN's policy says "Altering the namespace of
another package should only be done with the agreement of the maintainer of that
package". `DUCKPLYR_FALLBACK_FORCE` is undocumented and refuses a stingy frame a
summary filters.

Accepted cost: with duckplyr attached, a Margin verb's value on a plain data
frame can differ from `dplyr::summarise()` in the same session. A dplyr generic
that another package calls for a Margin verb, as sf's `summarise()` method calls
`group_indices()`, still finds the registered method.

## Amendment: triage decides which differences are repaired (#2205)

The native reference stays the expected value for every use this ADR covers.
*Which defects are fixed* in
[`triage.md`](../agents/triage.md#which-defects-are-fixed) decides whether a
difference from it that no section here accepts is repaired.

Repairing every difference was rejected. Accepted cost: a difference in a form
the documents do not run can remain, one that returns a wrong value silently
included.
