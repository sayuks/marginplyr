# Margin operation architecture

This document describes the contributor-facing architecture implemented by
marginplyr. The vocabulary in [`CONTEXT.md`](../CONTEXT.md) and the decisions
in [`adr/`](adr/) are authoritative.

## Lifecycle

Every exported Margin verb follows the same explicit lifecycle:

1. **Capture and admit.** The public verb captures `.by`, `.grouping`, and,
   for summaries, `...` exactly once. It rejects unsupported input classes and
   invalid verb-specific options before preparing an operation.
2. **Prepare.** `prepare_margin_operation()` validates common options,
   interprets persistent input groups as fixed keys, ungroups the input,
   discovers the backend and column names, validates an optional output
   Grouping set identifier name, acquires one typed metadata snapshot,
   compiles the Grouping specification into a Grouping plan, and derives
   Margin-column metadata. Locally detectable errors are rejected before the
   typed metadata read.
3. **Execute.** The verb passes the prepared Margin operation to exactly one
   of `execute_margin_summary()`, `execute_margin_expand()`, or
   `execute_margin_nest()`. The executor performs its schema-aware preflight,
   calls `validate_margin_operation()` immediately before low-level work, and
   selects or invokes the appropriate adapter.
4. **Finalize.** `finalize_margin_operation()` starts from an ungrouped
   result, restores factor Margin columns, places fixed keys and grouping
   dimensions followed by the optional Grouping set identifier first, and
   leaves row ordering unspecified by default. When `.sort` asks for a Margin
   order, it applies that order after restoration, so a factor dimension
   sorts by its restored levels, and after initial placement, so the
   `ORDER BY` is the outermost one. Local results then reapply Margin-column
   placement. The key comes from the Grouping plan the
   module already holds, so no verb kind is passed in. See
   [ADR 0018](adr/0018-order-margin-results-by-grouping-structure.md).

`nest_with_margins()` returns the common ungrouped result.
`nest_by_with_margins()` collects that result when necessary, preserves its
special empty-input behavior, and adds row-wise grouping by the visible keys
only after common finalization. It is kept even though `dplyr::nest_by()` is
not a stable upstream API and may eventually be deprecated in favor of
`tidyr::nest()`, because its row-wise return shape is what a per-margin model
or report is written against. Both reach the lifecycle above rather than one
calling the other.

The lifecycle is deliberately explicit:

```text
public verb
  -> prepare_margin_operation()
  -> execute_margin_summary() | execute_margin_expand() | execute_margin_nest()
  -> finalize_margin_operation()
  -> optional nest_by row-wise grouping
```

It is not a callback runner, and the shared module never records or switches
on a verb kind.

## Module responsibilities

Each subsection here writes down what one module owns and what it leaves to
another, which its file does not show on its own; the section covers the
modules where that has been needed, and not the contents of `R/`, which is
what says which files exist.

### Margin operation (`R/margin-operation.R`)

Owns the shared prepare and finalize lifecycle, common option normalization,
grouped-input normalization, the package-private Margin operation value, the
shared semantic Margin label validation entry point, and propagation of the
public call in Package conditions. Preparation stores only canonical derived
state needed by execution and finalization; a Margin operation is single-use
state for one public call.

### Backend metadata (`R/backend-metadata.R`)

Owns backend-neutral column-name discovery, creation of the typed selection
proxy, column prototypes, and factor metadata. One typed proxy is acquired
during preparation and reused for Grouping plan compilation, summary
selections, prototypes, and factors. Arrow reads schema metadata; backends
that require a zero-row collection do it only at this seam.

Backend classification and capability discovery live separately in
`R/grouping-backend.R`. They describe whether metadata can be read, factors
can be restored, and native grouping sets are supported; they do not own the
Margin operation lifecycle.

### Grouping plan (`R/grouping-plan.R`)

Owns validation and compilation of a Grouping specification into the
backend-independent Grouping plan: fixed keys, resolved dimensions, expanded
grouping sets, their one-based occurrence identifiers, and the duplicate-set
policy. It resolves selections against the prepared metadata but does not read
a backend or execute a Margin operation.

Grouping specification kinds are governed by one private strategy registry in
this module. Each kind rule owns empty-argument validation, validation of
nested specifications, and expansion dispatch. Structural preflight remains
separate from validation that depends on resolved selections, and nested
specifications are validated before their parent-child relationship. The
registry is used only while compiling; neither it nor the source specification
is retained in the resulting Grouping plan.

A Nested specification position reads its argument by spelling, because the
alternative reading is a column selection and evaluating every nested call
would run a selection helper outside a selection context. A specification a
caller's own function returns therefore reaches selection resolution, where
tidyselect refuses it as an unusable subscript, and that one refusal is
replaced by a Package condition naming the recognized forms and the binding
that works. Being marginplyr's own report about a position of its own, it is
parentless, as a share selection naming something ineligible is. The refused
value is read from the condition rather than by evaluating the argument a
second time to identify it, so identifying it adds no evaluation. What each
shape of nested argument costs a caller is written down in
[ADR 0008](adr/0008-centralize-grouping-specification-kind-rules.md), in *one
reading of a recognized nested argument* and *one context rule for recognized
constructor-shaped caller calls*. The latter records accepted behavior awaiting
implementation. The replacement covers the argument the position owns and not a part
of one: a specification written inside a selection keeps tidyselect's report,
which names the sub-selection and is accurate about it — and where the input
has a column of that name, tidyselect refuses nothing at all, because the
column is what a selection means by a name the data holds. Every other
selection failure is re-raised as it arrived, so an External condition still
reaches the caller with its own class, diagnostic, and cause.

One argument has both readings available, and it is decided in the structural
preflight rather than by the spelling gate: a bare name that is a column of
the input and is bound to a specification of a kind the position admits. It is
refused, naming both readings and the spelling that settles each, because
either precedence would decide by the input what the spelling decides
everywhere else, and would decide it silently
([ADR 0026](adr/0026-refuse-a-nested-name-two-readings-claim.md)). Which kinds
a position admits is derived by asking that position's own rule from the kind
registry, so there is no second list of what nests inside what, and it is
asked before the binding is read: a position admitting no kind reads nothing.
Where the binding is read it is read once, in the preflight, which runs once
for an operation and is handed to the compilation passes. So is every other
nested argument the position recognizes as a specification: the preflight
records what each one resolved to, and the passes read that record rather than
evaluating the argument again. That read is the one caller evaluation this
position adds, and ADR 0026 records what it costs.

### Margin label (`R/margin-label.R`)

Owns label normalization, factor/backend restrictions, optional collision
checks, and applying a label or typed missing value to an omitted dimension
in a portable branch. Preparation normalizes the label and creates the
metadata it needs; semantic validation is delayed until the verb executor has
completed its schema-aware preflight and is about to execute.

Column-vector element names follow [ADR 0043](adr/0043-follow-native-column-element-names.md).
Display conversion retains the names of the actual branch vector; omitted
dimensions receive unnamed replacements. No source-element names snapshot
is captured. Local nesting partitions original vectors into cells before
combining grouping-set branches. The dtplyr fold retains representative display
vectors while grouping by original identity keys, then combines their current
element names without scalar summary repair. Outer keys and original inner
columns follow their respective native references.

### Factor (`R/factor.R`)

Owns restoration of factor and ordered-factor Margin columns from the metadata
captured during preparation. Its backend methods preserve levels and ordering
after labels have been materialized; it does not acquire metadata itself.

Factor reconstruction retains its existing backend-specific levels and ordered
status contract. Other source-derived classes and class-owned structural state
follow the native references in
[ADR 0044](adr/0044-follow-native-references-for-input-classes.md), separately
from the variable-label and dataset-attribute policies in
[ADR 0042](adr/0042-preserve-variable-labels-through-margin-operations.md).
A direct
data.table outer result is reconstructed from a generated empty data.table
template. This follows native outer classes without copying the source's keys
or frame metadata onto the changed result. Original nested columns and cell
objects retain their scoped native guarantee; newly generated list and frame
subclasses retain only their contents and row-count contract.

### Variable labels and dataset metadata (`R/margin-metadata.R`)

Owns the scoped variable-label and dataset-reference policy in
[ADR 0042](adr/0042-preserve-variable-labels-through-margin-operations.md).
Preparation captures source labels from the existing typed snapshot. Native
summary results supply their own label evidence before branch binding; labels
are never inferred from expressions or output names. Eager binding restores
native union dataset metadata without repeated copying. The dtplyr summary
call retains the balanced native unions and source graph, carrying only scalar
label evidence until the final union resolves it.

Generated nested cells receive the appropriate native inner-frame metadata
for their grouping-set occurrence, separately from outer-frame metadata.
Finalization restores source labels after display conversion and factor
reconstruction. Lazy direct collection uses construction-time labels; a query
boundary prevents a later ordinary operation from reusing that capture for a
newly computed column. No metadata path reads source rows or runs a second
native reference pipeline.
For grouped dtplyr summaries with shares, an execution-local environment clone
of the native bracket method retains its optimizer and evaluates its input
once. The `Cdogroups` boundary receives the optimized expressions with their
original validators; `gforce` guards each native primitive before the next
expression and before native padding.
Native `Cghead`, `Cgtail` and `Cgshift` calls supply already-coerced indices.
These private boundaries are confined to `native_margin_subset()` and
`native_margin_primitive()`; unknown shapes stop rather than bypass validation.
Runtime callee checks retain the
original guarded expression for unproven bindings. No function body or package
namespace is modified, and no caller method is invoked to predict optimization.

### Summary selection (`R/summary-selections.R`)

Owns summary-only semantics: rejecting the removed `.groups` option — along
with the near misses that resemble it — and branch-local
grouping-context helpers, resolving `across()` and `pick()` selections while
excluding every fixed key and grouping dimension, predicting known output
names, and preventing summary outputs from overwriting grouping columns. These
checks occur before semantic label validation, including any opt-in lazy
collision query.

### Static expression reading (`R/utils.R`)

Owns what a summary expression *says*, and decides nothing about it: the name
and namespace a call carries, the head and arguments a walk descends into and
the node rebuilt around them, the expression an argument carries when it
arrived as an injected quosure, which arguments a call captures as language
rather than evaluating, which primitives resolve a name or evaluate language,
and which language object a call is statically known to build.

The searches, rewrites, and dependency walk respect data-mask ownership through
`independent_mask_call_parts()` in `R/contextual-helpers.R`. They traverse a
nested operation's input expression but leave its other arguments to that
operation (ADR 0019, *Amendment: independent data-mask ownership*). The
selection rewrite also enters the arguments of one dtplyr translates.

It also owns the one reading of a redundant pair of parentheses. `(` is the
identity function, so `(f)(x)`, `(f(x))`, and `f(x)` are one call written three
ways, and the readers here answer the three alike — which is what gives every
analysis above that property at once instead of each family recognizing
whichever forms someone wrote out (#178, ADR 0019). Name and operands are read
through the same unwrapping, so a node cannot be named as its content and
subscripted as its wrapper. What inherits the reading is an answer taken from
these readers; a site that puts a shape test to the caller's own expression
asks for it instead, which is ADR 0019's third amendment (#259).

The unwrapping is syntactic and stops there: it reads a name that is written,
never one that would have to be looked up. So `(get("f"))(x)`, `(function(x)
x)(1)`, and `("f")(1)` carry no name for a spelling to be recognized by, under
the conservative #130 policy. What this module does with an unnamed head is a
separate question it answers separately — `static_callee_name()` resolves
`get("f")` and its siblings to the primitive they name, because the share
dependency walk has to over-report a lookup it cannot see through rather than
recognize a helper by it.

Saying what a part is written as belongs here for the same reason as reading
it. `call_part_label()` writes one back into a diagnostic and
`injected_quosure_clause()` says that an argument arrived by injection and what
it carries (#169) — both report what the expression says and neither
decides anything about it, since which message composes the clause, and whether
to refuse at all, stays with the analysis that asked. Two refusals in different
modules describe the same written form, so the words for it are one module's
rather than each caller's; `rlang::as_label()` reading `.data$region` as
`region` is the kind of thing that would otherwise be got right in one of them
and not the other.

Four analyses read through it and each decides for itself — the share
dependency walk, the two rewrites, and the three searches — so the module is
shallow by design where the ones below it are deep. It is also why the
dependency runs one way: a reader that lived in `R/share.R` would make the
grouping-context rewrite reach into the contextual-share module for a fact
that is not about shares (#179).

### Static bindings (`R/static-bindings.R`)

Owns static proofs about lexical functions, environment values and visible
binding mutations. Summary output-name prediction, the dtplyr key rewrite,
and the contextual share dependency walk use these proofs without evaluating
caller expressions. The key rewrite carries local binding names across
statements without tracking the values they hold.

### Recognized spellings (`R/contextual-helpers.R`)

Owns which names a Margin verb recognizes before anything runs, and decides
nothing about what recognition then does. One table keyed by family carries
each family's spellings, the namespaces a recognized call may be qualified
with, and whether its spellings are Contextual helpers; every site that reads
one of those spellings derives from it, and their namespace test exists only
here (ADR 0019).

The language-capture primitives are read statically too and are deliberately
not among them. `language_capture_formal()` and `captured_call_parts()` above
carry the base primitives and qualified additional captures with namespace tests of
their own, and it is a different test: a capture is refused where the head
names a binding the analysis can see, so it answers to the calling environment
where every family in the registry refuses to.

That difference is what makes the parenthesis reading above split at one point.
A bare parenthesized head is a recognized spelling here and is *not* a capture there:
`(quote)(share)` evaluates its head as a value, so any binding wins and the walk
reports the read it would otherwise hide, while `(pick)(units)` is dplyr's
`pick()` however the caller has bound the name.

Qualified `base::bquote()` contributes its explicit substitution operands to the shared
walks. Its literal language and qualified `rlang::expr()` and `rlang::quo()`
captures stay unchanged; statically recoverable captures reopen at evaluation.
Splicing is refused when its control does not rule it out (#832).

Two families derive their spellings from the module that owns them —
contextual shares from `share_kind_rules()`, Grouping specification
constructors from `grouping_kind_rules()` — so a helper added to either is
recognized without being written down twice. This module therefore reads two
deep modules as well as `R/utils.R`, and both of those two read it back;
stated baldly that is a cycle, and what keeps it from being one in practice is
that every entry in the table is a function, so a family lookup evaluates no
other module's table than that family's owner's. `R/utils.R` reads every family
that writes its own names, in `static_symbol_facts()`; it does not evaluate the
share family.

That is the property worth checking rather than the layering, because the
layering alone would not say which module reaches which. Under it, the only
module that evaluates `share_kind_rules()` through this table is `R/share.R`
itself, asking about the spellings it owns — a module reading its own table
through a shared reader, which is what the section above describes rather than
what it forbids. What it forbids is the grouping-context rewrite reaching into
the contextual-share module for a fact that is not about shares, and a
`grouping_helper_name()` lookup evaluates no family another table owns. Built
eagerly it would evaluate every family the table holds, which is that reach
arriving one module further out; `test-contextual-helpers.R` asserts it does
not.

### Generated SQL layers (`R/sql-layers.R`)

Builds a projection, rename, order or constant filter on a dbplyr query without
calling a dplyr verb; see
[ADR 0048](adr/0048-build-and-render-generated-sql-layers-directly.md) for why.
Its functions take the names and expressions the package itself holds, and
return the query a verb would. It decides nothing about which layer an
operation needs.

Where a class ahead of `tbl_lazy` is not one dbplyr or marginplyr gives, or has
its own method for one of `sql_verbs`, and for any query whose result this
module does not know, one of a class or with a field that `sql_known_layer()`
does not name included, the verb is called;
`sql_group_columns()` returns `NULL` there instead. The fields of dbplyr's
queries are what this module gives up for its speed: `test-sql-layers.R`
compares its functions with the verbs, so a dbplyr release that changes the
fields fails there.

### Rendering (`R/sql-render.R`)

Renders a dbplyr query to the SQL and conditions `dbplyr::sql_render()` gives
(ADR 0048).
`show_query()`, `collect()` and a caller's later verbs reach this module through
dbplyr's own generics.

It holds nothing between renders, and it sends no query. A query with a
layer `sql_known_layer()` does not know goes to dbplyr whole, a layer of a kind
this module does not write goes to `dbplyr::sql_build()`, and a query it fails
on is rendered again by dbplyr, so that a refusal is dbplyr's own. Its state
travels as an attribute of the connection, so a connection that is a reference,
whose attributes are the caller's own, is left to dbplyr whole.

### Contextual shares (`R/share.R`)

One deep private module owns every contextual-share responsibility: request
planning, denominator mapping, source validation, ratio calculation,
collision-safe temporary names and their cleanup, and backend adapter
dispatch. Its file is large because the module is deep, not because it is
several modules sharing a file; splitting it would move the seam without
shrinking the interface.

It serves two helpers, `share_of_parent()` and `share_of_total()`, which
differ only in their denominator. Everything else — the source contract, the
`across()` grammar, output naming, the value rules, and the backend
boundaries — is one implementation, which is why the shared machinery is named
`share_*`. Each request carries its *kind*, and `share_kind_rules()` is the one
table describing a kind: the name a caller writes, the terms its diagnostics
use, what it requires of the compiled Grouping plan, and the denominator
mapping. Detection reads that table backwards, from a written name to
its kind, so no message and no branch names a helper independently and a third
helper is one entry with no second site to answer for it. See
[ADR 0017](adr/0017-calculate-total-shares-against-the-grand-total-set.md).

The names that stayed `parent_*` — `parent_set_ids()`,
`check_parent_grouping_spec()`, `check_parent_grouping_kind()`,
`build_lazy_parent_mapping()`, and `add_lazy_parent_join_keys()` — are the
ones that genuinely resolve a *parent* occurrence, and no Total share reaches
any of them.

The exported helpers in this file are only context guards: reaching either
body means the helper was called outside a Margin summary, so it always
raises. The rest of the module is private and is reached through six entry
points, and no other:

- `preflight_shares()`, called from the public verb's admission block
  before preparation, which reports which share kinds the call requests and
  rejects statically impossible forms;
- `plan_share_expressions()`, called by `plan_summary_expressions()`
  in the summary-selection module, which rewrites the captured summary
  expressions into ordinary summaries plus planned share requests;
- `wrap_share_sources()`, called from the same place immediately afterwards,
  which wraps each referenced source summary in the validator its backend can
  execute;
- `protect_dtplyr_share_measure()`, called by the portable adapter after
  dtplyr translation, which aliases supported data.table special input
  measures while preserving lexical ownership and the source validator's
  selected-column mapping;
- `guard_sql_share_projections()`, called by both SQL summary adapters with
  the resolved projection and share source names, which checks the
  cardinality of supported direct `UNNEST()` projections in the result query
  ([ADR 0010, amendment #1442](adr/0010-compute-parent-shares-as-a-contextual-summary.md#amendment-1442-direct-sql-unnest-checks-source-cardinality)); and
- `execute_shares()`, called by `execute_margin_summary()`, which
  receives the prepared Margin operation, the staged ordinary-summary result,
  all planned requests, and the verb's `.check_share_source`. It needs the
  argument because whether a backend can establish an eligible source is
  settled here, and a backend that cannot is refused rather than read.

Planning and wrapping are two calls rather than one because the summary
selections have to be resolved between them: the plan names which summaries a
share depends on, resolution turns `across()` into the columns it expands to,
and only then can the validator be wrapped around the right expressions.

`share_grouping_spec_validator()` is additionally passed to
`prepare_margin_operation()` as a validation hook, so a Parent share's
rollup-only restriction is checked with the rest of grouping validation
instead of after it. It answers `NULL` unless a Parent share was requested:
whether a plan contains the Grand total set is a property of the compiled
plan, not of the specification, so a Total share's requirement is checked
against the plan by `check_share_grouping_kinds()`.

The responsibilities divide as follows:

- **Planning** analyzes the ordinary summaries preceding each request,
  retains candidate-name provenance for duplicate, expanded, ineligible, and
  unknown sources, validates direct and `across()` grammar, resolves
  name-based tidyselect against preceding ordinary summaries only, and checks
  output-name collisions against fixed keys, dimensions, ordinary summaries,
  the Grouping set identifier, and other contextual shares.
- **Validation** applies one eligible-type rule to every backend, and only
  where its answer comes from is a backend question — never from a row of the
  caller's data, which is ADR 0020. `share_source_checker()` chooses among
  three answers, once above adapter selection. A materialized result carries
  its summaries' own types, so `check_share_source_types()` reads them off it.
  Local and dtplyr operations additionally wrap the referenced source
  summaries in a type-and-cardinality validator inside the ordinary summary
  itself, so validation costs no extra pass over the input and no
  validation-only query. A direct SQL aggregate returns one value per grouping
  row. DuckDB and PostgreSQL also check supported direct `UNNEST()` share
  sources at execution through `guard_sql_share_projections()`. A database
  applies the type rule itself and reports an ineligible summary at collection,
  unless its dialect converts a value of another type to a number,
  in which case nothing applies the rule and the share is refused;
  `share_dialect_verdict()` decides which, with at most two queries
  referencing none of the caller's tables — a probe, and a control
  sent only when the probe is rejected, so that a dialect which refuses is
  told apart from one whose scaffolding or connection failed. It caches only
  the two measured answers, so a dialect that answers is asked once and a
  question that could not be answered is asked again rather than refusing
  every later share on that dialect (ADR 0020); and
  `.check_share_source = FALSE` calculates the share anyway. Arrow is rejected
  before any of this.
- **Mapping** derives each row's target occurrence from `share_kind_rules()`.
  Parent shares skip duplicate occurrences while finding the next strictly
  less detailed set. Total shares target a Grand total set within the fixed
  partition. Retained typed keys identify denominators before Margin-label
  conversion.
- **Calculation** attaches denominators through the selected adapter and
  applies shared double-division rules for own-denominator rows, missing
  numerators, and missing or zero denominators. Each request's placeholder
  preserves its position in the caller's written expressions.
- **Cleanup** drops temporary typed keys, denominator columns, and matching
  or partition aliases allocated through `new_margin_internal_names()`.

Adapter selection is a lookup on the prepared backend kind. Every adapter
receives the operation, staged result, planned requests, internal Grouping set
identifier, requested share kind, and retained typed keys. See
[ADR 0014](adr/0014-select-parent-share-adapters-from-prepared-backend-kind.md).

| Adapter | Backend kinds | Denominator lookup |
|---|---|---|
| Row-matched | `local`, `other` | Missing-safe join |
| dtplyr | `dtplyr` | Scalar selection within grouped mutation |
| General dbplyr | `duckdb`, `postgres`, `sql` | Conditional aggregate over a full window partition |

The lazy adapters read one staged relation so a volatile source summary's
visible denominator is the one used in its shares. Partition keys retain the
backend's grouping equivalence, including SQL collation and missing keys.
SQL fixed keys receive private aliases while window partitions are built so
pronoun-like column names remain columns. DuckDB binds the staged values in
an execution-time CTE before calculating either share kind (ADR 0014's #1141
amendment). No adapter collects or materializes
an input while constructing the result.

Arrow is rejected at the immediately earlier executor boundary because no
ordinary-summary query may be staged for a valid Arrow contextual-share
request. The rejection runs after request planning and common Margin-operation
validation, uses only the operation's prepared backend kind, and adds no
wrapper, hook, sentinel, or extension seam. Its reason is the numerator's
source summary, which both helpers share, so it names whichever helpers the
caller wrote rather than a fixed one. Other Arrow Margin operations continue
through the ordinary summary, expansion, and nesting paths.

### Conditions (`R/conditions.R`)

`abort_marginplyr()` is the only constructor for a Package condition. A
Package condition is raised exactly when the caller can avoid it by rewriting
the call within the documented public interface; unreachable invariants and
upstream defects use bare `stop()` or `stopifnot()`, and an External condition
propagates with its class, diagnostic, and cause untouched. `marginplyr_error`
is the only promised class. See
[ADR 0015](adr/0015-separate-package-conditions-from-internal-invariants.md).

The rule is not mechanically enforced, so both directions of the boundary are
review surface: a Package condition demoted to `stop()` silently leaves the
public contract, and an invariant promoted to `abort_marginplyr()` silently
enters it.

It is also the interpolating entry point. A call site passes an unexpanded cli
template and the constructor expands it in the site's own frame, so it owns the
message's shape as well as its class: a short refusal plus `i` bullets, one
inline style per subject, `{?}` for every plural, and caller-derived text
interpolated as a value rather than concatenated into the template. See
[ADR 0023](adr/0023-author-diagnostics-in-the-cli-idiom.md).

The expansion happens as the condition is raised, and then `rlang::abort()`,
rather than when it is read.
`cli::cli_abort()` would format at retrieval, and that pass collapses a run of
whitespace inside an interpolated value as readily as inside the template, so a
column the caller named `a  b` was named `a b` in the refusal. Raising expanded
keeps the caller's spelling, at the cost of wrapping to the reader's width. See
[ADR 0024](adr/0024-spell-a-callers-subject-as-the-caller-wrote-it.md), which
also records the two spellings no route keeps.

`test-diagnostic-authoring.R` gates the injection and plural rules together, by
failing any `abort_marginplyr()` call whose message argument is not authored in
the source: a literal, or a `c()`, `paste()`, or `paste0()` over arguments that
are each authored in turn. So a template splicing a computed value and an
`if`-spelled noun are one violation seen from two sides, while a sentence split
at a space to fit the margin is not one — ADR 0023's second amendment records
why that split is unavoidable. It pins the spelling promise beside them, in
both directions.
The gate reaches every diagnostic this package raises: #223's phase 3 finished
re-authoring `R/` file by file, so the transitional sibling that let a
not-yet-re-authored site hand an assembled string across as a value is gone,
and with it the snapshot that counted what was left.

`test-diagnostic-pluralization.R` gates the other half of the plural rule, and
it is a coverage question rather than an authoring one: every diagnostic this
package pluralizes has both arms reached by a test, with the inflected span
asserted in each. The set is derived from the namespace rather than listed —
a `{?}` in an `abort_marginplyr()` template, the one `cli::pluralize()`
sentence `report_branch_warnings()` writes, and the `if` a bare `stop()`
invariant spells a plural with, ADR 0023 excluding those from the idiom — and
the file's coverage table says where each one is pinned. Both directions fail:
a derived site the table does not name, and a table entry naming no site. It
replaced a hand-authored census that had drifted twice without failing
anything (#236). Neither gate runs a diagnostic; the pins beside them do.

It also owns the one reading of a condition another package raised.
`condition_chain()` answers the conditions a `parent` chain holds, outermost
first, and decides nothing about them. tidyselect wraps a failure raised inside
a selection helper, so the two refusals that read such a failure — the
contextual-share `across()` diagnostic and the Nested specification one —
cannot count on the condition they caught carrying what they need: a bare
subscript is refused at the top of the chain and one inside `all_of()` a layer
below it. Each walked the chain for itself until this named it once (#193).
Each keeps its own question of the answer — one collects the refused character
subscripts, the other tests a class against an argument's label — because the
traversal is the only part they share.

The rest of the module owns the Condition context around an External condition
one grouping-set branch raises. `with_branch_conditions()` restates the
grouping values dplyr reports under the branch's internal key columns, and the
blamed call, in the names the caller wrote; it withholds a branch warning as it
is raised so that `report_branch_warnings()` can report a Repeated condition
once, with a count of the further grouping sets that raised it, or not at all
where ADR 0021's #1976 amendment has a translation's report stand for it. Only
the portable adapter uses it, because it is the only path that evaluates a
caller's summary expression more than once. See
[ADR 0021](adr/0021-report-a-repeated-execution-condition-once.md).

### Native adapter (`R/grouping-adapter-native.R`)

Owns the dbplyr `GROUPING SETS` summary path. It rewrites grouping helpers for
SQL, reserves collision-free display flags, attaches the grouping sets to an
isolated lazy-query node, and renders that node for confirmed native dialects.
It receives the compiled plan and executor-prepared inputs; it does not
prepare, validate, or finalize a Margin operation.

It owes a Condition context too, over the condition raised while the verb runs
that quotes the rewritten expression: an error dbplyr raises translating the
caller's rewritten summary expressions. It restates that error's argument and
its blamed call, and needs no third part, because it groups by the caller's own
columns. See
[ADR 0022](adr/0022-quote-the-callers-own-spelling-in-a-condition-context.md),
whose *Scope* is why that error is all it restates.

### Portable adapter (`R/grouping-adapter-union.R`, `R/dtplyr-nested-keys.R`)

Owns branch materialization and `UNION ALL` composition. The summary path
summarizes each grouping set, checks dynamic names, restores visible grouping
keys, and labels omitted dimensions. Expansion emits one labelled input branch
per grouping set; dtplyr nesting builds on that expansion in its verb executor. Like
the native adapter, it consumes derived inputs and does not own the lifecycle.

Because it is the one path that summarizes the caller's own expressions once
per grouping set, it is the only one where a Repeated condition exists and the
only one whose grouping values arrive under names the caller never wrote: it
wraps the branch summary alone in `with_branch_conditions()`, so that the
checks and builders around it keep raising their Package conditions unchanged.

The same fact gives it a second responsibility, and ADR 0025 is where the
decision behind it sits. Two readings raise the refusal and they fail in
opposite directions:
a handler on the backend's own warning, which is raised before it reads, and a
guard on the branch result's class, which cannot stop matching but answers only
after the branch has run. Both are scoped by `arrow_input_classes()` from
`R/grouping-backend.R`, Arrow being the only Absorbing backend and the refusal
naming it.

`combine_margin_branches()` is the one place the package combines a branch
list, and the contextual-share module calls it for its denominator mappings
rather than folding its own. It chooses its strategy from the branches, not
from the operation's backend: an eager list is combined in a single
`vctrs::vec_rbind()` with name validation that preserves valid names, behind an
explicit column check that keeps the strictness
`union_all()` supplied, and a lazy one is paired and halved. That makes the
eager path one pass over the branches and the lazy path `O(n log n)` with
nesting depth `log2(n)`, in place of the quadratic pairwise fold both used to
take. It matters because a cube over ten dimensions is 1024 branches and the
local backend has no native grouping-sets capability to avoid them.

## Opaque Margin operation seam

The class name, fields, and constructor of a prepared Margin operation are
package-private and are not compatibility contracts. Public verb bodies and
tests pass the value as a whole. They must not inspect it, cache it, return it,
or construct it independently.

Direct field reads are confined to:

- the Margin operation module, for validation and finalization;
- the three dedicated verb executors, for their schema-aware preflight and
  calls into low-level adapters;
- `execute_shares()`, which reads the prepared backend kind to select an
  adapter and a source checker, and the caller-visible Grouping set identifier
  name to restore it after the join;
- the contextual-share source checkers, which read the prepared backend — its
  kind, for the one that asserts it may check nothing, and its dialect, for
  the one that asks whether that dialect converts — and the input it prepared;
  and
- the three contextual-share adapters, which read the Grouping plan and
  nothing else.

The native and portable Grouping adapters receive the specific derived values
they need, not the Margin operation itself. The contextual-share adapters and
source checkers take it whole because they are dispatch targets of one
signature rather than independent entry points. This boundary lets the
operation, Grouping plan, and backend representations change without spreading
field access through public verbs or adapters.

## Exit actions and interrupt suspension

R's evaluator delivers an interrupt or a time limit at a poll
(`R_CheckUserInterrupt()`), and that poll delivers only while interrupts are
not suspended; what else delivers is named below. An
exit action -- `on.exit()`, `tryCatch(finally = )`, a scoped helper such as
`rlang::local_options()` -- is evaluated like any other code, under the
suspension its frame was entered with. One on a frame entered with interrupts
enabled can therefore be left before its first statement, and a
`suspendInterrupts()` written inside the action is entered too late to prevent
that.

Where something relies on an exit action having run, one of two shapes holds
it:

- **The action's frame runs inside the suspension.** The function calls an
  inner function as `suspendInterrupts(inner())`, and `inner()` registers the
  action. `render_sent_query_sql()`, `probe_share_dialect()`,
  `duckdb_dynamic_pivot_probe()`, `grouping_helpers_reach_sql()`,
  `dplyr_auto_name()` and `watch_for_absorption()` are written this way: a
  skipped action would leave an option changed, a savepoint open in the
  caller's transaction, or a private database open, after the call.
  `sqlite_publish_destination()` holds its `tryCatch(finally = )` the same
  way, calling `tryCatch()` inside `suspendInterrupts()`.
- **The state belongs to a live frame.** A reader derives it from the frames
  that are live. The recording scope (ADR 0027, *ownership follows live
  recording frames*) and an invocation's `invoking` status (ADR 0037,
  amendment for #1871) are held this way, because the code between entry and
  exit must stay interruptible. `with_sent_query()`'s exit store of a terminal
  status is an attempt the reader does not depend on.

Every other exit action is an attempt, and no comment or contract says more
of it: the warning replays in `summarize_margin_union()`,
`plan_summary_expressions()` and `plan_first_local_across()`, which ADR 0035
leaves interruptible; the resumption observer `observe_sent_query_resumption()`
injects; the private DuckDB connection `duckdb_stored_macros()` closes,
which DuckDB's finalizer closes too; and what `nested_mask_thunk()` and
`read_beside_held_keys()` change around and in data.table's evaluation frame,
which is made for one evaluation of the query, so nothing outlives a skipped
one.

The remaining functions that change the suspension register no exit action:
the five tracked calls' entry shields (ADR 0027),
`sqlite_with_compute_savepoint()`, `sqlite_compute_name_resolves()`,
`sqlite_virtual_sources_clear()`, `coalesce_margin_interrupts()` and
`probe_share_dialect_answer()`. `sql_render_state()` changes neither: the
`dbplyr::with_dialect()` it calls sets an attribute on a copy of the
connection, and the scan reads the name as that of a scoped helper.

A suspension covers only those polls. A non-zero `Sys.sleep()` on Unix
delivers a pending interrupt inside it. `R_ProcessEvents()` raises an expired
time limit inside it without consulting the suspension: on Windows through
`Sys.sleep()`, whose wait calls it, and on every platform through compiled
code that calls it. A driver may also install its own signal handler. So code
inside a suspension does not take "nothing was delivered here" as a fact
about a backend call.

R clears a time limit as it raises it, so a catch-all `error =` handler that
takes one leaves the rest of the call unbounded. A handler that must not
consume a limit therefore recognises the delivered condition with
`is_time_limit_error()` and re-signals it; `probe_share_dialect_answer()`'s
handlers do (#1872).

A catch-all handler in `R/` whose reading of a caught error lets the call go
on -- a fallback value, a wrong answer, a verdict -- recognises a limit and
re-signals it (#1873); `unless_time_limit()` is that recognition for a handler
returning a value. It may accept the limit instead, with a comment naming the
code, only where its guarded call runs base R or marginplyr code that
evaluates nothing another package or the caller supplies: R's parser,
`match.call()`, static values, a read of an already-loaded binding. A limit
lands there only by expiring within that step. Code from another package --
rlang, tidyselect, glue, a driver, a namespace's `.onLoad` -- or from the
caller is a step a limit can be expected to land in.

A handler outside a suspension whose reading ends the call needs neither: it
re-raises what it caught, raises its own error with it as `parent`, or
replaces it with a refusal, as `share_dialect_can_be_asked()`'s does. Inside a
suspension, a handler whose guarded call runs a driver on the caller's
connection or a caller's expression, function or method recognises a limit
whatever its reading, so that the limit and not a refusal reaches the caller.
One that re-raises the caught condition unchanged already does. Accepting the
limit there instead takes a comment saying what re-signalling it would lose.
The inventory each handler was classified in is
`investigation/catch-all-handlers-and-time-limits-2026-12-01.md`.

`test-exit-actions.R` snapshots the functions that register an exit action or
change the suspension, so a new one is placed under this section when the
snapshot moves. The measurements are in
`investigation/exit-actions-under-pending-interrupts-2026-12-01.md`.

## Test seams

The primary compatibility seam is the four exported verbs:
`summarize_with_margins()`, `expand_with_margins()`,
`nest_with_margins()`, and `nest_by_with_margins()`. Tests should observe
rows, columns, types, grouping, errors, laziness, and SQL semantics through
those interfaces. They must not assert the Margin operation class, fields,
constructor shape, or internal helper order.

The test suite divides supporting contracts by module; `tests/testthat/` is
what says which file holds which.

A test asserting below the seam, or through it on an observation from below,
says why in its own file, beside the assertion that reason licenses.

Package conditions are not tested in one file. Each module's tests assert the
`marginplyr_error` class next to the behavior that raises it, while the
matching tests assert that an External condition keeps its original class.
Keeping the two halves adjacent is what makes the boundary in ADR 0015
reviewable.

Backend tests may instrument a backend seam or inspect semantic query shape,
but should not couple to the Margin operation representation or require
byte-for-byte SQL formatting.

One rule keeps a test's cost down:

> Compute a reference, an input or a result once, outside every loop whose
> variable it does not depend on.

### Structural gates

Some properties this package holds itself to are properties of every call site
rather than of any one call, so no run of the verbs can observe them: that a
hazardous shape is written nowhere in the package, that a shape which must have
one home has exactly one, that everything of a kind is covered. A test
asserting one of these is a *structural gate*: it reads the package's own
expressions instead of its results, so a violation fails it wherever it is
written, including in code no test executes.

Such a gate reads the loaded namespace rather than the sources under `R/`,
because `R/` is not installed beside the tests — under `R CMD check` the
sources sit outside the `.Rcheck` directory, and in a CRAN-style installed copy
they are gone. That is why a gate reading it needs the package loaded through
`pkgload::load_all()` or an installed dev build, and it is also what keeps the
gate free of a `skip_if()` that `verify-backend.R` would read as a job skipping
for a reason other than a withheld backend. A gate whose subject is the test
sources rather than the package reads those instead, and needs neither.

Comment rules in `AGENTS.md` are outside these gates. Whether a paragraph
re-derives an argument another file owns is a semantic property: a scan over
`R/` either fires on comments that are correct or finds almost nothing, and a
bound on a block's length is answered by one blank `#` line. A comment is not
in a loaded namespace the way a name and a body are. A `srcref` opens at
`function(`, so no header is inside any of them, and an installed package
carries no `srcref` at all, `keep.source.pkgs` being `FALSE`. Such a gate would
have to skip where every existing one runs, and `verify-backend.R` fails a job
for a skip naming no withheld backend.

Reading a namespace that way is two operations — enumerating the functions it
binds, and recursing over one parsed body — and both live in
`tests/testthat/helper-namespace-walk.R`, which every gate takes them from. The
recursion is shared rather than rewritten because it has a hazard in it: a
parsed call can hold the missing-argument placeholder as one of its own
elements, and a walk that binds an element to a name raises "argument is
missing, with no default" on a body as ordinary as `sum(value[])` (#168, #174).
Written in three spellings across four sources, it answered that hazard three
different ways, one of them with a guard the shape it was written in never
needed (#229).

`test-namespace-walk.R` is what holds that state: it scans the test sources and
fails unless the enumeration appears in the shared helper alone. The
enumeration and not the recursion, because the enumeration has one spelling and
a recursion has any number — and a gate that enumerates is a gate that will
walk, so the one it can see is enough to put every walker in front of the
shared visitor. Which sources those are is derived there and listed neither
here nor anywhere else: a list of walks is a list the next walk is not on.

### Release gates

One property of this suite is not observable from any single run of it: an
optional-backend test that skipped and one that passed look the same in a
green job. A backend contract therefore has a second seam, in
`.github/workflows/release-matrix.yaml`, where a dedicated job installs that
backend alone and fails if the contract did not execute.

What this asks of a test is that it never decide on its own whether it may
skip. A test behind an optional package routes through
`skip_if_suggest_absent()` or `suggest_available()` in
`tests/testthat/helper-optional-backends.R` — never `skip_if_not_installed()`
or `rlang::is_installed()` — because only the helper can be told, through
`MARGINPLYR_REQUIRED_SUGGESTS`, that this job promised to prove that package
and an absence is a failure. `test-optional-backends.R` covers the helper
itself. Snapshot expectations belong to the same seam: testthat skips them
under CRAN semantics.

Which test files a check runs at all is a separate decision. Unless something
asks for the complete suite, `tests/testthat.R` runs the CRAN tier it
registers ([ADR 0045](adr/0045-run-a-registered-cran-tier-under-cran-semantics.md));
a file outside the tier is filtered out rather than skipped, so it adds no
skip for the gates above to read.

What the seam does not ask is that a test keep its title: no job names the
tests it executes (#93). Coverage is structural instead, resting on a policy
about what a test may require, whose one home is `AGENTS.md`'s *Release matrix*
section, rather than on a list of what each job must run.

`AGENTS.md` is the operational reference for the sites registering an optional
Suggest has to touch.

## Extending backend support

The public verbs are intentionally not S3 generics, and the private adapters
are not a third-party extension API. Backend support is added inside
marginplyr so that all backends continue to share one Grouping plan and one
prepare-execute-finalize lifecycle.

A backend change should:

1. classify the backend and declare its capabilities in
   `R/grouping-backend.R`;
2. provide typed selection metadata through the single
   `grouping_selection_proxy()` seam without adding reads in a public verb or
   executor;
3. reuse the existing portable adapter unless native `GROUPING SETS` support
   is confirmed and covered by the native adapter contract;
4. name the new backend kind in `share_adapter()` and in
   `share_source_checker()`, choosing one of the existing contextual-share
   adapters and one of the existing source checkers, or adding one. Neither
   lookup has a default: an unnamed kind stops the operation rather than
   falling through to a plausible-looking join. Answer
   `wraps_share_sources_in_summary()` for it as well — it is the third
   kind-keyed decision and the only one that cannot stop, since a kind it
   answers `FALSE` for is simply a kind whose ordinary summaries do not
   evaluate R code and therefore cannot carry the cardinality rule inside
   themselves;
5. keep label rules, factor restoration, summary selection, and finalization
   in their owning modules rather than duplicating them in the adapter;
6. add contract coverage for metadata acquisition, observable results,
   laziness, SQL strategy and composition where applicable, identifier and
   label quoting, and native-versus-portable equivalence when both paths
   exist; and
7. wire the new coverage into the release gates, per `AGENTS.md`, so its
   contracts cannot pass by skipping.

The backend capability description selects between already prepared execution
strategies. It does not replace the Margin operation, specialize the Grouping
plan, or bypass common finalization.

## Repository placement

This file, `CONTEXT.md`, and the ADRs are human-maintained contributor
material. They are separate from the generated package site in `docs/`;
`^CONTEXT\.md$` and `^design$` in `.Rbuildignore` exclude them from source
packages. Internal architecture is not duplicated into the README or
vignettes.

A review gets no file here. What a review produced records it, and what it
decided without producing anything goes where that kind of decision already
lives; `design/agents/code-review.md` routes both by kind, and #288 is where a
ledger holding the same dispositions again was retired.

An ADR is amended when its decision changed observably, and the amendment
records what the decision now is and what moved with it. The argument for
changing it is the ticket's, and the ticket is what the amendment cites: an
amendment that makes the case again is a second copy of the ticket's, and it
goes stale the way a comment re-deriving an ADR does — see *Code comments* in
`AGENTS.md`.

An ADR states a decision and the contract it sets, not a backend's observed
output, such as the position a column lands in.

## Answering a review

An answer lands with the thing that makes it checkable. A finding answered in
code lands with the test that fails without it; a finding answered in prose
lands with the citation, the command, or the reproduction the next reader runs.
An answer that lands as prose alone is a claim the next round has to check, and
that round is what `59bb476` is: it found that the previous answer's "now have
a test" covered one of the two shapes it named, and that the uncovered one was
reachable from the public interface.

Each finding is dispositioned before it is answered — the code, a test, a
workflow or verifier script, an ADR, another repository document, or a
rejection with evidence. Naming which one is what the disposition does, and a
comment is not among them: a finding a comment would answer is one of the
others.

Neither the disposition nor the fix that carries it writes a sentence into a
comment or a document beyond what the disposition is, unless a repository
document requires one at that site: a header's precondition or a `# nolint`
reason under `AGENTS.md`, an ADR amendment the ticket's Decision orders, a
`NEWS.md` bullet `design/agents/pr.md` requires, or a comment the table in
`design/agents/code-review.md` routes a disposition to. A required sentence
carries only what is required of it. A fixer's report names, for each sentence
its fix adds, the document and heading that require it; where the fixer thinks
a site needs one that no document requires, the report names the site and the
fix leaves the sentence out. On #2022, round 9's record ordered a header
rewritten and its fix wrote comments beside a change to code, and round 10
found three of those sentences false.

A disposition rests on the finding's premise as measured, not as read. A
finding that code misbehaves is reproduced at the reviewed SHA before it is
dispositioned, and a remedy it proposes is a hypothesis like its premise:
whoever answers it receives the finding with that reproduction and chooses the
remedy against the Acceptance it touches. On #1799, two findings fixed as
written each broke what an issue required — the hints of #1772 and #1773, and
#1785's refusal order — and each took a further round to undo.

A finding about prose is one of five: the prose is false, it duplicates an
argument another file owns and can drift from it, it restates what a diagnostic
rendered beside it says, it breaks a rule a repository document states, or
something a repository document is required to hold is missing from it. How
prose reads is not one, and no record holds a finding that is.

The restatement case does not reach a sentence saying what the diagnostic does
not say — a contrast, or the answer the caller would otherwise have got — which
is the page's own argument and not a copy of anything. #392 measured the
`must_error` chunks under `vignettes/` and found both forms.

Two answers join the list above when a finding is about prose. A claim found
false is deleted rather than restated, as *Code comments* in `AGENTS.md`
requires of a comment. One a repository document requires is corrected
instead, to carry only what the decision it supports rests on, measured at the
head. A finding this branch's Acceptance does not reach
becomes a ticket rather than prose added here.

Where code is misread without a comment, the finding is the naming or the
decomposition that allowed the misreading, and it is reported as that.
