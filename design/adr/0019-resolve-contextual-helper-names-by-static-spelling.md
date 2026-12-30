# Resolve Contextual helper names by static spelling

A Margin verb reads some of the names in a caller's expression before anything
runs, and rewrites what it finds. Which names those are, and whether a caller
who binds one of them in their own environment changes what the verb does, was
never written down. Issue #172 recorded the question as a spec conflict: the
package behaved three different ways across the families of names it reads, and
two of those disagreed with `dplyr::summarise()` in opposite directions.

This decision states the rule, records the mechanism behind the disagreement,
and fixes the one family whose execution did not match the analysis already
running against it.

Evidence: `investigation/contextual-helper-name-resolution.md` for what the
package and dplyr were measured to do, and
`investigation/contextual-helper-execution-mechanism.md` for which of dplyr's
two expansion paths each spelling takes, which is what the fix below rests on.

## Decision

### The rule

> A spelling whose meaning inside a Margin summary arises **only through static
> rewriting** is a **Contextual helper**: it is recognized by spelling and is
> never resolved from the calling environment. Every other name follows
> ordinary lexical and data-mask lookup.

It is stated as a criterion rather than as a list of families so that a name
added later inherits it without a second rule to keep in step. `CONTEXT.md`
carries the term.

The criterion is what a name *is*, not what marginplyr happens to look at. A
spelling marginplyr merely reads is not covered by it: `tibble()`,
`data.frame()`, and `tibble::data_frame()` are examined as possible
data-frame-valued summaries. Their argument names can reserve internal names
and classify share diagnostics, but actual output collisions are checked after
evaluation, since argument names can differ from the columns produced (#674).
They are ordinary functions that really run, and a caller who binds `tibble`
gets their own function. Nothing about their meaning arises from rewriting, so
they are not Contextual helpers and this decision does not reserve them.

### Namespace forms

A spelling is recognized when the name matches **and** the namespace is either
absent or the owning package. Any other qualifier passes through to ordinary
evaluation, where R answers it. `marginplyr::grouping_id()` and
`dplyr::cur_group_id()` are recognized; `stats::grouping_id()` and
`stats::pick()` are not, and fail with R's own "not an exported object" error.

`where()` has two owners, because tidyselect exports it and dplyr re-exports
it, so both qualifiers are accepted. That is a property of the name and is
recorded with the name.

### What the criterion decides

| spelling | resolution |
| --- | --- |
| `grouping_id`, `grouping_bit` | Contextual helper |
| `share_of_parent`, `share_of_total` | Contextual helper |
| `cur_group`, `cur_group_id`, `cur_group_rows`, `cur_data`, `cur_data_all` | Contextual helper — refused |
| `group_indices` with no written argument | Contextual helper — refused |
| `group_indices` with any argument | ordinary lookup |
| `across`, `if_any`, `if_all`, `pick`, `c_across` | Contextual helper; `c_across` joined the family later, as the amendment on it below records |
| `where` | Contextual helper |
| `grouping_set`, `grouping_sets`, `rollup`, `cube`, `grouping_spec` | ordinary lookup; the spelling gates *evaluation only*, in a Nested specification position |
| `n`, and every other name | ordinary lookup |

`n()` is the case that shows the criterion is doing work rather than describing
a habit. dplyr's `n()` has real semantics that marginplyr does not rewrite, so
a caller who binds `n` gets their own function, exactly as under
`dplyr::summarise()`.

Arity decides `group_indices` because dplyr returns `cur_group_id()` for the
argument-less call, while a call given a table answers about that table and
says nothing about a branch (#1968). The registry records the condition with
the name. A `group_indices()` on the right of a data pipe is given the left side
as its argument, so it is ordinary lookup too. A forwarded `...` is a written
argument, so `(function(...) group_indices(...))()` stays
ordinary lookup and returns the branch-local id.

The constructor row is the one entry that is not a Contextual helper and is
still read statically. Its five spellings are the `constructor` fields of
`grouping_kind_rules()` and are written out here only for the reader; the
registry derives them, so a sixth kind adds a sixth spelling without this row
being edited — and `product` is the kind key of `grouping_spec()` rather than a
spelling of its own. A nested argument of a Grouping specification is
ambiguous between a tidyselect selection and a nested specification, so
`grouping_arg_spec()` evaluates a nested call only when its head names a known
constructor; evaluating every nested call would run `starts_with("re")` outside
a selection context. The gate therefore decides *whether the argument is
evaluated at all*, and the caller's own function runs when it is. That is
ordinary lookup with a static admission test in front of it, not a Contextual
helper.

### The recognized spellings live in one registry

`static_spelling_rules()` is the single table naming every recognized
spelling, its owning namespaces, and the family that decides what recognition
does. Every site that reads one of these spellings derives from it, and their
namespace test is implemented once inside it rather than repeated at each site.
Before this decision every reader carried a spelling and a test of its own, and
one of them — `where`, in `contains_selection_predicate()` — had no namespace
test at all;
`investigation/contextual-helper-execution-mechanism.md` tabulates them.

The language-capture primitives are read statically too and stay out of the
registry, for the reason `design/architecture.md` records: their `base`
namespace test answers to the calling environment, since a capture is refused
where the head names a binding the analysis can see, and every family here
refuses to read the calling environment at all. Putting them under one reader
would put two rules under it.

The table records per family whether its spellings are Contextual helpers, and
`contextual_helper_families()` is that subset. The distinction is load-bearing
rather than descriptive: what a Contextual helper promises is that a caller
binding cannot win, and asserting that of a constructor would assert the
opposite of the entry above.

Every entry in the table is a function, so asking about one family builds no
other that another table owns (#2160). That is not an optimization: the share
family derives from `share_kind_rules()`, so an eagerly built table would make a
`grouping_helper_name()` lookup evaluate the contextual-share module for a fact
that is not about shares — the reach `design/architecture.md` separates on
#179's authority, arriving one module further out. `test-contextual-helpers.R`
asserts the laziness rather than trusting it.

The table does not restate what another table already owns. The share family is
derived from `share_kind_rules()` and the constructor family from
`grouping_kind_rules()`, both of which existed and were already the
authoritative description of their helpers; a third helper added to either
appears in this registry without being written down again. ADR 0008 made the
grouping kind rules authoritative for the specification grammar, and this
decision extends that registry's reach to name recognition rather than starting
a competing list.

### Refusing a shadowed `cur_group_id()` is deliberate

dplyr resolves `cur_group_id()` by ordinary lookup, so refusing one that a
caller has shadowed is stricter than dplyr. It stays refused. Honouring the
shadow would mean resolving a call head against the calling environment, which
is the reflective lookup #130 deliberately declined to perform, and which the
rule above forbids by construction.

What changes is the diagnostic, which said only that the verb "does not
support" the helper and left a caller who had bound the name themselves with no
way to tell why their own function did not run. It now says that the spelling is
reserved and is not resolved from the calling environment.

The message keeps `does not support` as its opening phrase. Six assertions
match that phrase by regular expression rather than by condition class, and the
phrase is still true; nothing is gained by making them all say something else.

### Analysis and execution must agree

The criterion has a consequence that is stronger than a naming rule: if a
spelling is recognized statically, the code that runs has to be the code the
analysis read. Otherwise a rule is checked against an expression that does not
execute, which is what #172 found.

**`across()`, `if_any()`, and `if_all()` did not satisfy this.**
`find_summary_context_helpers()` and `rewrite_summary_selections()` recognized
the spelling and checked the grouping-column exclusion rule against it, and a
caller binding of the same name then ran instead:

```r
across <- function(...) "CALLER"
summarize_with_margins(d, k = across(units, sum), .grouping = rollup(region))
#>   region      k
#> 1      E CALLER
```

**The mechanism is in dplyr, and it is not head qualification.**
`dplyr:::summarise_cols()` processes each dot as `expand_pick()` and then
`expand_across()`, and the two have different reach:

- `expand_pick_call()` matches `pick` syntactically and descends through every
  argument of the expression, so a `pick()` anywhere in a dot is expanded
  before evaluation and no binding can capture it. It stops at `~` and
  `function`, which is the one position where plain dplyr does let a caller's
  `pick` run.
- `expand_across()` returns the quosure untouched unless the dot's **top-level**
  expression is a call to `across` **and** the dot is unnamed. A named dot
  (`k = across(...)`), a nested `across()` (`ncol(across(...))`), and every
  `if_any()`/`if_all()` in a summary are left to be evaluated in the data mask,
  where the head resolves by ordinary lexical lookup from the quosure
  environment.

Every summary marginplyr stages is a named dot, so it always took the second
path. The asymmetry with `pick()` was never about the call head — both rewrites
end in `rebuild_static_call()`, which preserves it — but about which of dplyr's
two paths the dot reached. Measured against dplyr 1.2.1 and recorded in
`investigation/contextual-helper-execution-mechanism.md`.

**The fix is to qualify the recognized head.** A recognized `across`, `if_any`,
`if_all`, or `pick` is rebuilt as `dplyr::across` and so on, so the call that
executes names the function the analysis read. Qualification is chosen because
it is the smallest change that closes every position at once: it settles the
runtime lookup in the data mask, and it does not disturb dplyr's own static
expansion, which accepts an absent or `dplyr` qualifier alike. dbplyr's
`partial_eval()` matches these four names without examining the qualifier, so
lazy backends are unaffected by the change.

Marginplyr's own walk descends into a `function` or `~` written as an
*argument*, where dplyr's expansion does not, so qualification also makes those
positions agree — a place where marginplyr previously analysed a helper that
plain dplyr would have let a binding capture.

At the time of this decision, the walk did not descend into a function literal
used as a *call head*: `(function() cur_group_id())()` had no readable name, so
its body was not visited. #622 later closed that traversal gap without changing
which callable names are recognized by static spelling.

The marginplyr-owned helpers need nothing here. `grouping_id()`,
`grouping_bit()`, `share_of_parent()`, and `share_of_total()` are error stubs
whose bodies raise; inside a Margin verb they are rewritten away and the
function object is never called, so there is no execution for an analysis to
disagree with.

### Boundary for callable identity

Identity here is **syntactic**, never environmental. `(grouping_id)(region)` is
the same spelling through transparent parentheses, and treating it as such is a
change to what counts as the same written call. `get("grouping_id")(region)`
and a caller binding both require reading the environment, and stay outside the
rule under the conservative #130 policy.

#178 asks for the parenthesized form to be recognized. This decision fixes its
reading in advance so that it is a change to spelling normalization and not a
first step toward environmental resolution. Parenthesis transparency is not
implemented here; the amendment at the end of this file is where it is.

### Recorded behaviour changes

Three, all of them a name resolving differently. `DESCRIPTION`'s
`Config/marginplyr/cran-status` reads `unpublished`, so no released version
carried any of the old behaviour.

**A shadowed `across`, `if_any`, or `if_all` now runs dplyr's helper.** This is
the change the decision is for, and the one the acceptance criteria name.

**A shadowed `pick` now runs dplyr's `pick()` in a `~` lambda or a `function`
body.** dplyr's `expand_pick_call()` returns early on both, so a caller's
binding used to run there while marginplyr's own walk — which descends into
both — had already analysed the call. It is the same disagreement as the first
change, in the one position where plain dplyr has it too, and qualification
closes it in the same motion.

**A `where()` qualified with a package that does not own it is no longer read
as a selection predicate.** `contains_selection_predicate()` matched the name
with no namespace test at all, so `mypkg::where(...)` inside a contextual
share's `across()` tripped a refusal written for tidyselect's. Bringing it
under the namespace rule is what makes the rule uniform; the cost is that such
a call now reaches ordinary evaluation, which is what the rule says it should
have done all along.

## Test strategy

The regression tests derive their cases from `static_spelling_rules()` rather
than enumerating spellings, so a spelling added to the registry is covered
without editing the tests. Each registered spelling is exercised unqualified,
namespace-qualified, under a foreign qualifier, and against every other
family; each Contextual helper is additionally exercised with a caller binding
of the same name in scope, on a local input and on a lazy one.

A behaviour case needs a call to write, which no rule can derive, so the probe
that supplies one per helper is asserted to cover exactly the registered
Contextual helpers. That assertion is what keeps the derivation honest: a
spelling registered with no probe fails there rather than being silently
uncovered, which is the failure a hand-maintained list produces.

An enumeration of demonstrated spellings was rejected for the reason
`verify-site.R` derives its page list: a list that is maintained by hand
records what someone remembered to add, and the failure it has to catch is a
spelling nobody remembered.

## Considered options

**Resolving a Contextual helper from the calling environment, matching dplyr's
treatment of `cur_group_id()`.** Rejected. It is the reflective lookup #130
declined, it cannot be done at all for the four marginplyr helpers, whose
function objects only raise, and it would make the analysis a Margin verb runs
before execution depend on bindings that analysis cannot see.

**Leaving `across()` as it was and removing the static rules checked against
it.** Rejected: the grouping-column exclusion rule is the rule
`summarize_with_margins()` exists to extend across grouping sets, and it has to
be checked before a query is built (ADR 0005).

**Rewriting the head to a call to the function object rather than to a
qualified name.** Rejected: a call whose head is a function value is not
readable by dbplyr's `partial_eval()` or by dplyr's own expansion, both of
which match a name, so it would trade a caller-binding problem for a backend
problem.

**Refusing a summary that shadows a Contextual helper.** Rejected: the shadow is
often incidental — a caller with their own `pick` used elsewhere in a script —
and refusing the call teaches nothing the Contextual helper rule does not
already say.

**Registering the data-frame constructors (`tibble()`, `data.frame()`)
alongside the helpers**, since they too are read statically. Rejected above:
they really run, so reserving them would change behaviour rather than describe
it.

## Related decisions

- ADR 0007 fixes where a caller's expressions are captured. This decision
  covers how names inside those captured expressions are resolved.
- ADR 0008 makes the grouping kind rules authoritative for the specification
  grammar; the constructor spellings this decision reads are derived from that
  registry.
- ADR 0005 requires locally decidable errors before a backend read, which is
  why the recognized spellings are read statically at all.
- ADR 0015 separates Package conditions from internal invariants; the refusal
  diagnostic reworded here is a Package condition.
- `design/architecture.md` gains the registry as a module and records why it
  builds one family at a time.
- #190 is split out of #172 and is not decided here. Nested specification
  positions refuse a genuine `margin_grouping_spec` returned by a caller's own
  function, with a diagnostic saying the object is the wrong kind for a
  position where it is exactly the right kind. It sits one layer below this
  rule — the gate above decides whether the argument is evaluated, and #190 is
  about what happens to the value once it is.
- #178 is the parenthesized spelling, bounded by "Boundary for callable
  identity" above and implemented in the amendment below.

## Amendment: redundant parentheses are read through, in one place

"Boundary for callable identity" above fixed the reading and left the
transparency unimplemented. #178 implements it. Nothing the decision states
changes: identity is still syntactic, a caller binding still cannot win, and a
head that must be evaluated to know what it calls is still unresolved.

**Both positions a caller can write a pair in.** `(grouping_id)(region)` is the
pair around the head, which the decision above names. `(grouping_id(region))`
is the pair around the whole call, which it does not, and the two are one
question for recognition. Both are read through, however many pairs deep.
The execution boundary of an ordinary `across()` is governed by the
*preserve parenthesized across evaluation* amendment below.

**One place, not one place per family.** The reading lives in the shared
readers of `R/utils.R` — the name, the namespace, the head, and the arguments —
so every analysis that reads an expression inherits it: the registry's four
recognition sites, the constructor gate, the data-frame summary shape
recognition, the share dependency walk, and the two rewrites. That is what the
ticket asks for over a fix at the sites that had been demonstrated, and it is
the same argument the registry itself rests on. Name and operands are read
through the same unwrapping, so no node is named as its content and
subscripted as its wrapper — the split the quosure reading in that file already
warns about, reached by a different route.

`static_callee_name()` is brought under it rather than left beside it. That
reader carried a pair-of-parentheses rule of its own from #130, written with a
different arity test, so a `(` call built by hand with two arguments was a
droppable pair to one reader and a call to `(` to every other. One rule now
answers both.

**Where the head unwrapping stops.** Only down to a name. `("sum")(1)` is not a
call to `sum` — R raises "attempt to apply non-function" for it, while a bare
`"sum"(1)` is parsed as the symbol — and `(function(x) x)(1)` names nothing
either way. Unwrapping to either would make this package recognize, and
rewrite, a call R refuses or cannot name.

**The one place the two rules pull apart.** A capture is refused where the head
names a binding the analysis can see, which is the one static reading here that
answers to the calling environment. A parenthesized head is evaluated as a
*value*, so R's function lookup never runs and any binding wins outright:
`(quote)(share)` therefore claims no capture at all and the walk reports the
read it would otherwise hide, while `(pick)(units)` is dplyr's `pick()`
whatever the caller has bound. Reading the same pair of parentheses as a
spelling in one place and as an unresolvable head in the other is the
asymmetry the registry's exclusion of the capture primitives already records.

**Every writing this makes recognized was previously an error**, so no result
changes into a different result: a helper stub reporting it can only be used
inside the verb, `object 'pick' not found` from the data mask, a tidyselect
refusal of a specification object, or a share refused for not being the
complete right-hand side. `DESCRIPTION`'s `Config/marginplyr/cran-status` reads
`unpublished`.

Two consequences reach expressions this does *not* make recognized, and both
are recorded rather than avoided.

*Rewrites may normalize parentheses outside the ordinary `across()` boundary
below.* A summary written `sum((a + b))` is staged as `sum(a + b)` and a
diagnostic dplyr raises about that argument echoes it without the pair.

*A name written as a parenthesized literal is now resolved rather than
over-reported.* `get(("share"))` reads the share it names; before, the string
was unreadable through the pair, and the share dependency walk answered an
unresolvable lookup by reporting a read of every alias in scope. Both refuse a
summary that reads an earlier share, so the change is which summaries are
refused *besides* that one, in the direction of the read the caller actually
wrote.

**Test strategy.** The writings are derived, as the spellings are. Each
registered spelling is exercised bare and under every owner, and each of those
with a pair around the head, two pairs around the head, and a pair around the
whole call — locally and on a lazy input, with and without a caller binding of
the same name. Two pairs are what says the reading is not one pair deep. The
foreign-qualifier writings are asserted to *differ*, which is what stops the
agreement being two calls that both fail the same way, and the unresolvable
heads are asserted unrecognized so that the boundary is a case rather than a
sentence.

## Amendment: an injected name is read for the name it carries

The decision above fixes how a Contextual helper's *spelling* is resolved and
says nothing about the arguments it reads. #169 is that question, asked of the
four helpers marginplyr owns, each of which takes a bare name —
`grouping_bit()` and `grouping_id()` a grouping column, `share_of_parent()` and
`share_of_total()` a preceding ordinary summary. All four asked whether the
argument was a symbol — the grouping helpers through `is_name_part()`, which
#181 had already given them, and the share helpers through
`rlang::is_symbol()` — and a quosure carrying a bare symbol is not one, so each
refused the standard tidy-eval wrapper:

```r
level_by <- function(data, col) {
  q <- rlang::enquo(col)
  summarize_with_margins(
    data,
    level = grouping_id(!!q),
    .grouping = rollup(region)
  )
}
level_by(d, region)
#> Error: `grouping_id()` only accepts bare grouping columns.
```

The caller did write a bare grouping column, one call further out. That is the
property #163 and #165 were each filed over: a diagnostic describing the
caller's input incorrectly. There was a workaround — `!!rlang::ensym(col)`
injects a symbol and has always worked — which is why the severity was low, and
nothing in the message said so.

**The rule.** An argument read as a bare name is read through an injected
quosure, however many deep, and only what it carries decides the answer. A
quosure carrying a bare name *is* one. A quosure carrying anything else —
`.data$region`, a string, a call, the empty argument — is refused exactly where
that expression is refused when it is written out, and by the same diagnostic.

It is one rule for all four helpers, and it mirrors the un-injected spelling
rather than adding a second grammar for the injected one. Accepting a string
under injection was the alternative, and was rejected for that reason: it would
make `share_of_total("t")` a refusal and `share_of_total(!!rlang::quo("t"))` an
acceptance, which is a difference no caller can be told the reason for.

**The environment is discarded, and that follows from the decision above rather
than sitting beside it.** A Contextual helper's argument is resolved against
the Grouping plan, or among the preceding summaries, *by spelling* — never
looked up in an environment — so there is no lookup for a quosure's environment
to answer. Consulting it is not declined here; it is not possible, and the
statement is what stops that reading like an omission.

That is the opposite of the answer #165 reached one layer out, where a walk
keeps a quosure's environment because a selection inside it really is evaluated
there, and the two are one rule seen from two sides: **the environment is
honoured wherever evaluation happens, and these arguments are never
evaluated.** A caller who injects a quosure built where `region` is bound to
something else gets the column `region`, exactly as writing `grouping_id(region)`
does. The Grouping specification constructors are the case that shows the rule
is about the criterion and not about ownership: they are marginplyr's too, and
they are not Contextual helpers, so their nested arguments *are* evaluated and
the caller's environment decides.

**The diagnostic changes for every form that stays refused.** The headline is
unchanged, because it is still the right thing to say about what the helper
accepts, and a clause is added naming the injection and what it carries:

```
`grouping_id()` only accepts bare grouping columns. The injected quosure
carries `.data$region`, which is not a bare name.
```

What the clause is for is not correcting the headline, which is accurate here —
what it refuses really is not a bare name, the case where it is one having been
accepted above. It is that the expression the headline is about is not on the
page the caller is reading: the source says `grouping_id(!!q)`, and nothing in
`only accepts bare grouping columns` says what `q` turned out to hold. The
written spellings need no clause because there the refused expression is
written out. The reader who *did* write a bare name is answered by the rule
rather than by any message, since their call now works.

The clause is absent from a refusal that has nothing to do with an injection,
which is what stops it describing a mistake in the other direction. It writes
the carried expression with `deparse1()` rather than with `rlang::as_label()`,
the house spelling elsewhere: `as_label()` reads `.data$region` as `region`, so
a message saying the part is not a bare name would quote it as one.

**Where the reading lives.** `unwrap_injected_quosure()`,
`unwrap_injected_args()`, `injected_quosure_clause()`, and `call_part_label()`
sit in `R/utils.R` beside `is_name_part()` and `static_call_args()`, which is
where the shared readers of a call's parts already are, so the four helpers ask
one question rather than four. The unwrapping is a recursion and not a `while`
loop, because the loop form assigns the carried expression to a name and a
quosure carrying the empty argument then raises base R's untyped
`missingArgError` — the #168 hazard `static_call_args()` already documents,
reached by a different route.

`unwrap_injected_args()` is a named reader over a whole argument list rather
than an `lapply()` spelled out at each call site, and that is what keeps the
same hazard's gate derived: the scans in `test-utils.R` recognize a list of call
parts by the reader that produced it, so adding a reader to that list is how
this package says a list of parts came from somewhere new. Why a mapping cannot
be recognized in a reader's place is recorded beside that scan.

`injected_quosure_clause()` reads the arguments as written rather than what the
unwrapping carried out of them, because whether a part arrived injected is
precisely the fact the unwrapping discards and precisely the fact the clause
reports.

**The clause is composed by the message, not by the argument.** A caller can
make two mistakes at once, and which diagnostic wins is each helper's own
decision rather than the clause's. The share helpers' headline covers the arity
and the name-ness together — "exactly one bare name" — so a two-argument call
carrying an injected non-name takes the clause. `grouping_bit()` counts columns
in a message of its own, reached before the non-column one deliberately (#181),
because a caller who passed two of anything needs the count rather than a
remark about one of them; that message does not compose the clause. What #169
requires to be one answer across the four helpers is *which injected forms are
accepted*, and that is one answer.

**Recorded behaviour change.** Three, each a refusal becoming an acceptance or
a better-worded refusal; no result changes into a different result.
`DESCRIPTION`'s `Config/marginplyr/cran-status` reads `unpublished`, so no
released version carried the old behaviour.

Two are the rule and the diagnostic above: an injected quosure carrying a bare
name is now accepted where all four helpers refused it, and one carrying
anything else is refused with a clause naming the injection.

The third is not about injection, and it is recorded here because it is a
change to an un-injected spelling, which #169 fenced off as out of scope.
Asking the name question once meant asking it with `is_name_part()` in the
share helpers too, where it had been `rlang::is_symbol()`. That is not
behaviour-neutral: the empty argument is a symbol whose name is `""`, and
`share_of_total(x = )` is *one* argument and empty, so it was admitted and
refused one layer on as

```
Total share `k` refers to unknown preceding ordinary summary ``.
```

which names a summary nobody wrote — #181's defect, in the family that ticket
did not reach. It is now the share helpers' own "exactly one bare name"
refusal. Restoring `rlang::is_symbol()` on that branch was the alternative and
was rejected: it would reinstate a diagnostic describing input the caller did
not write, which is the property this whole amendment exists to remove, and it
would leave the four helpers asking two different questions to preserve it.

**Test strategy.** The four helpers are derived from `static_spelling_rules()`
as the registered spellings marginplyr owns *and* declares Contextual, so a
fifth owned Contextual helper fails the coverage assertion rather than
inheriting an answer nobody decided. Both halves of that criterion do work:
none of the dplyr-owned families reads a bare name — a selection, a predicate
function, and nothing at all, across the three — and the constructors are owned
but not Contextual. Each helper's probe is a function from the argument to the whole
call, since the argument is the only thing that varies, and the refused shapes
are derived from the bare name that helper takes rather than written out. The
acceptance case injects a quosure built on the *empty* environment, so it
asserts the environment answer in the same expectation as the acceptance one,
and the refusal case asserts message equality with the written spelling plus
the clause, which is what stops the injected form reporting a different fault.
A caller's two mistakes at once are a case of their own, since which message
wins is a per-helper decision that no equality above would notice changing, and
so is the named empty argument, which is the only writing that reaches the
un-injected change recorded above.

## Amendment: the read-through reaches a reading, not an expression

"Redundant parentheses are read through, in one place" above put the reading in
`R/utils.R`'s shared readers and said that every analysis inherits it, naming
the constructor gate among them. That is true of what those readers answer — a
name, a namespace, a head, a set of arguments — and it is not true of a site
that puts a shape test to the caller's own expression instead of asking one of
them. Such a site inherits nothing, and there is no reading for it to inherit:
`is.symbol()` is R's, and `(s)` is a call to `(`.

Three sites in `R/grouping-plan.R` were of that kind, and #259 brings them
under the rule. `grouping_arg_spec()` recognized a nested constructor call
through a pair of parentheses, because it reads that call's name through
`static_spelling_name()`, while asking `is.symbol()` about a name and
`is.language()` about an injected object — so `(rollup(region))` was the
specification it is and `(s)` was a column selection. An injected object was
reached by the second pair rather than the first, `rlang::enquos()` dropping
one pair around `!!` as it captures: `((!!s))` was a selection where `(!!s)`
was already the specification.
`check_ambiguous_nested_name()` asked `is_name_part()`, so ADR 0026's refusal
of a name two readings claim was withheld from `(s)`, which selected a
colliding column silently — the reading that ADR exists to remove, reached by a
pair of parentheses. And `resolve_grouping_selection()` compared
`rlang::as_label()` of the caller's expression against the subscript tidyselect
refused; tidyselect descends into a `(` call before refusing anything, so the
two labels could not match and #190's diagnostic was withheld from
`(f(region))`.

**What the amendment above establishes still stands**, and the correction is to
its reach rather than to its argument. Identity is still syntactic, a caller
binding still cannot win, and the reading still lives in one place: these three
sites now *ask* for it, through `nested_arg_expr()`, which is
`unparenthesized_value()` put to a quosure; the gate additionally restarts on
the argument the pair wraps, because what follows its shape test is an
evaluation of that argument. Nothing is re-implemented, which is what "one
place, not one place per family" means for a caller.

**The refusal names the argument the pair wraps, and that is decided here
rather than by ADR 0024.** `resolve_grouping_selection()` writes one label, and
it is both the key compared against tidyselect's subscript and the subject
`abort_nested_grouping_spec()` names, so `grouping_sets((f(region)))` is
refused in the words `grouping_sets(f(region))` is refused in. Splitting the
two would let the refusal name `(f(region))`, which is closer to what ADR 0024
asks of a Package condition's subject. It is not taken, for the reason the
first amendment already accepts of a rewritten expression — "a diagnostic dplyr
raises about that argument echoes it without the pair" — and because a caller
who wrote one spelling and read the other's diagnostic would be reading a
difference this whole amendment exists to say does not exist. What ADR 0024
protects is a spelling a reader searches their source for, and a redundant pair
is one they find their argument inside of; what it was written for is a value
whose bytes cli would otherwise collapse, which no parenthesis rule touches.

**What a read-through argument gains is the reading of the argument it wraps,
evaluation count included.** Measured against the pre-#259 package through
`inspect_grouping()`, with the binding an active binding and the caller's
function counting its own calls: no *bare* argument's count moves, and a
parenthesized name gains what the bare name costs. `grouping_sets((s))` reads
`s` once before and three times after, which is what `grouping_sets(s)` read
before and reads still — whether the binding is a specification the gate then
recognizes or something else it then declines, since the gate has to read one
to tell them apart.

That is a cost, and it is the decision rather than an oversight: a spelling
read as another spelling costs what that spelling costs, and a parenthesis
rule that stopped short of the evaluation would be the two readings this
amendment exists to remove, moved one step down. A pair around a *call* is free
by comparison, the gate having recognized `(f(x))` all along.

#259's sixth acceptance criterion asks for an unchanged count "for every
argument whose reading does not change", and blesses the recognized `(s)` that
gains one. The shape between the two is a parenthesized name bound to
something that is *not* a specification: the plan is what it was, and the gate
now reads the binding to establish that. It is the same read on the same line,
so it is accepted with the criterion's second sentence rather than against its
first.

Pinning each form's number is #260's, so what #259 asserts is the equality of
the two spellings' counts: neither can drift from the other without the
assertion failing, and nothing pins the same number twice.

**Where a pair is not around the argument, nothing changes.** `c((s), region)`
is a selection containing a specification, which tidyselect refuses and reports
for itself; the label the position compares is the whole argument's, which is
not the sub-selection tidyselect refused. That separation is the reason the
comparison exists, and reading through does not touch it.

## Amendment: traverse evaluated call heads

#622 applies the Contextual helper rule inside a computed function position.
The call's head is evaluated before its arguments, and a call in that head can
contain statically visible `pick()`, `grouping_bit()`, or `cur_group_id()` calls.
The shared expression readers now visit that head for both searches and
rewrites. They retain the same capture boundary as ordinary arguments: a
helper under `quote()` is language data unless the expression is visibly handed
to `eval()`. A function literal's default expressions are part of the evaluated
subtree when its function reads them, so the readers descend into its formal
pairlist as well as its body.

This changes the reach of static analysis, not callable identity. A helper
spelled inside an evaluated head is recognized; a head whose resulting
function is chosen dynamically still names no Contextual helper by itself.

## Amendment: independent data-mask ownership

#781 bounds Contextual helper recognition to the operation that owns the
expression. A nested Margin operation or dplyr or tidyr data-mask verb owns its
arguments; the enclosing Margin summary neither searches them for its helpers
nor rewrites them with its Grouping plan or selection proxy, except the selections
of an operation left to dtplyr, below. The nested call's input expression still
belongs to the enclosing scope and is traversed.

The registry records these ordinary operation spellings, their namespaces,
and their input formal. It covers every exported dplyr verb that evaluates
caller-written arguments against its own input, as a data mask or a tidyselect
selection, at the dplyr version `DESCRIPTION` requires, superseded verbs
included (#1819).

It covers a tidyr verb that hands a caller-written data-masking argument to a
dplyr data-mask verb whatever its input: `uncount()`, `unnest()` and
`unnest_legacy()` (#1819, #1965). A selection helper there reads the nested
frame, so leaving such a verb unregistered returns a wrong value, and
registration, which makes a verb own its arguments for every input, matches
what it does. tidyr's other verbs are not
registered (#1844): a spelling is recognized with its namespace absent, so
`extract`, `fill`, `expand` or `nest` written bare would claim another
package's call and take its arguments out of the dependency walk. This ground
governs only a verb that does not do so whatever its input. A nested
tidyr verb whose column shares an earlier summary's name is refused as a
dependency instead, which renaming answers; for `expand()` and `complete()`
the refusal also covers `across()`, `if_any()`, `if_all()` and `c_across()` in
an argument of theirs other than the input. Those two are left unregistered on a ground of
their own too: `dplyr::reframe()` evaluates their dots on a grouped input, and
rlang's `eval_tidy()` under the enclosing mask otherwise, so the owner depends
on the input's class, which a spelling cannot see. Those helpers are refused
there instead (#1967, #1987). That refusal is not a
registration: it owns no argument, so the dependency walk the clash ground
protects is unchanged. A verb taking a function, such as
`group_modify()` or `with_groups()`, is not registered: which mask owns that
function's body depends on its value (#1652). The arguments `with_groups()`
and `group_modify()` pass on to that function are forced wherever the function
forces them, so `across()`, `if_any()`, `if_all()` and `c_across()` written
there are refused instead (#1984); `group_map()` and `group_walk()` force
theirs in the enclosing summary and keep ordinary traversal. A registered bare
name, written with an argument beyond its input, also claims a same-named SQL
function on a lazy input (`filter`, `unnest`; #1965). Recognition follows the
same namespace and redundant parenthesis rules as other registered spellings;
it does not resolve a caller binding or qualify the operation's head. An
unrecognized or computed operation head retains ordinary recursive traversal. Function literals, their defaults,
and visibly evaluated language retain the traversal established above.

For a `%>%` pipe, magrittr's eager `%!>%`, its tee `%T>%` or its assignment
pipe `%<>%` with a recognized operation on its right, the left expression is
the input and the right expression belongs to that operation (#1827, #1826,
#1966). The exception is a right-hand call that writes `.` as one of its own
direct arguments, as in `.preserve = .`: magrittr then inserts nothing, so the
call is read as it would be written bare, and the argument R matches to the
operation's input formal is the input (#1989). A `.` nested deeper, as in
`identical(., x)`, does not count, and a parenthesized right-hand side is
applied rather than inserted into, so neither is the exception. `%$%` exposes
its left side as an environment rather than supplying an input, so it is not
one. Native pipes already carry the
input argument in R's parsed call.

The shared searches, rewrites, and share dependency walk use one
argument-ownership reader. Inner column and summary names belong to their
operation, including names identical to an outer share. The outer dependency
check still covers the nested input expression.

dplyr expands `pick()` in call arguments and skips computed call heads. The
selection rewrite shields the nested operation in such a head. Arrow evaluates its own expressions and
receives the nested call directly, so its translation and refusal follow ADR 0025.

dtplyr translates the group's data, a `pick()` or a `.`, only where it can see
it, and the shield hides it in a head. So on a dtplyr input a nested operation
whose input reads either is not shielded, and dtplyr translates it whole, its
own arguments included (#1974, #2157). dtplyr resolves a selection in those
against the enclosing step, so they are rewritten as the enclosing summary's
selections are; left as written, `everything()` also took the grouping keys and
the package's private columns. A read in a computed head does not count, nor a
`pick()` in a function body.

dtplyr leaves some positions as the caller wrote them: a computed head, the
operands of `$` and `[[` but those of `.data` and `.env`, the arguments of
`n_distinct()`, `glue()`, `str_glue()`, `pick()` and an injected function object
it has no name for, the `.cols` and `.names` of `across()`, `if_any()` and
`if_all()`, a `function` literal that is their `.fns` or an entry of a `list()`
given as one, and the defaults of a function literal. A `.` there is not the
group's data. One in an entry of such a `list()` in the input of a nested
operation still leaves that operation to dtplyr, since an `across()` fails under
the shield. In an argument owned by a translated operation, what stands in one
of these positions, or in any other `.fns` or entry that is no `~` lambda or
`list()` without parentheses, is left as written too, since dplyr resolves a
selection in it against the operation it stands in, except the selection that a
translated `across()`, `if_any()`, `if_all()` or `pick()` itself makes, which is
rewritten. In such an argument, a helper that is the whole body of a `~` lambda
given as a `.fns`, or whose head dtplyr does not read, as `(if_any)(v)`, is not
translated: its own selection is left as written, and its arguments are
translated. An operation whose input reads `.` or `pick()` and that the summary
itself puts in one of these positions is not shielded either, and the selections
in its own arguments stay as written.

A `.` that the summary binds is not the group's data: that of a function with a
formal `.`, of a one-sided `~`, and of the right side of a magrittr pipe, `%$%`
included. Neither is that of a model formula such as `v ~ .`; an arm of
`case_when()` or of a function that takes arms as it does is no such formula, in
parentheses either, except that dtplyr's own translation of `case_when()` and
`case_match()` fails for one in parentheses. A pipe that starts at a bare `.` is
a function, so it binds every `.` in it (#1989). For a nested verb directly
after `%!>%` or `%T>%`, neither that pipe nor one on its left counts as binding
the `.` it starts at; every other nested verb in the chain is decided by the
pipe before it. `hide_bound_dot()` counts the same way on the left of either
operator, in an argument `across()` forwards beside a grouping column (#2221).
An input that assigns `.`, or a part of it other than by `$` or `[[`, is not
read as the group's data either: dtplyr writes `.SD` for that `.` but not for
one in a position it leaves as written. That holds in a function or `local()`
too. The spellings read as assignments are `<-`, `<<-`, `=`, `for`, `%<>%`, `assign()` and
`delayedAssign()`; a `.` given a value any other way, such
as by `list2env()`, is read as the group's data. Where a pipe's left side reads
the group's data and its right side writes `.` itself, as in
`pick(v) %>% filter(., v > 1)`, the operation on the right keeps its own shield.
So does every other nested operation on dtplyr that is not in an argument owned
by a translated one, including one whose own arguments read the group's data.

data.table evaluates the call dtplyr builds where `lazy_dt()` was called, so a
shielded operation on a dtplyr input is given the caller's variables (#2196):
every symbol in its arguments that the summary's environment binds, or that of
the injected quosure it stands in. Not among them are what a quosure injected
into the operation holds, which carries its own environment; `T`, `F`, `.`,
`...` and data.table's `.SD`, `.BY`, `.N`, `.I`, `.GRP` and `.NGRP`; and, except
in the arguments of an `across()`, `if_any()` or `if_all()` whose head dtplyr
reads and that stands in none of these places itself, a call's head, an operand
of `$` or `[[` other than the index of `.data[[nm]]`, an argument of
`n_distinct()`, `glue()`, `str_glue()` or an injected function object dtplyr has
no name for, and a default of a function literal. In the arguments of such a
helper every other name is given, although dtplyr leaves some as written: it
evaluates a computed `.fns`, `.cols` or `.names` where the summary is written,
and the variables are given to the whole operation, so a name left out would
apply the step's `times()` to the caller's `k`, or the step's `k` to the
caller's data; the variable given is the nearest of its name, and a call skips
one that holds no function. An operation that the summary itself puts in a
position dtplyr leaves as written is given none, and neither is one whose
environment is the global one or magrittr's frame directly above it, nor one
that holds a `<<-` on a variable whose nearest binding, in its environment or a
parent, is not locked, also where a quosure or an operation in it holds that.

The variables are read when the Margin verb is called, as dtplyr reads them. One
whose read fails, such as a missing argument, is read again by the operation
that needs it. While the operation runs they stand between the frame data.table
evaluates the summary in and the environment `lazy_dt()` was called in. So in
`filter(lookup, aa > k)` a column `k` of `lookup` comes first, then a function
literal's formal or assignment, the step's columns and data.table's names, then
the caller's variable, and last that of the step's environment. In a summary
that reads `.SD`, a grouping key that the set holds is, among the step's columns,
the group's one value there (ADR 0044, #2219).

Writing the values into the shielded call, as dtplyr does, was rejected: it puts
a caller's `aa` over the column `aa` of `filter(lookup, aa > 2)`, and the nested
data's columns are not known before the operation runs. Evaluating the operation
in a copy of data.table's frame was rejected because it loses an assignment in
the operation's input. For `mutate(.SD, z = { n <<- n + 1; n * 100 + k })`,
leaving out only the `n` was rejected because it adds the caller's `k` to an `n`
of the step's environment, and binding `n` to the caller's own because it reads
that `n` when the result is collected and `k` when the Margin verb is called.

## Amendment: preserve parenthesized across evaluation

#869 separates static recognition from dplyr's syntactic expansion. The F2
probe in `investigation/2026-10-26-summary-grouping-share-bug-hunt/README.md`
records a function factory capturing `n()`: a parenthesized `across()` returns
`2, 32`, while an unparenthesized one returns `1, 30`. The identity-function
premise of the earlier parentheses amendment does not establish evaluation
equivalence in a consumer that chooses its path from the syntax tree.

An ordinary `across()` retains an evaluation boundary when its head or whole
call is parenthesized, however many pairs deep. Rebuilding it retains one
outer pair around the qualified call, so dplyr evaluates it per group instead
of promoting it into top-level expansion. Static spelling still determines
helper admission, owning-package qualification, and grouping-column exclusion.
Unparenthesized and `identity()`-wrapped calls keep their existing paths.
Contextual shares retain their own planning rules.

This boundary belongs in `rebuild_static_call()`, which both summary rewrites
use. The naming-only copy made by `nameable_call()` does not go through that
execution reconstruction: recognition reads through parentheses, while the
expression sent to dplyr retains the boundary. The original number and position
of parentheses need not survive, only the evaluation path they select.

Continuing to erase the boundary is rejected because it changes ordinary
summary values. Resolving the head from the caller's environment is rejected
by the existing Contextual helper rule; preserving the boundary does not
require giving up qualification. Applying a wrapper to every `across()` is
also rejected because it would change the unparenthesized control's evaluation.

## Amendment: isolate generated namespace operations

#1311 isolates generated selection captures and nested-mask thunks from caller
namespace-operator bindings: those calls carry the selected function value.
Local Contextual selections rewritten for runtime evaluation bind the base
namespace operator in their generated head; calls left for dplyr's syntactic
expansion retain the recognized qualified spelling. The expression
walker carries that distinction into function bodies, defaults and computed
heads, where dplyr does not expand `pick()`.

This narrows the rejected function-value alternative above to generated
operations that need no backend name recognition. Lazy Contextual selection
heads keep their qualified form. Caller-authored namespace expressions remain
ordinary code in their captured environment, including expressions in a
selection or a nested data mask.

## Amendment: an unexpanded across() head is bound by position

#1576 binds the head of an unnamed top-level local `across()` that passes
`...` extras, where ADR 0022's amendment *an unexpanded across() binds its
head too* requires it, to a binding of its position holding dplyr's
`across()`. *Isolate generated namespace operations* keeps the qualified
spelling for a call left to dplyr's syntactic expansion, but this is a call
dplyr does not expand, as `hoist_local_across_arguments()` states. The
rejected function-value alternative fails a consumer that matches the head by
name; dplyr's expansion is the only such consumer of a local call, it does not
read this one, and the binding still runs the function the analysis read. A
call dplyr expands keeps its qualified head.

## Amendment: a rebuilt call keeps the caller's pair

#1582 shows that the consequence *Rewrites may normalize parentheses outside
the ordinary `across()` boundary* recorded under *Redundant parentheses are
read through, in one place* was not confined to a diagnostic echo. dbplyr
renders an infix operator as text and groups its operands only where a `(`
node stands, so a summary on a lazy SQL input written `a - (b - c)` ran as
`a - b - c`, and `p & (q | r)` as `p & q | r`, with no diagnostic. R
computes the same value from the rebuilt tree's operands, which is why no
local, dtplyr or Arrow result showed it. A function that reads its argument's
text, such as `deparse(substitute())` or a constructor naming a column
automatically, can tell the difference, and the rule below accepts that: it
sees the staged expression, with one pair around a rebuilt call where several
stood, and none around a rebuilt `list()` or `c()`.

A call rebuilt after its head and arguments were read through a pair around
the whole call keeps one pair around the rebuilt call, on every backend.
Recognition is unchanged: it still reads through every pair, however many deep,
and the original number of pairs still need not survive. The boundary the
*preserve parenthesized across evaluation* amendment draws around an
`across()` whose whole call is parenthesized is this same pair; the one around
a parenthesized head is kept beside it.

A pair around a qualified name, a function literal, or a `list()` or `c()`
collection stays dropped: such a value has no operands to group, and dbplyr
ignores `.names` for an `across()` whose `.fns` is parenthesized, while dtplyr
and Arrow refuse a parenthesized `.fns` collection, so keeping that pair would
change the output names a lazy `across()` gives or refuse it (#1602). The pair
around a `list()` or `c()` is dropped wherever one is rebuilt; neither is an
infix operator, so no operand grouping depends on it.

That rule does not decide two positions by head alone. On a pipe's right
(#1826) a pair around a
function literal or a qualified name is not grouping: it is what tells
magrittr to apply the value rather than insert `.` into it as a call, so
dropping it fails an expression native dplyr evaluates. A rebuilt pipe whose
written right-hand side was parenthesized keeps one pair there whatever its
head. In a call's head (#1970) dbplyr evaluates a call whose head is a
compound expression in R and translates one whose head is a bare `pkg::fn` to
SQL, so dropping the pair around `(base::as.integer)(2.7)` changes the value a
lazy SQL summary returns, or refuses a call native dplyr returns. A head the
caller wrote parenthesized that the rebuild returns as a bare `::` or `:::`
call keeps one pair. That includes a recognized selection helper, whose head
the rebuild qualifies (#2024). No `across()` `.fns` stands in either
position, so #1602's output names are unaffected.

Restoring the pair only for a lazy SQL input is rejected: the rebuild does not
know the backend, and the pair is the caller's own spelling, which every
consumer already receives from the same expression in a native summary.
Parenthesizing every infix operand dbplyr renders is rejected because it
changes text that native dbplyr renders for the same expression.

## Amendment: `c_across` is a selection helper, qualified on every input

The decision above names four selection helpers: `across`, `if_any`, `if_all`
and `pick`. #1599 added a fifth, `c_across`, after this decision was written,
and the resolution table lists it with them. The *Analysis and execution must
agree* argument and *Recorded behaviour changes* above record what was decided
on their date and are not rewritten; each statement in them about "these four
names" holds for those four.

**What #1599 decided.** `c_across` is registered in the `selection` family and
owned by `dplyr`, so a recognized head is rebuilt as `dplyr::c_across` on a
local and on a lazy input alike. A caller binding `c_across` therefore cannot
capture it anywhere a Margin verb reads it. That is the same qualification the
decision applies to the other four.

**Where `c_across` differs from the four.** dbplyr's `partial_eval()` matches
`across`, `if_any`, `if_all` and `pick`, and does not match `c_across`. The
decision's claim that qualification leaves a dbplyr input unaffected is
therefore true of those four and not of `c_across`: dbplyr passes an
unqualified `c_across(x)` through to SQL as a function of that name, while a
qualified `dplyr::c_across(x)` is refused at render with `No known SQL
translation`. On a dbplyr input, #1599's qualification replaces the
pass-through with that refusal, so a lazy `c_across` follows native qualified
`dplyr::c_across` and not native unqualified `c_across`. The statement is about
dbplyr's SQL translation only.
