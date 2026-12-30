# Decided shapes

What earlier hunts decided, for a finder to start elsewhere and a refuter to
cite. A shape listed here is not a finding; its neighbour is fair game. Each
hunt appends its own section when it records its note
(`design/agents/bug-hunt.md`, step 9), newest last. The issue or ADR named on
a line is the authority for it; this file is the index.

## Through the hunt of 2026-11-26

- #1653 (`wontfix`): an External condition raised by an expression marginplyr
  generated keeps its internal `dplyr::summarize()`/`dplyr::mutate()` context;
  ADR 0021 scopes the restatement to the caller's own expressions.
- #1747: under `setTimeLimit()`, dplyr's "missing value where TRUE/FALSE
  needed" is dplyr's own defect (tidyverse/dplyr#7872).
- **#1782's exclusion**: a call under a time limit that ends with an error,
  returns nothing and records nothing is not counted, whatever the error's
  wording or class (the database guide says "Handle any error from the call
  rather than matching the message"). A time limit counts only when the call
  *returns a value*, *stores something that later calls read* (a memo, a
  cache, a recorded verdict, `last_sent_queries()`), or *leaves state behind*
  (an open savepoint, a temporary table, a changed option).
- #198: telling a transient driver error from a permanent one on the share
  dialect question is out of scope.
- #891: a severity-free condition signalled during the SQL audit's diagnostic
  render stays local (the record keeps `sql` `NA`, no condition row); pinned
  by `test-sent-query-general-conditions.R`.
- PR #1748's review: under `.duplicates = "keep"`/`"error"`, a product of
  specifications whose prefix already passes the grouping-set limit still
  sends DuckDB's metadata statements for a later `where()` factor, and an
  invalid `marginplyr.max_grouping_sets` is refused after them. Decided.
- #1787 (`wontfix`): the limit refusal's count is inexact past 2^53.
- #1621, #1625 (`wontfix`, above). #1671 (`wontfix`): closures a base
  functional's callback creates. #1672–#1675 folded into #1676's single rule:
  removing a captured earlier alias counts as reading it. #1680: each closure
  tracking mechanism must decide an observable outcome. #1652: a function held
  as a value (`f <- get; f("sh")`) is beyond the static walk, documented.
- Limits the repairs of PR #1799 accepted (same shape is not a finding):
  1. #1782/#1796: the share dialect probe and the audit render run under
     `suspendInterrupts()`, so a time limit or Ctrl-C cannot cut a probe
     short; the true verdict may still be cached when the limit lands after
     it; DuckDB may end with the "could not be asked" refusal.
  2. #1785: on a DuckDB input a malformed `grouping_bit()`/`grouping_id()`
     call is refused before any statement even when a `.by`/`.grouping` error
     exists that only typed metadata would decide; every other input keeps the
     previous order.
  3. #1779: the backtick-identifier rule applies only with duckdb >= 2.0.0
     (1.5 tokenises backticks as operators).
  4. #1780: a statement with no table reference (`SELECT 1 + 1`) is not
     judged; views stored with a named call (`COUNT(*)`) keep the view
     condition. ADR 0020's amendment: a name DuckDB adds later is admitted
     until it is listed in `duckdb_implicit_functions`; the name match is
     position-blind (#1781), so `histogram(v)` is refused.
  5. #1768: the zero-row type anchor sits inside a derived table.
  6. #1777: an expansion without `.id` still fails under `cte = TRUE`, exactly
     as `sql_options(cte = TRUE)` does (dbplyr CTE rendering).
  7. #1790: the time-limit criterion is structural (no handler around the
     read).
- Reported earlier and not counted: a hive-partition column typed from a
  directory name; `sniff_csv()`; a 2,048-set plan written with 1,600 repeated
  union branches taking 2.4 GB under `.duplicates = "drop"` (ADR 0046 states
  the cost model); the dtplyr proxy's time limit turning into the "Can't
  safely determine column metadata" refusal (falls under #1782's exclusion).

Filed earlier and closed (fixed unless marked): #1618–#1624, #1640–#1654,
#1663–#1668, #1676, #1677, #1679, #1680, #1682–#1684, #1687, #1688,
#1699–#1703, #1728, #1745, #1749, and from the 2026-11-26 hunt #1768–#1797
(all repaired by PR #1799 except #1787). Read the three earlier notes before you start, so that you start
elsewhere: `investigation/second-eight-lane-workflow-hunt-2026-11-26.md`
(all of it), `investigation/eight-lane-workflow-hunt-2026-11-13.md` and the
*Revisions* of `investigation/margin-verbs-record-fourth-pass-hunt-2026-11-12.md`.

## The hunt of 2026-11-27

Filed and repaired by PR #1838 unless marked:

- #1802 the computed-expression refusal for `.by` and constructor arguments
  replaces a caller function's own error (decided: refuse only for a failed
  lookup of a named column or a call head the caller did not define).
- #1803 the selection deprecation handler forces a lazy binding tidyselect
  never evaluates (`selection_names_grouping_spec()`).
- #1804 a share `across()` selection with `all_of(c("ok", "missing"))` names
  the first element as the unavailable summary; a helper's own subscript error
  loses its condition.
- #1805 SQLite `compute()`'s destination-name probe takes a time limit.
- #1806 a refused inner Margin verb is blamed on the enclosing verb's call.
- Share dependency walk, local inputs: #1807 quoted language in a literal
  `do.call()` argument list; #1808 `eval.parent()`; #1820 `rlang::exec()`;
  #1821 the default `env` of `rlang::env_parent()`/`env_get()`/`env_get_list()`;
  #1822 `rlang::local_bindings()`, `with_bindings()`, `env_bind_active()` with
  `zap()`. Seen by the refuters and not filed: `withAutoprint(exprs = ...,
  evaluated = TRUE)` and `source(exprs = expression(...), local = TRUE)` read an
  input column unseen; a language object built by `call()`/`rlang::syms()` or
  held in a caller variable is outside the walk by decision (#1652, #1807).
- #1809 a later `across()` selection or `.names` reading a package constant's
  lazy-load promise; #1810 a false "column of the input, not a summary defined
  earlier" hint; #1811 the unevaluated-binding hint for a constant argument.
- DuckDB preflight: #1812 `json_execute_serialized_sql()`; #1813 a caller macro
  named with an operator token; #1814 `.geojson`/`.geojsonl` replacement scans;
  #1818 `factorial`, `regexp_matches`, `trunc` bound from syntax.
- #1815 a lazy SQL expansion or share summary drops the input's
  `window_frame()` while keeping its window order (decided: the frame travels
  with the order).
- #1816 documentation: `count()`/`summarise()` after a sorted lazy result can
  be refused by the database (dbplyr folds the query; native `arrange() |>
  count()` fails alike). #1817 documentation: only a bare top-level `UNNEST()`
  share source is checked for cardinality.
- #1819 `filter_out()` and `nest_by()` are missing from the independent
  data-mask registry (`static_spelling_rules()$dplyr_mask`): a nested
  `if_any(everything(), ...)` or `across(everything())` is expanded against the
  outer summary and returns a wrong value.
- #1823 `print()` shows an injected nested specification as `<mrgn_gr_>`.

Rejected, so not findings: a share request inside a PostgreSQL
transaction begun with a raw `BEGIN` aborts it (ADR 0020's #774 amendment
scopes the savepoint to transactions begun through DBI; RPostgres's own
`dbWriteTable()` behaves alike); a Grouping specification passed by position to
`expand_with_margins()`, the nesting verbs or `inspect_grouping()` gets
tidyselect's `.by` error (native `.by` does the same; no contract sentence).

Second round, repaired by PR #1838:

- Share dependency walk, local inputs: #1824 the components of a literal glue
  template (a template held in a variable stays outside); #1825
  `as.list.environment()`, `lapply()` and `eapply()` over the mask; #1829 an
  inheriting `rlang::env_get()` on an environment the walk cannot place; #1830
  `match.fun(get)` (`rlang::as_function()` stays outside); #1831 a function
  built in place by `rlang::new_function()` or `as.function(list(quote()))`;
  #1832 a later summary selecting an earlier share by a string (`any_of()`
  excluded, which #1619's tests pin); #1833 a local bound by base `assign()`
  (`delayedAssign()` and the other binders stay refused).
- #1826 the parentheses around a function literal or `pkg::fn` on the right of
  a magrittr pipe; #1827 `%!>%` owns a data mask as `%>%` does (`%$%` does
  not).
- #1828 a failed first `across()` selection carried a generated
  `dplyr::all_of(resolve())` layer.
- DuckDB preflight: #1834 unquoted non-ASCII identifiers and Unicode spaces;
  #1835 `by(...)` is a call head on DuckDB 2.0; #1836 a star modifier is told
  from a multiplication.

## The sweeps of 2026-11-28

- #1843: ten more names DuckDB binds with no call head are listed; `SHOW`,
  `DESCRIBE`, `DESC` and `SUMMARIZE` are refused as statements beside any
  caller macro; and a two-part name is looked up in DuckDB's own
  catalog last, so `information_schema.tables` is read as a stored view. `tests/testthat/test-duckdb-implicit-reach.R` now asks DuckDB
  for this family, so a name it reaches from a form in
  `tests/testthat/helper-duckdb-reach.R` fails that test rather than waiting
  for a hunt. Still admitted by ADR 0020: a statement naming no relation and
  no call head, for which no catalog is read, and a name reached only from
  syntax the forms do not hold.
- #1844 (`wontfix`): a nested tidyr verb other than `uncount()`, `unnest()` and
  `unnest_legacy()` (#1965) is read as ordinary code, so a column of the nested
  frame that shares an earlier summary's name is refused as a dependency.
  Registering tidyr's other bare names would claim other packages' calls.
  `expand()` and `complete()` refuse `across()`, `if_any()`, `if_all()` and
  `c_across()` in an argument of theirs other than the input (#1967, #1987),
  because the mask that evaluates it depends on whether the input is grouped.
- #1845: the share dependency walk knows callees by name and the set is open
  (`cli::format_error("{sh}")`, `tibble::tibble_("sum(sh)")`,
  `glue::identity_transformer()`, `purrr::invoke_map()` on that date). One
  more callee the walk does not read is this issue, not a new one: the decided
  repair binds the share's name during a local summary.
  `tools/hunt/share-reader-sweep.R` lists the calls.
- #1846: no CI job runs DuckDB 1.5.

## The hunt of 2026-11-29

Filed, open on that date unless marked:

- #1851 `held_share_marker()` recurses once per nesting level of a summary's
  list value beside a share. #1860 is the rule for the family (a walk over what
  the caller supplied holds its own worklist) and covers a summary expression's
  nesting and a caller error's parent chain; `tools/hunt/depth-sweep.R` asks
  dplyr for the ceilings, so one more recursive walk is that issue.
- #1852 an exact option name reaching the dots gets the near-miss wording.
- #1853 an unsorted lazy result that is a bare compound (SQLite; the generic
  path and PostgreSQL under `.duplicates = "keep"`) is read wrongly as an
  operand of a set operation; decided: seal the public graph. dbplyr 2.6.0
  writes any `union_all()` chain that way, so the native chain failing alike
  is not the control.
- #1854 documentation: Arrow refuses a join or a union with a sorted result on
  the left.
- #1855 a symbol's name read with `as.character()`, `all.vars()` or
  `deparse()` and compared with names from the data, in a session that cannot
  represent the name: `grouping_helper_vars()`, `computed_selection_leaves()`
  and `is_name_only_expr()`. One more such site is this issue. A non-ASCII
  name typed in a script under such a locale is another symbol, which native
  dplyr does not find either: not a finding.
- #1856 SQLite rowid alias names folded with `tolower()`.
- #1858 the internal order columns of a sorted SQLite result reach a consumer
  that embeds its render (`rows_append()`, `rows_insert()` in place); decided
  as ADR 0031's rule after #976 and #1179: only the top-level render of a
  direct result carries them.
- #1859 `.duplicates = "drop"` sorts column names with the radix method, which
  refuses a non-ASCII name with no encoding mark. A probe that spells such a
  name as a `\u` escape or a string literal marks it and misses this.

Decided and closed as not planned:

- #1857: the share dialect answer is recorded per dialect class, so a
  connection whose `sum()` over a string is the caller's own decides for later
  connections of that dialect (ADR 0020, exemption 2).
- #1861: under `ja_JP.eucJP` on macOS a named summary reading a column with an
  accented Latin name fails where `rlang::as_label()` meets R's invalid
  `deparse()`.

Rejected, so not findings: a Boolean-word SQLite result losing its Margin
order under `head()` or `filter()` (ADR 0018, ADR 0031, #1095, #1136); the
first share question closing a result set the caller holds open on a
one-result driver, with the driver's warning muffled (`?last_sent_queries`);
an unnamed top-level `across("sh", f)` after a share getting tidyselect's raw
error (#1832's Decision names it as not repaired); a value derived from the
share-name binding that does not hold its token (#1845, #1652).

## The hunt of 2026-12-01

Filed, open on that date:

- #1875 an Arrow Dataset query that overwrites a partition column gets the
  partition's stored values back from a summary or an expansion: the package's
  own `collapse()` puts a second projection over the caller's. A `collapse()`
  the caller writes after the overwrite is Arrow's own and is not a finding.
  The nesting verbs and shares are refused on Arrow before a query is built,
  so no other verb reaches it.
- #1876 SQLite `compute()` into a new persistent table whose creation rebinds
  a bare source name; decided: #1282's delayed publication extends to a new
  persistent destination. Persistent self-overwrite of the input, with or
  without a namesake in an attached schema, stays under ADR 0031's
  self-overwrite text.
- #1877 and #1881 are one family, with its rule in #1881: on DuckDB, a
  statement the package sends expecting that it may fail (the share dialect
  question, the dynamic-`PIVOT` wrapper) is not sent on the caller's
  connection, since DuckDB 2.0 invalidates a transaction on any error. One
  more such statement is that rule. `dbCommit()` returning `TRUE` on an
  invalidated transaction is duckdb's.
- #1878 `dd$name()` refused on a duckplyr frame although the expression binds
  `dd`. `quote(dd$f(v))` and a dead branch stay refused: the walk is static.
- #1879 on dtplyr with two or more grouping sets, the nesting verbs refuse a
  raw or complex payload column and a complex dimension under the default
  label. A raw key or dimension stays refused for `nest_with_margins()`, whose
  native composition fails alike; `expand_with_margins()` stays refused, as
  native `union_all()` is. Three earlier notes excluded this error against a
  control one step short of the composition ADR 0044 names.
- #1880 on a duckplyr frame, R evaluates every summary; decided against
  duckplyr's translation, which the all-named, share-free call was getting. A
  value that equals the same call on the plain data frame is not a finding.
  Every Margin call on a duckplyr frame materializes at `ungroup()` (#1868).
- #1882 SQLite `compute()` of a result with a Boolean-word column refused
  under an unresolvable view or trigger; decided: an explicit column list in
  place of `RENAME COLUMN`.
- #1883 on dtplyr, `nest_by_with_margins()` refuses a raw or list-based key
  its collect-first reference groups; decided for that verb only.
  `tools/hunt/dtplyr-nest-sweep.R` sweeps this family, so one
  more class the nesting verbs refuse on a dtplyr step is #1879 or #1883.

Rejected, so not findings: on SQLite a summary over a volatile lazy input (a
`random()` column) whose subtotals do not add up to the grand
total (#919, #1707; the guide documents one read per grouping set).

## The hunt of 2026-12-02

Filed, open on that date:

- #1887 on PostgreSQL a share over a `real` summary divides operands
  converted at different precisions; decided: the same `* 1L` on both.
- #1888 is the rule for a duckplyr frame: after the materializing step every
  Margin verb computes on the plain data frame and the class is restored once
  (ADR 0044, extending #1880). One more class, unit, level or order that the
  plain data frame keeps and the duckplyr frame's result does not is that
  issue. `tools/hunt/duckplyr-class-sweep.R` sweeps this family.
- #1889 the share dialect question on DuckDB is rendered in the caller's
  dialect and sent on the private connection. The answer stays recorded per
  dialect class (#1857).
- #1890 on dtplyr a dimension derived by arithmetic from a labelled column
  keeps the evaluated column's label through the display conversion. The
  keyless empty cell of `nest_by_with_margins()` on such a step is built from
  the zero-row proxy and keeps none; the proxy stays a zero-row evaluation.
- #1891 an sf input's grouping sets are evaluated through `group_by()`, sf's
  grouped method.
- #1892 a name the caller chose or generated is an output on every input but
  Arrow and is never matched to a formal of the dispatched method (sf's
  `do_union`, `is_coverage`, `.dots`; a share `across()` generating `.by` or
  `.groups` on SQLite and dtplyr). One more such name is that issue. sf's
  combine-or-union switch is not an argument of the Margin verb.
- #1893 SQLite `compute()` of a joined or set-operated result with a
  Boolean-word column; decided: a positional zero-row anchor.
- #1895 a `mutate()` on a grouped `lazy_dt()` root that writes an existing
  factor or ordered column is refused at construction. A new column, a
  non-factor target and an ungrouped root stay admitted.
- #1896 on dtplyr the empty-set placeholder is a constant, so a summary named
  `.N` is not read as a reference to it.
- #1897 documentation: on PostgreSQL's native grouping sets `grouping_id()` of
  two or more columns is numeric and a bit operator needs `as.integer()`
  (ADR 0033, #1569).

Decided and closed as not planned:

- #1894: every Grouping-plan refusal on a DuckDB input follows the metadata
  statements (#1785), so a failure of those statements replaces it.
- #1898: on PostgreSQL a share is divided as `NUMERIC`, dbplyr's rendering of
  `as.double()`, and is exact to 15 significant digits; no cast is written per
  dialect.

Rejected, so not findings: an aggregate or operator the PostgreSQL session
defines ahead of `pg_catalog` on `search_path` changing labels and shares
(dbplyr's and tidyr's own SQL is captured alike); a Parent share under
`cube()` or a nested specification (refused by the Rd and ADRs 0010 and 0017);
the statement `SELECT keyword_name FROM duckdb_keywords()` beside the share
dialect question, which duckdb's own `dbConnect()` sends for the private
connection; a dictionary-typed Arrow partition field, which arrow 26.0.1.1
cannot build from R.

## The hunt of 2026-12-04

Filed, open on that date:

- #1915 the observed Margin-label check names its count outputs after the
  columns, so a dimension named `sum`, `as.character` or `==` (dbplyr) or
  `.data` (Arrow) ahead of another fails; decided: internal output names.
  #1916 is the same name in the label mutate on Arrow; decided: the `.data`
  output is written last. `tools/hunt/dimension-name-sweep.R` sweeps this
  family, so one more name a generated verb trips on is one of these two.
- #1917 on Arrow a missed absorption warning in a generated label mutation
  ends in "object 'expressions' not found"; decided: hold the values in the
  call, as #1904 did, at every `!!!` splice of a local symbol Arrow can
  absorb.
- #1918 `rlib_warning_verbosity = "quiet"` lets Arrow read before ADR 0025's
  refusal; decided: the promise holds under the option (scope it, and muffle
  what the caller had quieted).
- #1919 on Arrow the Repeated-condition line counts occurrences; decided:
  once per branch.
- #1920 and #1928 on dtplyr, something beside the caller's summaries turns
  off GForce for the grouped call (a direct `grouping_bit()` or
  `grouping_id()` constant in `j`; a bare `dplyr::first()` or `last()` beside
  a share taking the checked path), so an integer `median()` is refused and a
  native label lost. A helper nested in a caller expression fails natively
  too.
- #1921 documentation: the zero-row read on DuckDB covers every input column,
  so one the driver cannot return (`BIT`, `UNION`, `BIGNUM`) fails the call;
  `select()` first. ADR 0002 keeps the read whole.
- #1922 documentation: values a database groups as equal and casts to
  different text (`numeric` 10 and 10.0, two spellings of one interval, 0 and
  -0) sort by that text, apart from their subtotal. ADR 0018's key is the
  result's own column.
- #1923 on PostgreSQL's native path the missingness term of a labelled
  row-typed dimension reads the pre-label column; decided: the term reads the
  cast.
- #1924 is the rule for an sf result with two geometry columns: a step that
  only renames or subsets columns for the package's bookkeeping runs on the
  column frame and the sf result is rebuilt once (ADR 0044).
- #1925 documentation: an sf geometry summary stands where sf's own
  combination puts it; the share path differs and neither is promised.
- #1927 on SQLite a summary over a set-operation or collapsed input with an
  unreferenced Boolean-word column fails. #1940 extends it to such an input
  on the left of a left, inner, cross, semi or anti join.
- #1929 a `.grouping` selection written as a bare external vector is admitted
  to the discarded leading pass, so its error precedes typed metadata. A
  valid bare vector and `.by = dims` still resolve against types (ADR 0008,
  #873).
- #1930 on SQL the native adapter is the reference for a key read outside an
  aggregate: the grouped value where the set holds the key, a typed `NULL`
  where it omits the dimension. The portable adapter is brought to it; a
  local frame refuses the omitted-dimension call.

Decided and closed as not planned:

- #1926: the sf attribute-geometry relation is not restored where one of
  sf's own methods resets it in a Margin verb. Since #1955 a single-set
  expansion of an ungrouped sf keeps it, as native `mutate(.by = )` does.

Rejected, so not findings: on DuckDB `SET default_order = 'desc'` reversing a
Margin order (ADR 0018: `.sort` inherits `arrange()`'s contract, and native
`arrange()` of the documented key flips alike).

## The hunt of 2026-12-08

Filed, open on that date:

- #1969 is the rule for a held grouping key read outside an aggregate where
  the backend is not SQL: refused. dtplyr checks a key-reading summary for one
  value per group (duplicated rows before); Arrow gives `.data[[k]]` what the
  bare name gets (`NA` before). With #1930 for SQL the family has two outcomes
  and no third, so one more spelling of the read is one of these two, and
  `tools/hunt/adapter-parity-sweep.R` holds the SQL side. The cost is decided:
  a key-reading summary on dtplyr leaves GForce.
- #1970 on SQL the pair around a parenthesized qualified call head,
  `(base::as.integer)(2.7)`, is kept, as #1826 kept a pipe's right-hand side.
  Decided with it: `(base::sum)(v)` on SQL and `(dplyr::n)()` on SQL and
  dtplyr are refused as native refuses them. The `.fns` position keeps
  dropping the pair (#1602, #1613).
- #1971 on SQLite a `sql()` fragment holding a Boolean-word column's name as a
  token outside a single-quoted literal is refused where the input has such a
  column outside the grouping columns; the package does not rewrite caller
  SQL. A fragment using the Boolean literal itself on such an input is
  refused too.
- #1972 an unnamed, rewritten argument of a recognized frame constructor
  (`tibble::tibble()`, `data.frame()`, and the same functions as
  `dplyr::tibble()`, `dplyr::data_frame()`) is named from the caller's
  spelling; `pick()` is left alone and a frame-valued inner argument keeps
  unpacking.
- #1973 a Grouping helper as the subject of `case_match()` on SQL is
  parenthesised at that position only; a literal subject the caller wrote
  stays refused.
- #1974, #2157 on dtplyr, which nested independent masks keep the shield of
  #1819 where an input reads the enclosing `pick()` or a `.`.
- #1976 a `sql()` fragment holding `OVER` as a token outside a single-quoted
  literal takes the portable adapter, so a caller's window runs per grain on
  both adapters. Decided with it: a caller-written `PARTITION BY GROUPING(g)`
  becomes the database's error. The limit (#2114): the scan does not model an
  `E'...'` literal with a backslash-escaped quote, a dollar-quoted literal or a
  nested comment, so an `OVER` behind one can stay native and span every
  grouping set.
- #1975 documentation: ADR 0019's "R evaluates the rebuilt tree the same
  either way" holds for the value and not for a function reading its
  argument's text. #1977 documentation: on the portable query a `sql()`
  fragment cannot name the table qualifier or the row identifier (`rowid`,
  `ctid`). #1978 documentation: a helper in an argument dbplyr requires as an
  R constant (`start` and `stop` of `substr()`, `substring()`, `str_sub()`)
  is refused on native grouping sets.

Rejected, so not findings:

- On PostgreSQL `grouping_id(a, b) / 2L` is 0.5 on the native path and 0 on
  the portable one: ADR 0033 lets a helper's type differ by path, and
  `?grouping_bit` leaves the arithmetic around it to the backend.
- A function that reads its argument's text (`deparse(substitute())`, a
  constructor's automatic name, `stopifnot()`'s message, a stored formula)
  sees the staged expression: one pair where the caller wrote several, none
  around a `list()` or `c()`, the generated tree for `across()`. ADR 0019
  decides the pairs and #1975 writes the consequence down.
- `tibble::tibble_row()`, `tibble::lst()`, `cbind()`, `identity(tibble(...))`
  and a caller's own wrapper name an unnamed rewritten argument from the
  staged expression. They are that same open class; #1972 covers the
  registered constructors only.

## The triage of #1967, 2026-12-08

- #1984: `with_groups()` and `group_modify()` refuse `across()`, `if_any()`,
  `if_all()` and `c_across()` in the arguments they pass on to `.f`. A
  function other than dplyr's that forwards its dots to a verb given as a
  value, such as `lapply()` or `purrr::map()`, is beyond the static walk
  (#1652).

## The hunt of 2026-12-20

`investigation/ninth-workflow-hunt-2026-12-20.md`. Each line is decided in the
issue it names; the shape is not a finding while that issue is open either.

- #2118 closes three holes of #1969's dtplyr check together: a `function`
  literal entry of `across()`'s `list()`, a value whose first extent is 1
  (`t(g)`, `rbind(g)`, `matrix(g, nrow = 1)`), and a one-argument `first()` or
  `last()` over something other than a column.
  `tools/hunt/dtplyr-key-read-sweep.R` sweeps this family, so one more
  spelling of a visible read is a miss of the sweep and not a lane.
- #2134 on dtplyr with a key named `.x`, the `.x` in the `~` lambda of a call
  other than `across()`, `if_any()` and `if_all()`, such as
  `x = purrr::map_dbl(v, ~ .x * 2)`, is read as the key outside a lambda of
  those three, so the call is refused where it returns more than one value per
  group.
- #2120 a Grouping helper that does not reach the rendered SQL as SQL (under
  `c()`, as PostgreSQL `round()` digits, DuckDB `str_pad()` width or DuckDB
  `grepl()` pattern) takes the portable adapter. A translation that raises
  keeps raising: #1978's three positions stay refused. A non-constant the
  caller could write natively in such an argument (`round(x, bit + 1L)`) is
  dbplyr's own.
- #2115 a grouped Arrow Table or RecordBatch keeps its groups: the Margin
  verbs and `inspect_grouping()` ungroup a fresh handle.
- #2108, #2131 an input on any backend whose existing group names none of its
  columns, as after a join that renames it, `rename_with()` or an Arrow
  `select()`, is refused with a Package condition and not rescued.
- #2109 an Arrow query ordered on a key Arrow cannot sort, with no `head()` or
  `tail()` beside the order, loses the order under a summary. The same
  order under an expansion, or beside `head()`, fails natively too.
- #2110 an unnamed frame-constructor argument injected as a quosure is named
  as a written one is (#1972).
- #2111 on a data-frame-backed sf the nesting verbs take a cell's column
  order from `names()`; sf's `select()` moving geometry last is sf's own and
  stays for every other reader.
- #2116 on dtplyr a one-entry `list()` given to `across()` with `.names`
  stays a list where its entry is a string, or a function literal in which the
  static walk finds a read of a data column, grouping keys and formals'
  defaults aside; its other names then come from the step's frame.
- #2141 on dtplyr a `function` literal given to `across()` outside `list()` and
  computing the source of a share, or given a grouping column through `...`,
  fails with "object 'w' not found" where only a column is named `w`, as it does
  in native dtplyr without the share. `list(\(x) weighted.mean(x, w))` and
  `~ weighted.mean(.x, w)` read the column.
- #2119 on dtplyr an `across()` whose `.names` expands to an empty name is
  left to dtplyr's own refusal.
- #2117 tests that put a local name inside a dtplyr summary depend on the
  global environment not binding it: dtplyr resolves the name there, natively
  alike. It is test isolation, not a package defect.
- #2126 a native multi-column `grouping_id()` turned into text shows no decimal:
  each weight above 1 is a numeric literal of scale 0 (`2.`). The mask stays
  numeric; an integer weight stays rejected, as #1897 decided.
- #2112 documentation: PostgreSQL can refuse `distinct()` after a sorted lazy
  result, as it refuses the aggregates of #1816. #2113
  documentation: a later verb on a lazy result hands `grouping_id()` to the
  database, and DuckDB answers with its own function. #2114 documentation:
  #1976's scan is not extended, as the #1976 line says.

Rejected, so not findings:

- A filtered, `head()`-limited Arrow Dataset whose scan stalls when Arrow's IO
  thread pool is short stalls without the Margin verb and under a native
  `union_all()` of the same summaries. It is Arrow's (#1875's rule).

Reported changed: the dbplyr 2.6.1 lane found limit 6 of PR #1799 above not
holding on 2026-12-20, with an expansion without `.id` rendering, collecting
and computing under `sql_options(cte = TRUE)` on DuckDB, SQLite and
PostgreSQL. The coordinator's replay collected one on DuckDB and SQLite.

## The triage of #2200, 2026-12-27

- #2200 on dtplyr, the signals of dtplyr's own translation stay: a quosure
  inside a `~` lambda, such as `~ sum(!!quo(.x))`, deprecates `[[` as in
  native dtplyr, and so does one inside a `function` literal in a `list()`
  that takes a held key through `...` or computes the source of a share,
  which marginplyr writes into a lambda.

## The triage of #2179, #2181 and #2197, 2026-12-28

- #2179 (ADR 0044), on dtplyr, in the `list()` of an `across()` that a share is
  taken from: a call that reads a name the caller does not bind, a column's
  included, as in `times(nchar(g))`; `purrr::compose(\(x) sum(x * w), abs)`,
  where the caller has a `w` and where it has none;
  `{ z <- 3; \(x) sum(x) * z }`, and the same in `local()`; `match.fun("sum")`
  over a summarized column named `.BY`; and `times(.BY)` with a grouping key
  named `.BY`, also where the caller has a `.BY` (#2207).
- #2179, on dtplyr: `list(a = times(k), b = times(k))` with a share of one
  entry; `.data$k` in `identity(\(x) sum(x * .data$k))`;
  `identity(\(x) sum(x * w))` under `.names`, with a share and without one
  (#2116); a quosure as the whole entry, as in `list(a = !!quo(times(k)))`; a
  lambda held in a variable `f`, written `(f)`; and
  `identity(\(x) sum(x) * m)` where only the caller binds `m` and the step was
  made elsewhere.
- #2181 (ADR 0010), on dtplyr: a share's source that names an earlier summary,
  as in `w = sum(v), across(v, \(x) sum(x) + w)`.
- #2197 (ADR 0044), on dtplyr: `across(v, (~ sum(.x)))`, with a share taken from
  it and without one.

## The triage of #2192, 2026-12-28

- #2192 (ADR 0044), on dtplyr: a function of the caller's that looks `.BY` up in
  the frame it is called from, as `f()` does with
  `get(".BY", envir = parent.frame())`; a read of `.BY` after a caller's own
  `median()` that leaves the argument holding the first read unevaluated, as in
  `x = median(v, na.rm = is.null(.BY)), y = names(.BY)`; and `names(.BY)` in the
  second set of `grouping_sets(key, c(h, key))`.
- #2192, on dtplyr: `{ .BY <- 1; max(v) }` with `.by = g`; and a summary that
  reads `.BY`, as `length(.BY)` does, in the grand total of a call without fixed
  keys, also where the place `lazy_dt()` was called in has a `.BY`.

## The triage of #2196, 2026-12-28

- #2196 (ADR 0019), on dtplyr, in a nested verb: `filter(.SD, v > get("k"))`; a
  `{nm}` in the `.names` of `across()`, as in
  `mutate(.SD, across(v, abs, .names = "{.col}_{nm}"))`; `filter(.SD, ...)`;
  and, outside the arguments of its `across()`, `if_any()` or `if_all()`, a
  function only the caller's frame defines, as in `filter(.SD, above(v))`, and
  `filter(.SD, v > cfg$min)`, `filter(.SD, v > .env$k)` and
  `filter(.SD, v > n_distinct(k))`.
- #2196 (ADR 0019), on dtplyr: `filter(lookup, aa > k)` where the caller has a
  `k` and `lookup` a column `k`; a function literal's formal `k` in such a verb,
  as in `filter(lookup, sapply(aa, function(k) k > 1))`;
  `filter(lookup, aa <= n())`; and `lookup %>% filter(aa > nrow(.) - 1)`.
- #2196, on dtplyr: `filter(.SD, above(v), is.function(above))`; and
  `filter(.SD, eval(call))` where only the step's environment holds a variable
  `call`.
- #2196 (ADR 0019), on dtplyr: a `<<-` in a nested verb on a variable the
  caller has, as in `filter(.SD, { n <<- n + 1; v > n })`.
- #2196 (ADR 0019), on dtplyr, in the `across()`, `if_any()` or `if_all()` of a
  nested verb, where the caller and the step's environment each bind the name:
  `f` in `across(v, f)`, `up` in `across(v, ~ up(.x))`, `cfg` in
  `across(v, ~ .x * cfg$min)` and `k` in
  `across(v, list(a = function(x) x * k))`.
- #2196 (ADR 0019), on dtplyr: `mutate(.SD, across(v, times(k)))` where the
  caller's nearest `times` holds no function and a frame around it binds the
  function `times()`.
- #2196, on dtplyr: a caller's variable named `print`, as in
  `filter(lookup, aa > print)`; a pipe that is a function, as in
  `(. %>% filter(aa > k))(lookup)`; and an injected quosure whose own
  environment lacks the variable, as in `filter(.SD, !!q)`.

## The triage of #2207, 2026-12-29

- #2207 (#2215), on dtplyr with a grouping key named `.BY`, `.N` or another name
  data.table locks, in a top-level `across()` that a share is taken from: a
  function that names the key, as in `function(x) sum(x) * nchar(.BY)` and
  `list(a = times(.BY))`, fails.
- #2207 (ADR 0044), on dtplyr with such a key: the refusal of
  `unlist(across(v, function(x) paste(x, .BY)))`, which returned extra rows in
  0.1.0.
- #2214, on dtplyr with such a key: a dplyr verb nested in the summary that
  reads it, as in `nrow(filter(., sum(nchar(.xSD)) == 2))`, reads data.table's
  object.
- #2215, on dtplyr with such a key: a caller's function named as the key in a
  `list()`, as in `across(v, list(a = .BY))`, fails.

## The triage of #2229, 2026-12-29

- #2229 (ADR 0019), on dtplyr, in a nested verb whose input is not made from `.`
  or `pick()`: a `.` or `n()` in an argument the verb owns is not the group's,
  also after `%!>%`, `%<>%` and `%T>%`, in the scoped verbs and in `do()`:
  `nrow(other %!>% filter(v > n()))` is 0 where `other$v` is `1:7` and the
  group has fewer rows, `nrow(filter_out(other, v > nrow(.)))` fails with
  "object '.' not found", and `nrow(do(other, .))` reads
  `other`.
