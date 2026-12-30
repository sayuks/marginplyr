# marginplyr 0.1.0.9000

## New features

* `duckplyr::as_tbl()` now turns a duckplyr frame into an input the Margin
  verbs summarize in DuckDB, with DuckDB's own functions. A duckplyr frame
  itself is computed as local data (#1869).

## Calls that are now refused

* A geometry (`sfc`) dimension of a local or dtplyr input now refuses a string
  `.margin_label`, and takes `NULL` only when every grouping set holds it
  (#1949, #2005).

* In a summary on a SQL input, `(base::as.integer)(2.7)` now returns what
  `dplyr::summarise()` returns for it. `(base::sum)(v)` on a SQL input and
  `(dplyr::n)()` on a SQL or dtplyr input are now refused, as the native
  summary refuses them (#2021). So is a selection helper whose head is
  parenthesized, qualified or bare, such as `(dplyr::pick)(v)`, `(if_any)(...)`
  or `(if_all)(...)` on a dtplyr input and `(if_any)(...)`, `(if_all)(...)` or
  `(dplyr::pick)(v)$v` on a SQL input, each with dplyr's own error (#2091).

* On a dtplyr input, a summary that reads a grouping column outside an
  aggregate, such as `paste0(region, "!")`, is now refused where the grouping
  set holds the column, unless it returns one value per group. It returned one
  row per input row. `across(x, (~ paste0(.data$region, "!")))` and
  `across(x, identity(paste0), region)` are refused in the same way. On an Arrow
  input, such a read written `.data[["region"]]` is refused; it returned `NA`.
  The `.x` and `.` of a `~` lambda given to `across()`, `if_any()` or `if_all()`
  on a dtplyr input stand for the summarized column and are no such read, also
  where a grouping column has that name (#1969, #2118, #2134, #2178).

* On a dtplyr input, a `first()` or `last()` of more than a grouping column that
  `across()` passes through `...`, such as `across(v, paste0, first(list(g)))`,
  is now refused where it does not return one value per group. It returned
  several rows per group (#2129).

* On a dtplyr input, an integer `median()` beside a summary that reads a
  grouping column inside an aggregate, such as `max(region)`, now fails with
  data.table's type error when some groups have an odd and others an even number
  of rows, as `dplyr::summarise()` does. Converting the column with
  `as.double()` avoids it (#1969).

* On a local input, a summary that reaches an earlier share through a call such
  as `do.call(sum, list(quote(share)))`, `glue::glue("{sum(share)}")` or
  `rlang::exec("get", "share")` is now refused. When the input had a column of
  the share's name, the summary was calculated from that column (#1807, #1808,
  #1820, #1821, #1824, #1825, #1829, #1830, #1831, #1845).

* A share now refuses a source summary that reaches an earlier summary through
  such a call, that reads a column of an earlier unnamed data-frame summary, or
  that reads the earlier summary after removing a local of its name with
  `rlang::zap()` (#1774, #1820, #1822, #1824).

* In a summary, `across()`, `if_any()`, `if_all()` and `c_across()` are now
  refused in the arguments, other than the input, of a nested `tidyr::expand()`
  or `tidyr::complete()`, and in the arguments `dplyr::with_groups()` and
  `dplyr::group_modify()` pass to their function. They could select from the
  outer input instead of the nested one (#1967, #1984, #1987).

* `dplyr::group_indices()` with no argument is now refused in a summary, as
  `dplyr::cur_group_id()` is. On a local input it returned 1 in the Grand total
  row (#1968).

* On a dtplyr input, `across()` with a `.names` that gives an empty name is now
  refused. The output took the source column's name (#2119).

* On SQLite, a `sql()` fragment in a summary that names a column called `TRUE`
  or `FALSE`, in any case, is now refused when no grouping set holds the column.
  SQLite read the name as a constant, so `sum(sql('"TRUE"'))` by group was 0.
  Without groups it was the sum of the column, and that call is refused too
  (#1971).

* On DuckDB, more inputs are refused because reading their column types could
  read their source rows: `read_single_csv_file()` with auto-detection, a CSV
  path quoted in backticks, a view over an auto-detected CSV file with an
  unquoted name such as `vé`, a CSV reader followed by a non-ASCII space, a
  `.geojson` file and `json_execute_serialized_sql()` (#1776, #1779, #1812,
  #1814, #1834). So are inputs that can reach a macro you defined: any input
  while a macro of yours has the name of an operator or of a function DuckDB
  calls for other syntax, such as `->>` or `count_star`; a `SHOW`, `DESCRIBE` or
  `SUMMARIZE` statement while the database holds any macro of yours; and an
  unquoted call to a macro named `by`, to one named `exclude`, `replace` or
  `rename` directly after `*`, or to one with a name of two or more characters
  that are not all ASCII, such as `mé` (#1780, #1813, #1818, #1834, #1835,
  #1836, #1843).

* A summary of a duckplyr frame that calls DuckDB as `dd$sum(v)` is now refused
  with a pointer to `duckplyr::as_tbl()` (#1869).

* On a SQL input, a summary that calls a SQL function named `unnest` with a
  second argument, such as `unnest(list(v), sql("max_depth := 1"))` on DuckDB,
  now fails, because the call is read as `tidyr::unnest()`. Write the whole call
  in `sql()`: `sql("unnest(list(v), max_depth := 1)")`. `unnest(list(v))` still
  works (#1965, #2222).

* On a SQL input, a summary that calls a function or macro of your own database
  with more than one argument now fails when it is named `distinct_prepare`,
  `filter_out`, `group_by_prepare`, `group_nest`, `group_split`, `nest_by`,
  `pull`, `sample_frac`, `sample_n`, `top_frac`, `top_n`, `uncount`, `ungroup`
  or `unnest_legacy`, or as one of dplyr's scoped verbs (`?dplyr::scoped`), such
  as `mutate_at`, because the call is read as that verb. Write the whole call in
  `sql()`, as in `sql("top_n(max(v), 1)")` (#1819, #1965, #2225).

## Changed results

* A summary now leaves the selections written inside more nested verbs to those
  verbs: `dplyr::filter_out()`, `dplyr::nest_by()`,
  `dplyr::group_by_prepare()`, `dplyr::distinct_prepare()`,
  `tidyr::unnest_legacy()`, the `...` of `tidyr::unnest()`, and a verb on the
  right of the pipe `%!>%` or `%<>%`. `if_any(everything(), ...)` there
  selected from the outer input, so a count could be wrong (#1819, #1827,
  #1965, #1966).

* On a dtplyr input, `n()` and `.` in an argument of a nested verb, other than
  its input, can now be the verb's own where 0.1.0 read the group's data. This
  concerns `filter_out()`, `nest_by()`, `group_nest()`, `group_split()`,
  `group_by_prepare()`, `distinct_prepare()`, `pull()`, `do()`, `ungroup()`,
  `sample_n()`, `sample_frac()`, `top_n()`, `top_frac()`, `tidyr::uncount()`,
  `tidyr::unnest()` and `tidyr::unnest_legacy()`, and dplyr's scoped verbs
  (`?dplyr::scoped`). After the pipe `%!>%` or `%<>%`, it also concerns verbs
  that already had their own arguments after `%>%`, such as `filter()`,
  `slice()`, `arrange()` and `select()`. `n()` counts the rows of the verb's
  input, or of each of its groups where it is grouped, or fails where the verb
  gives it no meaning, as in `pull()`. `.` is what the pipe, `do()` or a `~`
  lambda binds it to, and where none does, it is no longer the group. After
  `%T>%`, the pipe still returns its left side, but a call can now fail for the
  same reason, as `other %T>% pull(n())` does. To read the group, write `.N` for
  `n()` and `.SD` for `.`, or compute the value before the verb, as in
  `{ m <- n(); nrow(filter_out(other, v > m)) }`. Where the input of the verb, or
  of a verb around it, is written with the summary's `.` or with `pick()`, `n()`
  and `.` can still read the group (#2229).

* On a local input, an unnamed argument of a summary written as a `tibble()` or
  `data.frame()` call is now named after the expression you wrote when it holds
  `c_across()`, `if_any()`, `if_all()`, a nested `across()`, `grouping_bit()` or
  `grouping_id()`. `tibble(sum(c_across(c(v, w))))` gave a column named
  `sum(...)` (#1972, #2013, #2110).

* A duckplyr frame's summaries are now evaluated in R, and its columns have the
  classes the same call on a plain data frame gives. Without a share or an
  unnamed summary, DuckDB evaluated them, so `any()` over `TRUE` and `NA` was
  `NA`, and a factor dimension could come back as character (#1880, #1888).
  A named summary of a `"thrifty"` frame without a share now returns a frame of
  `"lavish"` prudence (#1886).

* After `library(duckplyr)`, the steps a Margin verb or `inspect_grouping()`
  takes on a local input are now dplyr's own, so on a plain data frame its
  values can differ from those of `dplyr::summarise()`. They were duckplyr's,
  and the result changed where DuckDB computed one of them otherwise than dplyr
  does. A dplyr verb you write in an argument still runs duckplyr's. For
  example, on a data frame (#2152):

    * a summary whose arguments are all named and none a share was `NA` for
      `any()` over `TRUE` and `NA`, had a `difftime` key in seconds and, without
      `.sort`, no fixed order of groups. Where a dimension was a factor with an
      `NA` level and `.margin_label` a string, as it is by default, it stopped
      with an internal error.

    * with `.margin_label = NULL` or `NA_character_`, each Margin verb changed a
      dimension that a grouping set leaves out. A `difftime` one came back in
      seconds and, but for a summary with a share, a factor one as character.

* On a SQL input, a `sql()` fragment holding a window clause, such as
  `sql("SUM(v) / SUM(SUM(v)) OVER ()")`, now runs within each grouping set on
  DuckDB and PostgreSQL. It ran over the rows of every grouping set. Such a call
  reads its input once per grouping set, and another `sql()` fragment in it that
  reads a grouping column outside an aggregate now fails in the database
  (#1976).

* On a SQL input, a summary that reads a grouping column outside an aggregate,
  such as `year + 1L`, now has the same result whichever query marginplyr
  writes: the group's value, or `NA` where the grouping set omits the column.
  The query with one branch per grouping set failed on DuckDB and PostgreSQL,
  and on SQLite it gave the Grand total row the value of one input row (#1930).

* On DuckDB and PostgreSQL, `grouping_bit()` and `grouping_id()` now have their
  value where dbplyr used the text of their SQL in its place.
  `c(grouping_bit(g))` was the text `GROUPING(g)`, and on PostgreSQL
  `round(sum(v), grouping_bit(g))` was `NA`. A summary that uses a helper in
  such a call, or pipes it into a function such as `max()` or DuckDB's `hex()`,
  now reads its input once per grouping set, and a `sql()` fragment in it that
  reads a grouping column outside an aggregate fails in the database (#2120,
  #2128). A `grouping_id()` of two or more columns pasted into text no longer
  has a decimal, as in `"a0.0"` (#2126).

* On SQLite, an unsorted lazy result is now one operand of a later `union()`,
  `intersect()` or `setdiff()`. `setdiff(x, result)` could return rows of
  `result` (#1853).

* On DuckDB, a summary with a share now keeps the input's
  `dbplyr::window_order()`, as one without a share does (#1791). On a SQL
  input, `dbplyr::window_frame()` is now kept together with that order, and
  dropped without it (#1815).

* On PostgreSQL, a share of a `real` summary is now divided at one precision. A
  value divided by itself could be 1.000001 (#1887). A sorted summary no longer
  places a labeled composite value whose fields are all `NULL` among the
  missing values (#1923).

* `dplyr::compute()` of a lazy SQLite result into a new persistent table now
  writes every row when the table takes the name of a source in an attached
  database. It could write a single row (#1876).

* On DuckDB 2, a share, or the refusal of a dynamic `PIVOT` input, no longer
  aborts a transaction you began, which lost the transaction's earlier writes
  (#1877, #1881). For an input whose SQL contains the word `PIVOT`,
  `last_sent_queries()` now records a `"dynamic_pivot"` query (#1881).

* On an Arrow Dataset, a summary or an expansion now uses the values your query
  gave a partition column, as in `mutate(year = year + 1L)`. It returned the
  stored ones (#1875).

* A Margin verb or `inspect_grouping()` no longer removes the groups of the
  grouped Arrow `Table` or `RecordBatch` it is given, so a second call has the
  same fixed keys as the first (#2115).

* On a dtplyr input, a summary now returns the Grand total row when none of its
  summaries has an output, as when `across()` selects no column (#1794).

* On a dtplyr input, a function literal in a one-entry `list()` given to
  `across()` with `.names` now reads the input's columns. The call failed, or
  used your variable of the column's name when there was one (#2116).

* On a dtplyr input, a function in `across()` that takes a grouping column
  through `...`, or that computes the source of a share, now keeps the `.x` and
  `.` it writes itself, as in `\(x, k) sapply(x, \(.x) .x)`. They were read as
  the summarized column, which could return a wrong value (#2129).

* On a dtplyr input, a function literal given to `across()` outside `list()`,
  as in `across(v, \(x) weighted.mean(x, w))`, now reads only what is defined
  where you make the call when it takes a grouping column through `...` or
  computes the source of a share, as it does in `dplyr::summarise()`. Where no
  `w` is defined there, the call now fails with "object 'w' not found", even if
  a column or the place you called `lazy_dt()` has one. For the body to read the
  column `w`, write the literal in a `list()`, or a lambda such as
  `~ weighted.mean(.x, w)` (#2141).

* On a dtplyr input, a call that returns a function, given in the `list()` of an
  `across()` that a share is taken from, as in `across(v, list(a = times(k)))`,
  is now evaluated where you make the summary, as on a local data frame. It read
  a column `k` before your variable `k`, which could return a wrong value, and
  failed where the place you called `lazy_dt()` could not see `times()`. A
  function that the call returns as you wrote it, as in
  `identity(\(x) sum(x * w))`, still reads the columns. Any other function
  written in the call now reads your variable `w` and not the column `w`, and
  fails if you have none: one the call does not return, as in
  `purrr::compose(\(x) sum(x * w), abs)`, and one made inside a function or
  `local()`, as in `local(\(x) sum(x * w))`. Some other calls that returned now
  fail: `times(nchar(region))` where you have no variable `region`, and
  `times(.N)` and `purrr::compose(\(x) sum(x) * .N, abs)` where you have no
  variable `.N`. Where only the place you called `lazy_dt()` could see `times()`
  or a variable `z`, `times(2)` and `purrr::compose(\(x) sum(x) * z, abs)` fail
  too. `{ z <- 3; \(x) sum(x) * z }` no longer reads the `z` it sets: it fails, or
  reads a column or another variable `z`. In `local()` it still reads its own.
  With a grouping column named `.BY`, `.SD`, `.N`, `.I`, `.GRP`, `.NGRP`,
  `.SDall`, `.xSD` or `.iSD`, `times()` of that column, as in `times(.BY)`, fails
  until you rename it, even if you have a variable of its name. With a summarized
  column named `.BY`, `.SD`, `.GRP`, `.NGRP`, `.SDall`, `.xSD` or `.iSD`,
  `match.fun("sum")` fails until you rename it; writing `sum` works (#2179).

* On a dtplyr input, an argument that `across()` passes through `...` can have
  another value where it writes `.` or `.x`. With `f <- function(x, n, ...) n`
  and no variable `.x` of yours, the `n` of
  `across(v, f, n = length(.)), p = share_of_total(v)` was the number of rows. It
  is now the number of columns of the group's data, as in `dplyr::summarise()`.
  `n = length(.x)` there was the number of rows too, and now fails.
  `n = sapply(list(1:7), function(.) length(.))` and
  `n = 1:7 %>% {length(.)}` are now 7 there. They are also 7 without the share,
  in the rows grouped by `region`, in `across(v, f, n = ..., k = region)`, but
  with `k = first(region)` or `k = last(region)`, or with `identity(f)` for `f`,
  they are still the number of columns (#2129, #2201).

* On a dtplyr input, `across()` that takes a grouping column through `...`, or
  that computes the source of a share, now looks a function name in parentheses,
  as in `across(v, (f), region)`, up first where you make the call. Some
  such calls failed, or used a function of that name where the input was made
  (#2129).

* On a dtplyr input, `across()` that passes a grouping column to `n_distinct` or
  `[[` through `...` can now use your variables in the same argument, as in
  `across(v, n_distinct, paste0(max(g), sep))`. The call failed (#2156).

* On a dtplyr input, `.SD` in a summary, and a `.` that stands for it, now holds
  the columns it holds in `dplyr::summarise()`: every column except those the row
  is grouped by. It also held those, and a column of the package's own in a
  subtotal or Grand total, so `sum(.SD)`, `ncol(.SD)` and `names(.SD)` were
  wrong. With a character grouping column in `.by`, `sum(.SD)` failed, and now
  returns the sum of the other columns. In a row grouped by `region`,
  `.SD$region` is now `NULL`, and `split(.SD, by = "region")` fails. In a row
  not grouped by it, a grouping column named `.BY`, `.N`, `.I`, `.SDall`, `.GRP`,
  `.NGRP`, `.xSD` or `.iSD` has a private name in `.SD` (#2148).

* On a dtplyr input, in a summary that reads `.SD`, a call that evaluates its
  arguments beside a data frame reads a column the row is grouped by as the
  group's one value, as in `dplyr::summarise()`. Such calls are a nested verb
  such as `filter()` or `tidyr::expand()`, `with()`, `within()`, `subset()`,
  `transform()`, `[`, the pipe `%$%`, and an assignment such as
  `kept[region == "East", "x"] <- 0`. `filter(.SD, region == "East")` still works.
  `nrow(filter(.SD, .env$region == "East"))` now compares a variable outside the
  data, as in `dplyr::summarise()`, and not the column, and
  `filter(.SD, .data$region == "East")$x` now fails, as it does there; write
  `region` for `.data$region`. A read that depends on the
  column's length changes: in a group of two rows,
  `sum(mutate(.SD, z = length(region))$z)` was 4 and is 2, and
  `slice(.SD, which(region == "East"))`, `reframe(.SD, z = region)` and
  `.SD[order(region)]` return at most one row.
  `mutate(.SD, z = if_else(region == "East", x, 0))`,
  `mutate(.SD, z = order(x, region))`, `.SD[order(x, region)]` and
  `with(.SD, tapply(x, region, sum))` now fail in a group of several rows, and
  `ifelse()` in place of `if_else()` repeats the group's first `x`; write
  `rep_len(region, length(x))` for `region` there.
  A data frame made in the summary from such a call without a name, as in
  `data.frame(with(.SD, sum(nchar(region))))`, names the column after generated
  code; give it a name, as in `data.frame(chars = with(...))` (#2219).

* On a dtplyr input, the elements of data.table's `.BY` in a summary now have the
  names of the grouping columns, as in `dplyr::summarise()`. They had names of
  the package's own, so with `.by = region`, `paste0(.BY$region, "!")` was `"!"`
  in every row, `is.null(.BY$region)` was `TRUE`, and `x = .BY$region` failed.
  `.BY` lists the columns of `.by` first, and in a subtotal only the columns the
  row is grouped by. The grand total has no `.BY` unless the call has a `.by`
  column or the input is grouped. A function of yours that looks `.BY` up in the
  frame it is called from can still find the package's names (#2192).

* On a dtplyr input, summaries such as `n = nrow(filter(., v > 1))`,
  `n = nrow(mutate(., z = 1))` and
  `n = nrow(as.data.frame(.) %>% filter(v > 1))` now read the rows of the group.
  These three read another `.`, such as that of `with(list(. = other), ...)`, or
  failed. The pipe in the summary `n = is.function(. %>% filter(v > 1))` is still
  a function, and the `.` of `sum(.$v)` or `n_distinct(.)` still does not stand
  for the group's rows (#2157).

* On a dtplyr input, a verb such as `filter()`, `mutate()` or `tidyr::uncount()`
  nested in a summary now reads your variables where you write the summary, as
  they are when you call the Margin verb. It looked for them where `lazy_dt()`
  was called, when the result was collected. So in a function that takes the
  step and a `k`, `nrow(filter(.SD, v > k))` failed or used another `k`, and a
  data frame made in the function was not found by
  `nrow(filter(lookup, aa > 2))`. In a function that calls `lazy_dt()` itself,
  queries built in a `for` loop over `k` and collected after it all used the
  last `k`. Where the `k` of your function is missing or fails,
  `nrow(filter(.SD, v > k))` now fails too, also where `lazy_dt()` was called
  beside another `k`. In `filter(lookup, aa > k)`, a column `k` of `lookup` or
  of the input still comes before your variable `k`. Some variables are still
  looked for where `lazy_dt()` was called: the `k` of `filter(.SD, v > k)` in a
  summary you write in the global environment, and, in one you write in a
  function, the `k` of `filter(.SD, v > k)$v`, where you have an unlocked
  `total` the `total` and the `k` of
  `filter(.SD, { total <<- total + 1; v > k })`, and the `cfg` of
  `filter(.SD, v > cfg$min)`, but not that of
  `mutate(.SD, across(v, ~ .x * cfg$min))` (#2196).

* On a dtplyr input, a dimension now keeps the variable label it gets from a
  calculation, such as `v * 2`, on a labeled column (#1890, #1906).

* On a data-frame-backed sf input whose geometry column is not last, positions
  and ranges in `.by` and `.grouping` now count the columns in the order the
  input has them. With columns `g`, `geometry`, `h` and `v`, `.by = 3` was `v`
  and is now `h`, and `.by = g:h` now includes the geometry (#1955).

* On a data-frame-backed sf input, a geometry column that is not last now keeps
  its place among the columns you do not group by, in an `expand_with_margins()`
  result with a single grouping set and in the nested cells of
  `nest_with_margins()` and `nest_by_with_margins()`. Geometry columns were put
  last (#1955, #2111).

* On an sf input, for two or more grouping sets, a tibble-backed input gives a
  tibble-backed result (#1905), whose geometry summaries come after the others
  when it has no share (#1938). For a single one, `sf::st_agr()` of a result with
  two geometry columns now names each of its other columns, where it could have
  `NA` for one (#1950).

* On an sf input, an `expand_with_margins()` or `summarize_with_margins()`
  result that combines two or more grouping sets and has two or more geometry
  columns is now sf. It was a plain tibble, or could fail where a tibble-backed
  input had two geometry columns in `.by` (#1924, #2218). On a tibble-backed
  input, such an `expand_with_margins()` result now has the geometry columns you
  do not group by after its other columns. With a share, such a
  summary keeps the order its summaries are written in, geometry summaries
  included, where a data-frame-backed input had put the geometry summaries
  after the others. The `rename()` method of sf can fail on a result with two
  or more geometry columns before the column you rename. Write the geometry
  summaries last instead, as in
  `n = sum(v), p = share_of_total(n), a = sf::st_union(geometry),
  c = sf::st_centroid(sf::st_union(geometry))`. Where a geometry column comes
  from `.by`, give the input's columns the names you want when you create it, and
  each summary its name in the call.

* A Margin verb, or `dplyr::compute()` of its result, no longer takes a time
  limit set with `setTimeLimit()` as the answer to a question of its own, which
  let the call go on without a limit (#1782, #1790, #1796, #1797, #1805, #1872,
  #1873). An interrupt no longer leaves an option the package set for its own
  use changed for the rest of the session (#1870, #1871).

* On a dtplyr input, a share of an `across()` whose `.fns` is a two-sided
  formula, or a `list()` that holds one, now takes its source from the right
  side, as the summary without the share does. It took it from the left side:
  in `across(v, sum(.x) ~ max(.x))` beside `share_of_total(v)`, `v` was `sum()`
  and is now `max()` (#2200).

## Fixed errors

* On a local input, a summary that binds a value written with an empty argument
  through `rlang::env_bind()`, `env_bind_active()`, `env_poke()`,
  `local_bindings()` or `with_bindings()`, such as
  `rlang::env_bind(env, y = m[, 1])`, no longer fails with `argument "part" is
  missing`. Neither does one with a trailing comma in a call to any of these
  but `env_poke()`, such as `rlang::env_bind(env, y = 1, )` (@M-Colley, #2170).

* A share can now select the output of an `across()` written after another
  summary when the `across()` reads an argument already evaluated or a function
  or constant of a package. Whether it could depended on what the session had
  run before (#1773, #1793, #1809). An `across()` given an empty `list()` is no
  longer taken to have outputs (#1795), and a share source can read a local it
  made with `assign()` (#1833).

* A summary can now refer to an earlier summary that has the name of a variable
  holding a Grouping specification (#1778).

* A summary now accepts a parenthesized function on the right of a `%>%` pipe,
  as in `v %>% (function(x) sum(x))` (#1826), and `grouping_bit()` or
  `grouping_id()` in the input written first in a verb on the right of a pipe
  that also writes `.` (#1989). On a local input, a verb in a chain of `%T>%`,
  `%!>%` or `%<>%` now receives the result of the step before it; the chain
  failed with an unused argument error (#1989).

* A Margin verb no longer evaluates an argument of your function that has the
  name of a selected column (#1803).

* `.duplicates = "drop"` now works with column names outside ASCII that carry no
  encoding mark (#1859). On a local or Arrow input, `grouping_bit()` and
  `grouping_id()` now work for a column whose name the session's encoding cannot
  represent (#1855).

* Summaries that add hundreds of columns in one expression, and errors with a
  chain of thousands of parents, no longer overflow the stack (#1860).

* An sf input now works in a summary with no geometry output, in one named
  `do_union`, `is_coverage` or `.dots`, with a name such as `..1` or a
  grouping column such as `..+1`, with a set precision, with two geometry
  columns in `.by`, and with a typed-missing label beside a geometry every
  grouping set holds (#1891, #1892, #1924, #1939, #1952, #1953, #1954).

* A share generated by `across()` can now be named `.by` on SQLite and dtplyr
  inputs (#1892).

* On a dtplyr input, a join of differently named keys, a join of tables holding
  a `Date` or other classed column that is not a key, and a `mutate()` using
  parentheses, `^`, `%%` or `%/%` are now accepted. A join that pairs keys of
  different types is refused even when both tables also have a column of the
  same name and type; it could give a plan that lacked a column (#1769, #1770,
  #1792).

* On a dtplyr input, an integer `median()` now works beside `grouping_bit()` or
  `grouping_id()`, and beside `first()` or `last()` with a share (#1920,
  #1928). A nested verb can read the summary's `pick()` (#1974).
  `nest_with_margins()` and `nest_by_with_margins()` accept raw and complex
  columns in the nested data, and `nest_by_with_margins()` accepts raw and
  list-based keys such as `numeric_version` (#1879, #1883).

* On a dtplyr input with a column named `.BY`, `.SD` or `.GRP`, a share no longer
  fails with "use of NULL environment is defunct" beside a summary such as
  `with(list(a = 1), exists("z", envir = w) && TRUE)`, where `w` is an
  environment of yours (@M-Colley, #2165).

* On a dtplyr input, a share can now be taken from an `across()` whose `~` lambda
  is in parentheses, as in `across(v, (~ sum(.x)))` or
  `across(v, list(a = (~ sum(.x))))`, or is returned by a call in the `list()`,
  as in `list(a = identity(~ sum(.x)))`. Such a call failed (#2179, #2197).

* On a dtplyr input, a summary such as `max(.BY)` or `length(.BY)` no longer
  fails when `.BY` is a grouping column, and neither does one that reads a
  grouping column named `.SDall`, `.xSD` or `.iSD` in this way. `grouping_bit()`
  and `grouping_id()` now accept a grouping column named `.N`, `.I`, `.SD`,
  `.GRP` or `.NGRP` (#2147).

* On a dtplyr input with a grouping column named `.N`, `.I`, `.SD`, `.GRP` or
  `.NGRP`, a function given to `across()`, `if_any()` or `if_all()` outside a
  `list()`, or as the one entry of a `list()` with `.names`, can now read a
  variable of yours of that name, unless a share is taken from that `across()`:
  `across(v, function(x) paste(sum(x), .N))`, `across(v, times(.N))`, where
  `times()` returns a function, or
  `across(v, list(a = times(.N)), .names = "{.col}_a")`. Such a call failed.
  With a grouping column of any of those names, or named `.SDall`, `.BY`, `.xSD`
  or `.iSD`, a function that reads your variable can now also be given the
  column through `...`, as in
  `across(v, function(x, k) paste(sum(x), k, .BY), max(.BY))` (#2207).

* On a dtplyr input with a grouping column named `.N`, `.I`, `.SD`, `.GRP`,
  `.NGRP`, `.SDall`, `.BY`, `.xSD` or `.iSD`, a `~` lambda in parentheses or
  returned by a call can now read that column in `across()` as it reads another
  column: `across(v, (~ max(.data$.N)))` or
  `across(v, identity(~ paste(sum(.data$.x), max(.data$.BY))))`. Such a lambda
  failed, except in some calls, such as `across(v, (~ n_distinct(.data$.N)))`
  and `across(v, (~ max(.data$.BY)))`. In `across(v, (f))`, where `f` is such a
  lambda, it could also return a wrong value (#2207).

* A `NULL` written in a call no longer makes these fail: on a dtplyr input with
  a grouping column named `.N`, a summary `{ for (z in max(.N)) NULL; max(v) }`;
  on an Arrow input with a grouping column `g`, a summary
  `{ g <- NULL; max(v) }`; on a SQLite input with a grouping column named `TRUE`
  or `FALSE`, in any case, `coalesce(NULL, max(v))` in the summary, or
  `coalesce(NULL, v)` in a `mutate()` before or after the verb; and on a database
  input with a grouping column named `.env`, that `mutate()` before the verb
  (#2133).

* On an Arrow input, a dimension named `.data` can now precede another (#1916,
  #1917), and a summary of a query that `arrange()` sorts by a column Arrow
  cannot sort, such as a factor, returns (#2109). An aggregate can read a
  grouping column written `.data[["region"]]`, as in `max(.data[["region"]])`
  (#1969).

* On DuckDB and PostgreSQL, `grouping_bit()` and `grouping_id()` can now be
  piped into an aggregate with `%>%` (#2128). On every SQL input they can be
  the subject of `dplyr::case_match()` (#1973).

* On SQLite, a column named `TRUE` or `FALSE`, in any case, that the call does
  not use no longer fails a summary of an input built from a set operation, a
  join, `dplyr::distinct()` or `dplyr::slice_max()` (#1927, #1940, #1948,
  #1951, #1958, #2011).

* `dplyr::compute()` of a lazy SQLite result now works for a result with a
  column named `true` or `false` that is then joined, or on a connection holding
  a view that no longer resolves (#1882, #1893), and for columns whose names
  only resemble `rowid`, `oid` and `_rowid_` (#1856). A sorted SQLite result can
  be the second table of `dplyr::rows_append()` with `in_place = TRUE` (#1858).

* On DuckDB, a temporary macro of yours named `sum` no longer makes a share
  refused (#1877), and `dplyr::compute()` of a result with a column named `.env`
  accepts dbplyr's deprecated `cte` argument (#1777). On a database other than
  those with their own support, a sorted summary with a share and
  `.margin_label = NULL` no longer fails (#1768).

* On a dtplyr input, `sum({{ x }})` in a function of yours no longer signals the
  deprecation of `[[` on a quosure from rlang, so it no longer fails under
  `options(lifecycle_verbosity = "error")`. The same holds in an `across()` for
  a quosure that is its `.fns`, stands in a `list()` there or is an argument
  passed through `...`. The signal stays where the dtplyr translation itself
  reads the quosure, as in a `~` lambda that holds one, or in a `function` in a
  `list()` that takes a grouping column through `...` or that a share is taken
  from (#2200).

* On a dtplyr input, the refusal of a summary that reads a grouping column named
  `.N`, `.I`, `.SD`, `.SDall`, `.GRP`, `.NGRP`, `.BY`, `.xSD` or `.iSD` now names
  an unnamed `across()` as you wrote it, such as `across(v, ~paste0(.SD, "!"))`.
  It named the call the package had made of it (#2203).

## Minor improvements

* An expansion of a SQLite input with many columns is now built much faster
  (#1997).

* Errors now lead to the cause more often. An error raised by your own function
  in `.by` or `.grouping` reaches you (#1789, #1802); a missing column in a
  share's `across()` is the one named (#1804, #1828); a share that cannot select
  an `across()` output says how to write the `across()` (#1772, #1810, #1811);
  an option that reached `...` by splicing is described as such (#1852); a
  renamed `.by` column is named as the problem (#1840); a summary or an
  expansion of a frame that duckplyr refuses to materialize points to
  `duckplyr::as_tbl()` (#1869); a string that selects an earlier share gets the
  earlier-share error (#1832); and an error names the Margin verb or
  `dplyr::compute()` call that raised it (#1783, #1784, #1806).

* A grouped lazy input whose group is no longer the name of one of its columns
  now gives a marginplyr error that names the group instead of an internal one.
  A join on a database, dtplyr or Arrow input can leave such a group, as can
  `rename_with()` on a dtplyr input and `select()` on an Arrow input (#2108,
  #2131).

* On an Arrow input, a `struct` dimension with a string label, and a summary
  named like `.data` that Arrow cannot evaluate now give a marginplyr error
  instead of an internal or Arrow one (#1904, #1935, #1944). The warning that
  counts further grouping sets no longer counts one set twice (#1919).

* More calls are refused before any query is sent or any row is read: a
  malformed `grouping_bit()` or `grouping_id()` call and an absent column in a
  bare vector given to `.grouping` on DuckDB (#1785, #1929), a share on an Arrow
  input with `.check_margin_label = TRUE` (#1771), and, with
  `rlib_warning_verbosity = "quiet"`, a summary Arrow cannot evaluate (#1918).
  A dtplyr `mutate()` that overwrites a factor of a grouped input is refused by
  the Margin verb rather than when you collect (#1895).

* A Grouping specification injected into another with `!!` now prints as its
  constructor call (#1823).

* The help pages and the database guide no longer claim that a later
  `summarise()` or `count()` of a sorted lazy result always drops its order,
  that a join of a sorted Arrow result does (both can fail), that a lazy share
  source with several rows per group always fails, that every selection by name
  sends no query, that a subtotal always sorts next to its rows, that an sf
  geometry summary stays where it was written, or that `grouping_id()` is
  always refused in a later verb, where DuckDB answers with its own function
  (#1775, #1816, #1817, #1854, #1922, #1925, #2113).

# marginplyr 0.1.0

Initial CRAN release.

* Four Margin verbs produce detail rows, subtotals, and grand totals in one
  call: `summarize_with_margins()` (and its synonym
  `summarise_with_margins()`) summarizes every grouping set,
  `expand_with_margins()` emits one copy of each source row per grouping set,
  and `nest_with_margins()` and `nest_by_with_margins()` nest the rows behind
  every detail group, subtotal, and total.

* Grouping specifications describe the reporting levels: `rollup()` for a
  hierarchy, `cube()` for every combination, `grouping_sets()` and
  `grouping_set()` for an exact list, and `grouping_spec()` for the Cartesian
  product SQL forms from comma-separated items. Specifications nest, accept
  tidy-select expressions, and support composite dimensions and empty sets.
  `.grouping` takes one of these calls, and anything else, such as a bare
  column, a computed expression, or another package's `rollup()`, is refused
  with the spelling to write instead. A printed specification shows the
  constructor call it was written as.

* Columns in `.by`, or existing `group_by()` columns, stay fixed in every
  grouping set, so one call produces an independent report per partition.

* `grouping_bit()` and `grouping_id()`, the counterparts of SQL `GROUPING()`,
  identify which dimensions a row's grouping set removed, so a total never has
  to be recognized from its label or told apart from a source `NA` by
  guesswork. `.id` adds a Grouping set identifier to every Margin verb.

* `share_of_parent()` divides a summary by the same summary one `rollup()`
  level up, and `share_of_total()` divides it by the grand total, within each
  fixed `.by` partition. Where a SQL dialect converts other types to numbers,
  as SQLite does, a share is refused unless `.check_share_source = FALSE`
  vouches for its source summary.

* `inspect_grouping()` returns the resolved Grouping plan as a tibble without
  running a Margin operation, for checking what a specification asks for.

* `.margin_label` sets the display label of removed dimensions (`"Total"` by
  default, one label per dimension, or `NULL` for typed missing values, the
  only kind a list-column, matrix, or packed dimension accepts),
  `.margin_label_position` places that label in a factor's levels, and
  `.check_margin_label` refuses a label that collides with a source value, by
  default on local data and on a dtplyr step given to `nest_by_with_margins()`.
  `.sort` puts each subtotal next to the rows it summarizes, and
  `.duplicates` chooses whether repeated grouping sets are an error, dropped,
  or kept.

* Local data frames, dtplyr, dbplyr, and Arrow inputs are supported, and lazy
  inputs stay lazy, except that `nest_by_with_margins()` collects a dtplyr
  input to return a row-wise data frame. Most DuckDB and PostgreSQL summaries
  use native `GROUP BY GROUPING SETS`; other SQL backends, every row
  expansion, and the summaries listed under [Portable fallback
  SQL](https://sayuks.github.io/marginplyr/vignettes/database_backends.html#portable-fallback-sql)
  use a portable `UNION ALL` translation. The nesting verbs support local data
  frames and dtplyr.

* `last_sent_queries()`, with `options(marginplyr.audit_sql = TRUE)`, records
  the SQL a Margin verb prepares or sends.

* Every Margin verb and `inspect_grouping()` refuse a Grouping plan of more
  than 4,096 grouping sets, counted after `.duplicates` is applied, before a
  grouping set is computed. `options(marginplyr.max_grouping_sets = )` raises
  the limit or, with `Inf`, removes it.

* Every error marginplyr raises for a correctable call inherits the
  `"marginplyr_error"` class; see `?marginplyr_conditions`.

* Guides cover getting started, common reporting recipes, Grouping identity,
  completing absent keys, and database and lazy backends. `?margin_verbs`
  states once the rules every Margin verb shares.

* `retail_sales` is a small synthetic monthly sales data set used throughout
  the examples.
