# marginplyr 0.1.0.9000

## New features

* `duckplyr::as_tbl()` now turns a duckplyr frame into an input the Margin
  verbs summarize in DuckDB, with DuckDB's own functions. A duckplyr frame
  itself is computed as local data (#1869).

## Calls that are now refused

* A geometry (`sfc`) dimension of a local or dtplyr input now refuses a string
  `.margin_label`, and takes `NULL` only when every grouping set holds it
  (#1949, #2005).

* On a dtplyr input, a summary that reads a grouping column outside an
  aggregate, such as `paste0(region, "!")`, is now refused where the grouping
  set holds the column, unless it returns one value per group. It returned one
  row per input row. On an Arrow input, such a read written
  `.data[["region"]]` is refused; it returned `NA`. Reduce the column first, as in
  `paste0(max(region), "!")` or `max(.data[["region"]])` (#1969, #2118, #2134,
  #2178).

* On a dtplyr input, an integer `median()` beside a summary that reads a
  grouping column inside an aggregate, such as `max(region)`, now fails with
  data.table's type error when some groups have an odd and others an even number
  of rows, as `dplyr::summarise()` does. Converting the column with
  `as.double()` avoids it (#1969).

* `dplyr::group_indices()` with no argument is now refused in a summary, as
  `dplyr::cur_group_id()` is. On a local input it returned 1 in the Grand total
  row (#1968).

* On DuckDB, more inputs are refused because reading their column types could
  read their source rows or run a macro you defined: more spellings of a CSV
  reader with auto-detection, `read_single_csv_file()` among them, a `.geojson`
  file, `json_execute_serialized_sql()`, a `SHOW`, `DESCRIBE` or `SUMMARIZE`
  statement while the database holds a macro of yours, and an unquoted call to a
  macro with a name such as `by` or `mé`. Call `dplyr::compute()` first. So is any
  input while a macro of yours has the name of an operator or of a function DuckDB
  calls for other syntax, such as `count_star`. Call `dplyr::collect()` first, or
  drop the macro (#1776, #1779, #1780, #1812, #1813, #1814, #1818, #1834, #1835,
  #1836, #1843).

* A summary of a duckplyr frame that calls DuckDB as `dd$sum(v)` is now refused
  with a pointer to `duckplyr::as_tbl()` (#1869).

* On a SQL input, a summary that calls a function or macro of your own database
  with more than one argument now fails when it is named `distinct_prepare`,
  `filter_out`, `group_by_prepare`, `group_nest`, `group_split`, `nest_by`,
  `pull`, `sample_frac`, `sample_n`, `top_frac`, `top_n`, `uncount`, `ungroup`
  or `unnest_legacy`, or as one of dplyr's scoped verbs (`?dplyr::scoped`), such
  as `mutate_at`, because the call is read as that verb. So does a SQL function
  named `unnest` with a second argument, such as
  `unnest(list(v), sql("max_depth := 1"))` on DuckDB. Write the whole call in
  `sql()`, as in `sql("top_n(max(v), 1)")` (#1819, #1965, #2222, #2225).

* Some forms that the documentation does not run are now refused, where 0.1.0
  could return a wrong value or native dplyr fails:

    * on a SQL input, a qualified function in parentheses that reads a column,
      such as `(base::sum)(v)`, and on a SQL or dtplyr input, `(dplyr::n)()` or a
      selection helper in parentheses, such as `(if_any)(v)`. Write them without
      the parentheses (#2021, #2091).

    * on a local input, a summary that reaches an earlier share through a call
      such as `do.call()` or `glue::glue()`. Use a following `dplyr::mutate()`.
      So is a share whose source reaches an earlier summary through such a call,
      reads a column of an earlier unnamed data-frame summary, or reads the
      earlier summary after removing a local of its name with `rlang::zap()`.
      Write the source over the input's columns (#1774, #1807, #1808, #1820,
      #1821, #1822, #1824, #1825, #1829, #1830, #1831, #1845).

    * `across()`, `if_any()`, `if_all()` and `c_across()` in an argument, other
      than the input, of a nested `tidyr::expand()` or `tidyr::complete()`, or in
      one that `dplyr::with_groups()` or `dplyr::group_modify()` passes to its
      function. Name the columns there (#1967, #1984, #1987).

    * on a dtplyr input, an `across()` whose `.names` gives an empty name, or that
      passes on several values per group of a grouping column, as
      `first(list(region))` does, and does not return one value per group. Give a
      name, or pass one value, such as `first(region)` (#2119, #2129).

    * on SQLite, a `sql()` fragment that names a column called `TRUE` or
      `FALSE`, in any case, when no grouping set holds the column. Rename it
      before the Margin verb (#1971).

## Changed results

* On a dtplyr input, a dplyr or tidyr verb nested in a summary, and `.SD`, `.BY`
  or a `.` that stands for the group's data, are covered only in calls that the
  documentation runs, and it runs none. Such a call can fail, or give another
  value than in 0.1.0 or in `dplyr::summarise()` with no error. Write the summary
  over the columns instead: `sum(x > 1 & region == "East", na.rm = TRUE)` for
  `nrow(filter(filter(.SD, x > 1), region == "East"))` (#2148, #2157, #2192,
  #2196, #2219, #2229).

* On a dtplyr input, a function literal given to `across()`, as in `across(v,
  \(x) weighted.mean(x, w))`, now reads only what is defined where you make the
  call when a share is taken from that `across()`, as it does in
  `dplyr::summarise()`. Where no `w` is defined there, the call now fails, even
  if the input has a column `w`. To read the column, write a lambda: `across(v,
  ~ weighted.mean(.x, w))`. The literal also keeps the `.x` and `.` it writes
  itself, as in `\(x) sum(sapply(x, \(.x) .x * 2))`. They were read as the
  summarized column, which could return a wrong value (#2129, #2141).

* On a dtplyr input, other forms of `across()` that the documentation does not run
  can also return another value than in 0.1.0, or fail: one that passes an
  argument through `...`, and one whose function is written in a `list()`,
  returned by a call, in parentheses or as a two-sided formula. Write the summary
  of each column instead, as in `v = weighted.mean(v, w)` (#2116, #2129, #2141,
  #2179, #2200, #2201, #2207).

* A summary now leaves the selections written inside more nested verbs, such as
  `dplyr::filter_out()` and `dplyr::nest_by()`, to those verbs.
  `if_any(everything(), ...)` there selected from the outer input, so a count
  could be wrong (#1819, #1827, #1965, #1966). On a local input, an unnamed
  `tibble()` or `data.frame()` summary that holds `c_across()`, `if_any()`,
  `if_all()`, a nested `across()`, `grouping_bit()` or `grouping_id()` is now
  named after the expression you wrote (#1972, #2013, #2110).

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

* On a SQL input, a summary that reads a grouping column outside an aggregate,
  such as `year + 1L`, now has the same result whichever query marginplyr
  writes: the group's value, or `NA` where the grouping set omits the column.
  The query with one branch per grouping set failed on DuckDB and PostgreSQL,
  and on SQLite it gave the Grand total row the value of one input row (#1930).

* On DuckDB and PostgreSQL, `grouping_bit()` and `grouping_id()` now have their
  value where dbplyr used the text of their SQL in its place.
  `c(grouping_bit(g))` was the text `GROUPING(g)`, and on PostgreSQL
  `round(sum(v), grouping_bit(g))` was `NA`. Such a summary, or one that pipes a
  helper into a function such as `max()` or DuckDB's `hex()`, now reads its
  input once per grouping set, and a `sql()` fragment in it that reads a
  grouping column outside an aggregate fails in the database. Read that column
  outside `sql()`, as in `toupper(region)` (#2120, #2128). A `grouping_id()` of
  two or more columns pasted into text no longer has a decimal, as in `"a0.0"`
  (#2126).

* On DuckDB and PostgreSQL, a `sql()` fragment holding a window clause, such as
  `sql("SUM(v) / SUM(SUM(v)) OVER ()")`, now runs within each grouping set. It
  ran over the rows of every grouping set. Such a call reads its input once per
  grouping set, and another `sql()` fragment in such a call that reads a
  grouping column outside an aggregate now fails in the database. Read that
  column outside `sql()`, as in `toupper(region)` (#1976). On DuckDB, a summary
  with a share now keeps the input's `dbplyr::window_order()` (#1791), and on a
  SQL input `dbplyr::window_frame()` is kept with that order and dropped without
  it (#1815). On a SQL input, a qualified function in parentheses that reads no
  column now has its value from R, as in `dplyr::summarise()`:
  `(base::as.integer)(2.7)` on DuckDB and `(base::round)(2.5)` on SQLite are 2,
  and were 3 (#2021).

* On SQLite, an unsorted lazy result is now one operand of a later `union()`,
  `intersect()` or `setdiff()`. `setdiff(x, result)` could return rows of
  `result` (#1853).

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
  `NA` for one (#1950). A result with a geometry summary and a summary named like
  `..1` is now sf, where it was a plain tibble (#1939).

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

## Fixed errors

* On a local input, a summary that binds a value written with an empty argument
  through `rlang::env_bind()`, `env_bind_active()`, `env_poke()`,
  `local_bindings()` or `with_bindings()`, such as
  `rlang::env_bind(env, y = m[, 1])`, no longer fails with `argument "part" is
  missing`. Neither does one with a trailing comma in a call to any of these
  but `env_poke()`, such as `rlang::env_bind(env, y = 1, )` (@M-Colley, #2170).

* On a dtplyr input with a column named `.BY`, `.SD` or `.GRP`, a share no longer
  fails with "use of NULL environment is defunct" beside a summary such as
  `with(list(a = 1), exists("z", envir = w) && TRUE)`, where `w` is an
  environment of yours (@M-Colley, #2165).

* A share can now select the output of an `across()` written after another
  summary when the `across()` reads an argument already evaluated or a function
  or constant of a package. Whether it could depended on what the session had
  run before (#1773, #1793, #1809).

* A summary can now refer to an earlier summary that has the name of a variable
  holding a Grouping specification (#1778).

* A Margin verb no longer evaluates an argument of your function that has the
  name of a selected column (#1803).

* `.duplicates = "drop"` now works with column names outside ASCII that carry no
  encoding mark (#1859). On a local or Arrow input, `grouping_bit()` and
  `grouping_id()` now work for a column whose name the session's encoding cannot
  represent (#1855).

* Summaries that add hundreds of columns in one expression, and errors with a
  chain of thousands of parents, no longer overflow the stack (#1860).

* An sf input now works in a summary with no geometry output, with a set
  precision, with two geometry columns in `.by`, and with a typed-missing label
  beside a geometry every grouping set holds (#1891, #1892, #1924, #1939, #1952,
  #1953, #1954).

* On a dtplyr input, a join of differently named keys, a join of tables holding
  a `Date` or other classed column that is not a key, and a `mutate()` using
  parentheses, `^`, `%%` or `%/%` are now accepted. A join that pairs keys of
  different types is refused even when both tables also have a column of the
  same name and type; it could give a plan that lacked a column (#1769, #1770,
  #1792).

* On a dtplyr input, an integer `median()` now works beside `grouping_bit()` or
  `grouping_id()`, and beside `first()` or `last()` with a share (#1920, #1928).
  `nest_with_margins()` and `nest_by_with_margins()` accept raw and complex
  columns in the nested data, and `nest_by_with_margins()` accepts raw and
  list-based keys such as `numeric_version` (#1879, #1883).

* On an Arrow input, a summary of a query that `arrange()` sorts by a column Arrow
  cannot sort, such as a factor, returns (#2109). An aggregate can read a
  grouping column written `.data[["region"]]`, as in `max(.data[["region"]])`
  (#1969).

* On a SQL input, `grouping_bit()` and `grouping_id()` can now be the subject of
  `dplyr::case_match()` (#1973).

* On a database other than those with their own support, a sorted summary with a
  share and `.margin_label = NULL` no longer fails (#1768).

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

* On an Arrow input, a `struct` dimension with a string label now gives a
  marginplyr error instead of an internal one (#1904, #1935). The warning that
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

* The help pages and the database guide correct statements that did not always
  hold. They now say, for example, when a later verb on a sorted lazy result
  fails rather than dropping its order, when a subtotal can stand apart from its
  rows, and when DuckDB answers `grouping_id()` in a later verb with its own
  function (#1775, #1816, #1817, #1854, #1922, #1925, #2113).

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
