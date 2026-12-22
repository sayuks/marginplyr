# marginplyr 0.1.0.9000

* `duckplyr::as_tbl()` now turns a duckplyr frame into an input the Margin
  verbs summarize in DuckDB, with DuckDB's own functions. A duckplyr frame
  itself is computed as local data (#1869).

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

* On a dtplyr input, a function in `across()` that takes a grouping column
  through `...`, or that computes the source of a share, now keeps the `.x` and
  `.` it writes itself, as in `\(x, k) sapply(x, \(.x) .x)`. They were read as
  the summarized column, which could return a wrong value. A `function` literal
  outside `list()` that takes a grouping column through `...` also reads a
  variable of the caller before a column of the same name, as native dtplyr
  does. A forwarded `first()` or `last()` of more than a grouping column, such
  as `across(v, paste0, first(list(g)))`, is now refused where it does not
  return one value per group (#2129).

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
