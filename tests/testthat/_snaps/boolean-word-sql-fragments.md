# a sql() fragment naming a Boolean-word column is refused

    Code
      summarize_with_margins(source, s = sum(dbplyr::sql("\"TRUE\"")), .grouping = rollup(
        g))
    Condition
      Error in `summarize_with_margins()`:
      ! A `sql()` fragment in a summary names `TRUE`, a SQLite column the summary reads through a derived table.
      i There SQLite reads the name as a Boolean literal or a string, not as the column.
      i Read the column outside `sql()`, as in `.data[["TRUE"]]`, or rename it before the Margin verb.

