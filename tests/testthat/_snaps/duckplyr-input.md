# a dd$ summary of a duckplyr frame points at as_tbl()

    Code
      summarize_with_margins(frame, sv = sum(v), w = dplyr::across(v, ~ dd$max(.x)),
      .grouping = rollup(g))
    Condition
      Error in `summarize_with_margins()`:
      ! Can't call `dd$max()` in a summary of a duckplyr frame.
      i A Margin verb summarizes a duckplyr frame in R, where `dd` is not bound.
      i Convert the input with `duckplyr::as_tbl()` first and call `max()` without `dd$`, so DuckDB evaluates it.

---

    Code
      summarize_with_margins(frame, sv = sum(v), w = dplyr::across(v, ~ dd$max(.x)),
      .grouping = rollup(g))
    Condition
      Error in `summarize_with_margins()`:
      ! Can't call `dd$max()` in a summary of a duckplyr frame.
      i A Margin verb summarizes a duckplyr frame in R, where `dd` is not bound.
      i Convert the input with `duckplyr::as_tbl()` first and call `max()` without `dd$`, so DuckDB evaluates it.

