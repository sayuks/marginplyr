# a dtplyr key read refusal names the summary and the call

    Code
      dplyr::collect(query)
    Condition
      Error in `summarize_with_margins()`:
      ! Summary `x` reads a grouping column its grouping set holds and does not return one value per group.
      i Reduce the column to one value per group, as `first()` or `max()` does.

