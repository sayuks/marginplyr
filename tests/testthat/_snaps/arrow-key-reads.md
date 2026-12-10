# an Arrow refusal of a pronoun key read names the caller's spelling

    Code
      summarize_with_margins(input, s = sum(v), x = .data[["k"]] - 1L, .by = k)
    Condition
      Error in `summarize_with_margins()`:
      ! Arrow cannot evaluate this summary, so Arrow would read the whole input to compute it:
      i `x = .data[["k"]] - 1L`.
      i Collect the Arrow input first, then call `summarize_with_margins()`.
      i Collection changes the default of `.check_margin_label` from `FALSE` to `TRUE`; set it explicitly when re-running this call.
      i Select the columns you need before collecting. Arrow reads every column of the input, including the ones a summary does not use.

