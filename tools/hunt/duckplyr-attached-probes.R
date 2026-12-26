# Does `duckplyr::methods_overwrite()` change what a Margin verb or
# `inspect_grouping()` returns when a dplyr verb the caller writes sits in an
# argument other than `.data` (#2152)?
# A probe stops where the call's result differs from the one before it.
suppressMessages(library(dplyr))
Sys.setenv(DUCKPLYR_FALLBACK_COLLECT = "0", DUCKPLYR_FALLBACK_AUTOUPLOAD = "0")
options(duckdb.home = file.path(tempdir(), "duckplyr-home"))

rows <- data.frame(g = c("a", "a", "b"), h = c("x", "y", "x"), v = 1:3)
inputs <- list(
  data_frame = rows, tibble = tibble::as_tibble(rows),
  duckplyr = duckplyr::as_duckdb_tibble(rows)
)
# `TRUE` under dplyr's method and `NA` under duckplyr's.
any_true <- function() {
  # `l` is a column of the frame.
  # nolint next: object_usage_linter.
  summarise(data.frame(l = c(TRUE, NA)), a = any(l))$a
}
key <- function() if (isTRUE(any_true())) "h" else "v"
calls <- list(
  summary_verb = function(x) {
    summarize_with_margins(x, a = any_true(), .grouping = rollup(g))
  },
  summary_injected = function(x) {
    summarize_with_margins(x, a = !!any_true(), .grouping = rollup(g))
  },
  summarize_by_injected = function(x) {
    summarize_with_margins(x, n = n(), .by = !!key(), .grouping = rollup(g))
  },
  expand_by_injected = function(x) {
    expand_with_margins(x, .by = !!key(), .grouping = rollup(g))
  },
  nest_by_injected = function(x) {
    nest_with_margins(x, .by = !!key(), .grouping = rollup(g))
  },
  nest_by_by_injected = function(x) {
    nest_by_with_margins(x, .by = !!key(), .grouping = rollup(g))
  },
  inspect_by_injected = function(x) {
    inspect_grouping(x, .by = !!key(), .grouping = rollup(g))
  }
)
verbs <- list(
  summarize = function(...) summarize_with_margins(..., n = n()),
  expand = expand_with_margins, nest = nest_with_margins,
  nest_by = nest_by_with_margins
)
for (verb in names(verbs)) {
  local({
    run <- verbs[[verb]]
    calls[[paste0(verb, "_label")]] <<- function(x) {
      run(x, .grouping = rollup(g), .margin_label = as.character(any_true()))
    }
  })
}

probes <- list()
for (call in names(calls)) {
  for (input in names(inputs)) {
    probes[[paste(call, input)]] <- local({
      run <- calls[[call]]
      frame <- inputs[[input]]
      function() {
        before <- run(frame)
        on.exit(suppressMessages(duckplyr::methods_restore()))
        suppressMessages(duckplyr::methods_overwrite())
        after <- run(frame)
        if (!identical(after, before)) stop("differs with duckplyr attached")
        after
      }
    })
  }
}
