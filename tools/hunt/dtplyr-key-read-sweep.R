#!/usr/bin/env Rscript
# Which reads of a held grouping key return more rows on a dtplyr step than
# native dtplyr makes?
# `design/agents/bug-hunt.md` says when to run it.
#
#   Rscript tools/hunt/dtplyr-key-read-sweep.R LIBRARY
#
# LIBRARY is the private library holding the pinned build (step 1). Each probe
# writes one read of the fixed key `g` in one position of a summary (the
# summary itself, an `across()` lambda, an entry of its `list()`, a function
# given the key through `...`), alone and pasted to an aggregate, under one
# grouping set and under two. ADR 0044's reference for a dtplyr step is native
# dtplyr at each grouping set's keys, so the oracle is the number of rows
# `summarise()` returns there, summed over the sets. A miss is a probe the
# Margin verb returns with another number of rows; a probe it refuses is the
# #1969 rule and is counted apart.
#
# Every probe is built from text: dtplyr resolves a name the summary leaves
# free against the global environment, so no probe leaves free a name this
# script binds there, and the frame's columns are not among those names.
sweep_arguments <- commandArgs(trailingOnly = TRUE)
.libPaths(c(sweep_arguments[[1L]], .libPaths()))
suppressMessages({
  library(marginplyr)
  library(dplyr)
  library(dtplyr)
})

# `%s` is the key as the position spells it.
key_reads <- c(
  bare = "%s",
  parenthesised = "(%s)",
  pronoun = ".data$g",
  paste0 = "paste0(%s, '!')",
  as.character = "as.character(%s)",
  identity = "identity(%s)",
  c = "c(%s)",
  rev = "rev(%s)",
  t = "t(%s)",
  rbind = "rbind(%s)",
  cbind = "cbind(%s)",
  matrix_row = "matrix(%s, nrow = 1)",
  array = "array(%s, c(1L, length(%s)))",
  list_first = "list(%s)[[1]]",
  first_list = "first(list(%s))",
  last_list = "last(list(%s))",
  first_t = "first(t(%s))",
  nth_list = "nth(list(%s), 1L)",
  first = "first(%s)",
  last = "last(%s)",
  max = "max(%s)",
  unique = "unique(%s)",
  n_distinct = "n_distinct(%s)"
)
# `%s` is the read; `%v` is the column the position hands the body.
bodies <- c(alone = "%s", pasted = "paste0(max(%v), %s)")
# `%b` is the body. The last position reaches the key only through `...`.
positions <- list(
  summary = list(text = "x = %b", column = "v", key = "g"),
  lambda = list(text = "across(v, ~ %b)", column = ".x", key = "g"),
  list_lambda = list(
    text = "across(v, list(a = ~ %b))", column = ".x", key = "g"
  ),
  function_literal = list(
    text = "across(v, function(value) %b)", column = "value", key = "g"
  ),
  list_function_literal = list(
    text = "across(v, list(a = function(value) %b))",
    column = "value", key = "g"
  ),
  dots = list(
    text = "across(v, function(value, key) %b, g)",
    column = "value", key = "key"
  )
)
grouping_sets <- list(
  one = list(tail = ".by = g", keys = list("g")),
  two = list(
    tail = ".by = g, .grouping = marginplyr::rollup(h)",
    keys = list(c("g", "h"), "g")
  )
)

probe_frame <- function() {
  data.frame(
    g = c("a", "a", "b"), h = c("p", "q", "p"), v = c(1, 2, 4)
  )
}
rows <- function(text) {
  tryCatch(
    suppressWarnings(nrow(as.data.frame(
      eval(parse(text = text), list(input = lazy_dt(probe_frame())))
    ))),
    error = function(cnd) {
      if (inherits(cnd, "marginplyr_key_read_cardinality_error")) {
        return("refused")
      }
      substr(gsub("\\s+", " ", conditionMessage(cnd)), 1L, 40L)
    }
  )
}
native_rows <- function(summary, keys) {
  counts <- lapply(keys, function(set) {
    rows(sprintf(
      "summarise(input, s = sum(v), %s, .by = c(%s))",
      summary, toString(set)
    ))
  })
  if (all(vapply(counts, is.integer, logical(1L)))) {
    return(sum(unlist(counts)))
  }
  Filter(Negate(is.integer), counts)[[1L]]
}

tally <- c(miss = 0L, refused = 0L)
for (read in names(key_reads)) {
  for (body in names(bodies)) {
    for (position in names(positions)) {
      spec <- positions[[position]]
      # A pronoun reads the column whatever the position names it.
      if (identical(read, "pronoun") && identical(position, "dots")) next
      key_read <- gsub("%s", spec$key, key_reads[[read]], fixed = TRUE)
      filled <- sub("%s", key_read, bodies[[body]], fixed = TRUE)
      filled <- sub("%v", spec$column, filled, fixed = TRUE)
      summary <- sub("%b", filled, spec$text, fixed = TRUE)
      for (sets in names(grouping_sets)) {
        set <- grouping_sets[[sets]]
        margin <- rows(sprintf(
          "summarize_with_margins(input, s = sum(v), %s, %s)",
          summary, set$tail
        ))
        native <- native_rows(summary, set$keys)
        miss <- is.integer(margin) && is.integer(native) && margin != native
        refused <- identical(margin, "refused") && is.integer(native)
        tally <- tally + c(miss, refused)
        cat(sprintf(
          "%-13s %-6s %-21s %-3s | native: %-40s | Margin verb: %-40s%s\n",
          read, body, position, sets, native, margin,
          if (miss) " | MISS" else ""
        ))
      }
    }
  }
}
cat(
  tally[["miss"]], "probes return another number of rows than native dtplyr;",
  tally[["refused"]], "are refused where native dtplyr returns\n"
)
