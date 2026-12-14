#!/usr/bin/env Rscript
# How deep may what a caller hands a Margin summary be, beside what plain dplyr
# takes on the same local input? `design/agents/bug-hunt.md` says when to run
# it.
#
#   Rscript tools/hunt/depth-sweep.R LIBRARY
#
# LIBRARY is the private library holding the pinned build (step 1): the
# installed, byte-compiled package is the subject, because `pkgload` loads
# uncompiled closures, which use more stack per level and overflow sooner.
# Each axis grows one structure a walk in `R/` follows: a summary expression's
# nesting, a summary value's list nesting beside a share, and the parent chain
# of a caller's own error raised in a summary, through `across()`, in a
# computed `.by` and in a computed constructor argument. A probe runs in a
# child process, since a stack overflow can end one. A miss is a depth plain
# dplyr takes and the Margin verb does not.
args <- commandArgs(trailingOnly = TRUE)
script <- sub("^--file=", "",
              grep("^--file=", commandArgs(FALSE), value = TRUE))
axes <- list(
  expression = c(400L, 800L, 1600L, 2000L),
  value = c(2000L, 5000L, 50000L),
  condition = c(2000L, 5000L, 20000L),
  across_condition = c(2000L, 5000L, 20000L),
  selection_condition = c(2000L, 6000L, 20000L),
  constructor_condition = c(2000L, 6000L, 20000L)
)

# Each condition axis: the Margin verb's call and plain dplyr's reference, each
# raising the caller's error through `raise`. A constructor argument groups as
# `.by` does, so plain dplyr's reference for both is the computed `.by`.
condition_calls <- list(
  condition = list(
    margin = function(input, raise) {
      summarize_with_margins(input, t = raise(v), .grouping = rollup(g))
    },
    dplyr = function(input, raise) summarise(input, t = raise(v), .by = g)
  ),
  across_condition = list(
    margin = function(input, raise) {
      summarize_with_margins(input, across(v, raise), .grouping = rollup(g))
    },
    dplyr = function(input, raise) summarise(input, across(v, raise), .by = g)
  ),
  selection_condition = list(
    margin = function(input, raise) {
      summarize_with_margins(input, t = sum(v), .by = raise(g))
    },
    dplyr = function(input, raise) summarise(input, t = sum(v), .by = raise(g))
  ),
  constructor_condition = list(
    margin = function(input, raise) {
      summarize_with_margins(input, t = sum(v), .grouping = rollup(raise(g)))
    },
    dplyr = function(input, raise) summarise(input, t = sum(v), .by = raise(g))
  )
)
stopifnot(setequal(
  names(axes), c("expression", "value", names(condition_calls))
))

if (length(args) == 1L) {
  library_path <- normalizePath(args[[1L]], mustWork = TRUE)
  probe <- function(axis, depth, side) {
    out <- suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"),
      c(shQuote(script), shQuote(library_path), axis, depth, side),
      stdout = TRUE, stderr = FALSE, env = "LANGUAGE=en"
    ))
    answer <- grep("^answer: ", out, value = TRUE)
    if (length(answer)) {
      trimws(sub("^answer: ", "", answer[[1L]]))
    } else {
      "process ended"
    }
  }
  misses <- 0L
  for (axis in names(axes)) {
    for (depth in axes[[axis]]) {
      dplyr_answer <- probe(axis, depth, "dplyr")
      margin_answer <- probe(axis, depth, "margin")
      miss <- identical(dplyr_answer, "ok") && !identical(margin_answer, "ok")
      misses <- misses + miss
      cat(sprintf("%-20s %6d | dplyr: %-34s | Margin verb: %-34s%s\n", axis,
                  depth, dplyr_answer, margin_answer,
                  if (miss) " | MISS" else ""))
    }
  }
  cat(misses, "depths plain dplyr takes and the Margin verb does not\n")
  quit(status = 0L)
}

library(marginplyr, lib.loc = args[[1L]])
suppressMessages(library(dplyr))

# A caller's error under `depth` parents, and whether `cnd` still holds it.
chained <- function(depth) {
  cnd <- rlang::error_cnd("hunt_caller_error", message = "the caller's own")
  for (i in seq_len(depth)) {
    cnd <- rlang::error_cnd(message = "a layer", parent = cnd)
  }
  cnd
}
holds_caller_error <- function(cnd) {
  while (!is.null(cnd)) {
    if (inherits(cnd, "hunt_caller_error")) return(TRUE)
    cnd <- cnd$parent
  }
  FALSE
}

# One probe's answer: "ok" when the call returned the expected value, or
# raised the caller's own error on a condition axis; otherwise the class of
# what ended it. `margin_verb` chooses the Margin verb over plain dplyr.
depth_answer <- function(axis, depth, margin_verb) {
  input <- tibble(g = c("a", "a", "b"), v = c(1, 2, 4))
  if (identical(axis, "expression")) {
    wide <- as_tibble(c(list(g = c("a", "a", "b")), stats::setNames(
      rep(list(c(1, 2, 4)), depth + 1L), paste0("c", seq_len(depth + 1L))
    )))
    sum_of_columns <- Reduce(function(left, right) call("+", left, right),
                             rlang::syms(names(wide)[-1L]))
    # `g` is an NSE column name evaluated by the summary verb.
    # nolint start: object_usage_linter.
    result <- if (margin_verb) {
      summarize_with_margins(wide, t = sum(!!sum_of_columns),
                             .grouping = rollup(g))
    } else {
      summarise(wide, t = sum(!!sum_of_columns), .by = g)
    }
    # nolint end
    stopifnot(identical(result$t[1:2], c(3, 4) * (depth + 1L)))
    return("ok")
  }
  if (identical(axis, "value")) {
    deep <- Reduce(function(inner, i) list(inner), seq_len(depth), 1)
    # `v`, `s`, and `g` are NSE column names evaluated by the summary verb.
    # nolint start: object_usage_linter.
    result <- if (margin_verb) {
      summarize_with_margins(input, s = sum(v), sh = share_of_total(s),
                             k = list(deep), .grouping = rollup(g))
    } else {
      summarise(input, s = sum(v), k = list(deep), .by = g)
    }
    # nolint end
    stopifnot(identical(result$k[[1L]], deep))
    return("ok")
  }
  error <- chained(depth)
  raise <- function(x) stop(error)
  call <- condition_calls[[axis]][[if (margin_verb) "margin" else "dplyr"]]
  caught <- tryCatch({
    call(input, raise)
    NULL
  }, error = function(cnd) cnd)
  if (holds_caller_error(caught)) "ok" else class(caught)[[1L]]
}
answer <- tryCatch(
  depth_answer(args[[2L]], as.integer(args[[3L]]),
               identical(args[[4L]], "margin")),
  error = function(cnd) class(cnd)[[1L]]
)
cat("answer:", answer, "\n")
