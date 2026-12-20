#!/usr/bin/env Rscript
# Are an input's existing groups the fixed keys of every call, and still the
# input's groups afterwards?
# `design/agents/implement-spec.md` says when to run it.
#
#   Rscript tools/hunt/arrow-group-sweep.R LIBRARY [INPUT...]
#
# LIBRARY is the private library holding the build under test. The cases are
# `arrow-group-probes.R`'s, or those of the `inputs` each INPUT names. The
# reference is the same call on the local data frame of the case's own rows,
# with no groups and the groups written as `.by`, compared by value with each
# nested cell read as its row count. A miss is a case that
#
# - fails where the reference returns, or returns other rows (`result`);
# - returns something else when the call is repeated (`again`);
# - changes the input's `group_vars()` (`groups`);
# - is an Arrow input that lacks a grouping column, and is not refused by a
#   `marginplyr_error` naming it, or, for one of `refused_calls`, is not
#   refused at all (`dropped`).
#
# Four refusals stand for `result` and `dropped` and are counted apart: a
# nesting verb's of an input that is neither a data frame nor a dtplyr step, a
# Margin verb's of an Arrow reader, any verb's of a dtplyr step whose column
# metadata it cannot read, and any verb's of a predicate on an SQL input that
# answers none. A case whose input the backend cannot build is counted apart
# too, as is each call whose reference fails. `again` and `groups` hold of
# every case that is built.
args <- commandArgs(trailingOnly = TRUE)
.libPaths(c(args[[1L]], .libPaths()))
Sys.setenv(LANGUAGE = "en")
suppressMessages(library(marginplyr))
probe_env <- new.env()
source(file.path("tools", "hunt", "arrow-group-probes.R"), local = probe_env)

comparable <- function(x) {
  if (inherits(x, "error")) {
    return(x)
  }
  x <- lapply(x, function(column) {
    if (inherits(column, "sfc")) {
      return(sf::st_as_text(column))
    }
    if (is.list(column)) {
      cells <- vapply(column, is.data.frame, NA)
      return(if (all(cells)) vapply(column, nrow, 1L) else column)
    }
    if (is.numeric(column)) as.double(column) else as.vector(column)
  })
  sorted <- as.data.frame(x[order(names(x))], check.names = FALSE)
  plain <- !vapply(sorted, is.list, NA)
  sorted <- sorted[do.call(order, unname(as.list(sorted[plain]))), ,
                   drop = FALSE]
  rownames(sorted) <- NULL
  sorted
}
reference <- function(case) {
  x <- case$make()
  keys <- dplyr::group_vars(x)
  rows <- dplyr::ungroup(dplyr::collect(x))
  if (!inherits(rows, "sf")) {
    rows <- dplyr::as_tibble(as.data.frame(rows))
  }
  probe_env$attempt(probe_env$sorted(
    case$call(rows, .by = dplyr::all_of(keys))
  ))
}
other_refusal <- function(case, input, cnd) {
  (startsWith(case$name, "nest") &&
     !inherits(input, c("data.frame", "dtplyr_step"))) ||
    (case$input == "reader_query" && !startsWith(case$name, "inspect")) ||
    (inherits(input, "dtplyr_step") &&
       grepl("determine column metadata", conditionMessage(cnd))) ||
    (inherits(input, "tbl_sql") &&
       grepl("select with a predicate", conditionMessage(cnd)))
}
grouping_backend <- utils::getFromNamespace("grouping_backend", "marginplyr")
first_line <- function(cnd) sub("\n.*", "", conditionMessage(cnd))

tally <- new.env()
tally$counts <- c(
  cases = 0L, result = 0L, again = 0L, groups = 0L, dropped = 0L,
  other_refusals = 0L, unbuilt = 0L, reference_fails = 0L
)
bump <- function(name) {
  tally$counts[[name]] <- tally$counts[[name]] + 1L
}
miss <- function(name, rule, detail) {
  bump(rule)
  cat(sprintf("%-55s | %s: %s | MISS\n", name, rule, detail))
}
kinds <- character()
for (name in names(probe_env$cases)) {
  case <- probe_env$cases[[name]]
  if (length(args) > 1L && !case$input %in% args[-1L]) {
    next
  }
  bump("cases")
  input <- suppressWarnings(probe_env$attempt(case$make()))
  state <- suppressWarnings(probe_env$attempt(probe_env$run_case(case)))
  if (inherits(input, "error") || inherits(state, "error")) {
    bump("unbuilt")
    next
  }
  is_arrow <- inherits(
    input, c("arrow_dplyr_query", "ArrowTabular", "Dataset",
             "RecordBatchReader")
  )
  if (!inherits(input, "RecordBatchReader")) {
    kinds <- union(kinds, grouping_backend(input)$kind)
  }
  if (!all(vapply(state$after, identical, NA, state$before))) {
    miss(name, "groups", paste0(
      "(", toString(state$before), ") became (", toString(state$after[[1L]]),
      ")"
    ))
  }
  first <- state$first
  if (!identical(first, state$again) &&
        !(inherits(first, "error") && inherits(state$again, "error") &&
            identical(first_line(first), first_line(state$again)))) {
    miss(name, "again", "the repeated call differs")
  }
  if (inherits(first, "marginplyr_error") &&
        other_refusal(case, input, first)) {
    bump("other_refusals")
    next
  }
  dropped <- if (is_arrow) setdiff(state$before, names(input))
  if (length(dropped) > 0L) {
    if (case$name %in% names(probe_env$refused_calls)) {
      if (!inherits(first, "error")) {
        miss(name, "dropped", "returned")
      }
    } else if (!inherits(first, "marginplyr_error") ||
                 !all(vapply(paste0("`", dropped, "`"), grepl, NA,
                             conditionMessage(first), fixed = TRUE))) {
      miss(name, "dropped", if (inherits(first, "error")) {
        first_line(first)
      } else {
        "returned"
      })
    }
    next
  }
  expected <- suppressWarnings(reference(case))
  if (inherits(expected, "error")) {
    bump("reference_fails")
  } else if (inherits(first, "error")) {
    miss(name, "result", first_line(first))
  } else if (!isTRUE(all.equal(comparable(first), comparable(expected)))) {
    miss(name, "result", "other rows than the reference")
  }
}
cat(paste(tally$counts, names(tally$counts), collapse = ", "), "\n", sep = "")
cat("backend kinds:", toString(sort(kinds)), "\n")
cat("postgres answered:", probe_env$context[["postgres"]], "\n")
