#!/usr/bin/env Rscript
# Does a combined sf result put its columns where native combination does?
# `design/agents/implement-spec.md` says when to run it.
#
#   Rscript tools/hunt/sf-native-order-sweep.R LIBRARY
#
# LIBRARY is the private library holding the build under test. The cases are
# `sf-geometry-order-probes.R`'s, less its dot-dot ones. The native reference
# is each grouping set's `summarise(.by = )`, or its `mutate(.by = )` for an
# expansion, combined by `dplyr::bind_rows()` in plan order. A miss is a case
# whose columns, after the leading `.by` keys, dimensions and `.id`, are not
# in native's order, or whose call fails.
args <- commandArgs(trailingOnly = TRUE)
.libPaths(c(args[[1L]], .libPaths()))
Sys.setenv(LANGUAGE = "en")
suppressMessages(library(marginplyr))
probe_env <- new.env()
source(file.path("tools", "hunt", "sf-geometry-order-probes.R"),
       local = probe_env)

native <- function(case) {
  sets <- lapply(case$grouping[[2L]], function(set) {
    keys <- c(case$by, set)
    if (case$verb == "expand_with_margins") {
      dplyr::mutate(case$data, .by = dplyr::all_of(keys))
    } else {
      dplyr::summarise(case$data, !!!case$dots, .by = dplyr::all_of(keys))
    }
  })
  if (length(sets) == 1L) sets[[1L]] else dplyr::bind_rows(sets)
}

misses <- 0L
cases <- Filter(function(case) !case$dot_dot, probe_env$cases)
for (name in names(cases)) {
  case <- cases[[name]]
  leading <- c(case$by, unique(unlist(case$grouping[[2L]])), case$id$.id)
  expected <- setdiff(names(native(case)), leading)
  result <- tryCatch(
    suppressWarnings(probe_env$run_case(case)),
    error = function(cnd) cnd
  )
  if (inherits(result, "error")) {
    misses <- misses + 1L
    cat(sprintf("%-70s | fails: %s | MISS\n", name,
                sub("\n.*", "", conditionMessage(result))))
    next
  }
  actual <- setdiff(names(result), leading)
  if (!identical(actual, expected)) {
    misses <- misses + 1L
    cat(sprintf("%-70s | %s, native %s | MISS\n", name,
                toString(actual), toString(expected)))
  }
}
cat(length(cases), "cases,", misses, "misses\n")
