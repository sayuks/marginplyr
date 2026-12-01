#!/usr/bin/env Rscript
# Which column classes do the nesting verbs refuse on a dtplyr step where the
# reference ADR 0044 names for each verb takes them?
# `design/agents/bug-hunt.md` says when to run it.
#
#   Rscript tools/hunt/dtplyr-nest-sweep.R LIBRARY
#
# LIBRARY is the private library holding the pinned build (step 1). Each probe
# puts one class in one role (a payload column, a fixed `.by` key, a Margin
# dimension) under one grouping set and under two. The reference for
# `nest_by_with_margins()` collects first, so it is the same call on the
# collected frame. The reference for `nest_with_margins()` nests each grouping
# set on the step, so it is the call on the collected frame together with
# native `tidyr::nest()` on the step at each set's keys. A miss is a probe the
# Margin verb fails on the step and its reference takes.
args <- commandArgs(trailingOnly = TRUE)
.libPaths(c(args[[1L]], .libPaths()))
suppressMessages({
  library(marginplyr)
  library(dplyr)
  library(dtplyr)
})

# Three values per class, the first and the last equal, so a key has two groups.
optional <- function(package, value) {
  if (nzchar(system.file(package = package))) value()
}
classes <- Filter(Negate(is.null), list(
  integer = c(1L, 2L, 1L),
  double = c(1.5, 2.5, 1.5),
  character = c("p", "q", "p"),
  logical = c(TRUE, FALSE, TRUE),
  factor = factor(c("p", "q", "p")),
  ordered = factor(c("p", "q", "p"), ordered = TRUE),
  Date = as.Date(c("2026-01-01", "2026-01-02", "2026-01-01")),
  POSIXct = as.POSIXct(c(0, 3600, 0), origin = "1970-01-01", tz = "UTC"),
  difftime = as.difftime(c(1, 2, 1), units = "hours"),
  complex = complex(real = c(1, 2, 1)),
  raw = as.raw(c(1L, 2L, 1L)),
  list = list(1, 2, 1),
  numeric_version = numeric_version(c("1.0", "2.0", "1.0")),
  ITime = data.table::as.ITime(c("01:00:00", "02:00:00", "01:00:00")),
  integer64 = optional("bit64", function() bit64::as.integer64(c(1, 2, 1))),
  hms = optional("hms", function() hms::hms(c(60, 120, 60))),
  blob = optional("blob", function() {
    blob::blob(as.raw(1L), as.raw(2L), as.raw(1L))
  }),
  haven_labelled = optional("haven", function() {
    haven::labelled(c(1, 2, 1), c(low = 1, high = 2))
  })
))

frame <- function(value) {
  out <- data.frame(g = c("a", "b", "a"), v = c(1.5, 2.5, 3.5))
  out$z <- value
  out
}
# The Margin call for a role and a number of grouping sets, and the keys of
# each grouping set the call has.
calls <- list(
  payload = list(
    one = function(verb, input) verb(input, .by = g),
    two = function(verb, input) verb(input, .grouping = marginplyr::rollup(g)),
    keys = list(one = list("g"), two = list("g", character()))
  ),
  key = list(
    one = function(verb, input) verb(input, .by = z),
    two = function(verb, input) {
      verb(input, .by = z, .grouping = marginplyr::rollup(g))
    },
    keys = list(one = list("z"), two = list(c("z", "g"), "z"))
  ),
  dimension = list(
    one = function(verb, input) {
      verb(input, .grouping = marginplyr::grouping_set(z))
    },
    two = function(verb, input) verb(input, .grouping = marginplyr::rollup(z)),
    keys = list(one = list("z"), two = list("z", character()))
  )
)
takes <- function(expr) {
  tryCatch({
    force(expr)
    "ok"
  }, error = function(cnd) {
    substr(gsub("\\s+", " ", conditionMessage(cnd)), 1L, 60L)
  })
}
native_nest <- function(step, keys) {
  if (length(keys)) {
    collect(tidyr::nest(step, data = -all_of(keys)))
  } else {
    collect(tidyr::nest(step, data = everything()))
  }
}
verbs <- list(
  nest_with_margins = function(...) collect(nest_with_margins(...)),
  nest_by_with_margins = nest_by_with_margins
)

misses <- 0L
for (class in names(classes)) {
  local_frame <- frame(classes[[class]])
  for (role in names(calls)) {
    for (sets in c("one", "two")) {
      for (verb in names(verbs)) {
        call <- calls[[role]][[sets]]
        margin <- takes(call(verbs[[verb]], lazy_dt(local_frame)))
        reference <- takes(call(verbs[[verb]], local_frame))
        if (identical(verb, "nest_with_margins")) {
          for (keys in calls[[role]]$keys[[sets]]) {
            native <- takes(native_nest(lazy_dt(local_frame), keys))
            if (!identical(native, "ok")) reference <- native
          }
        }
        miss <- !identical(margin, "ok") && identical(reference, "ok")
        misses <- misses + miss
        cat(sprintf(
          "%-15s %-9s %-3s %-20s | reference: %-60s | Margin verb: %-60s%s\n",
          class, role, sets, verb, reference, margin, if (miss) " | MISS" else ""
        ))
      }
    }
  }
}
cat(misses, "probes the reference takes and the Margin verb does not\n")
