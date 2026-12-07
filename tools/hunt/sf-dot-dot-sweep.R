#!/usr/bin/env Rscript
# Does a dot-dot name on an sf input give the result an ordinary name gives?
# `design/agents/implement-spec.md` says when to run it.
#
#   Rscript tools/hunt/sf-dot-dot-sweep.R LIBRARY
#
# LIBRARY is the private library holding the build under test. The cases are
# `sf-dot-dot-probes.R`'s. The reference is each case's twin, the same call
# with ordinary names in the dot-dot names' places, with the dot-dot names put
# back into its column names, active geometry column and `sf::st_agr()` names.
# A miss is a case whose dot-dot call fails where its twin returns, or returns
# something not `identical()` to the twin; it names the parts that differ. A
# case whose twin fails is listed apart.
args <- commandArgs(trailingOnly = TRUE)
.libPaths(c(args[[1L]], .libPaths()))
Sys.setenv(LANGUAGE = "en")
suppressMessages(library(marginplyr))
probe_env <- new.env()
source(file.path("tools", "hunt", "sf-dot-dot-probes.R"), local = probe_env)

# `x` with each column `from` named `to`, in every place an sf frame names it.
substitute_names <- function(x, from, to) {
  swap <- function(names) {
    hit <- match(names, from)
    replace(names, !is.na(hit), to[hit[!is.na(hit)]])
  }
  names(x) <- swap(names(x))
  if (!is.null(attr(x, "sf_column"))) {
    attr(x, "sf_column") <- swap(attr(x, "sf_column"))
  }
  if (!is.null(attr(x, "agr"))) {
    names(attr(x, "agr")) <- swap(names(attr(x, "agr")))
  }
  x
}

# The parts of two results that differ.
differences <- function(x, y) {
  parts <- list(
    class = class, names = names,
    sf_column = function(x) attr(x, "sf_column"),
    agr = function(x) attr(x, "agr"),
    values = function(x) lapply(unclass(x), identity),
    attributes = function(x) attributes(x)[sort(names(attributes(x)))]
  )
  differ <- vapply(parts, function(part) !identical(part(x), part(y)), NA)
  toString(names(parts)[differ])
}

run <- function(case, names) {
  tryCatch(suppressWarnings(probe_env$run_case(case, names)),
           error = function(cnd) cnd)
}
first_line <- function(cnd) sub("\n.*", "", conditionMessage(cnd))

misses <- 0L
unmatched <- 0L
cases <- probe_env$cases
for (name in names(cases)) {
  case <- cases[[name]]
  twin <- run(case, case$twin)
  if (inherits(twin, "error")) {
    unmatched <- unmatched + 1L
    cat(sprintf("%-60s | twin fails: %s\n", name, first_line(twin)))
    next
  }
  result <- run(case, case$names)
  expected <- substitute_names(twin, case$twin, case$names)
  if (inherits(result, "error")) {
    misses <- misses + 1L
    cat(sprintf("%-60s | fails: %s | MISS\n", name, first_line(result)))
  } else if (!identical(result, expected)) {
    misses <- misses + 1L
    cat(sprintf("%-60s | %s [%s] differs in %s | MISS\n", name,
                class(result)[[1L]], toString(names(result)),
                differences(result, expected)))
  }
}
cat(length(cases), "cases,", misses, "misses,", unmatched,
    "with a failing twin\n")
