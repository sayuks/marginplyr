#!/usr/bin/env Rscript
# Does one build return what another returns, probe for probe? The base is
# usually the merge-base with `main` and the head a branch under review.
# `design/agents/implement-spec.md` and `design/agents/triage.md` say when to
# run it.
#
#   Rscript tools/hunt/regression-sweep.R run LIBRARY PROBES OUT
#   Rscript tools/hunt/regression-sweep.R compare BASE HEAD
#
# `run` loads marginplyr from the private library LIBRARY, sources the R file
# PROBES, which leaves `probes`, a named list of functions of no arguments, and
# saves each one's value, or its error's class and first line, to the RDS file
# OUT. `compare` reads two such files, BASE then HEAD. A miss is a probe BASE
# returns and HEAD fails, or returns not `identical()`. A probe BASE fails and
# HEAD returns is a repair, listed and counted apart, for the reader to match
# against the change's Acceptance. A probe collects what it returns: `run`
# stops on a `tbl_lazy` or a `dtplyr_step`, whose fields differ between two
# runs of one build.
args <- commandArgs(trailingOnly = TRUE)

if (identical(args[[1L]], "run")) {
  out <- args[[4L]]
  .libPaths(c(args[[2L]], .libPaths()))
  options(duckdb.home = file.path(tempdir(), "duckdb"))
  Sys.setenv(LANGUAGE = "en")
  suppressMessages(library(marginplyr))
  # The probe file defines its own names, so it runs in an environment of
  # its own.
  probe_env <- new.env()
  source(args[[3L]], local = probe_env)
  outcomes <- lapply(probe_env$probes, function(probe) {
    tryCatch(suppressWarnings(probe()), error = function(cnd) {
      structure(
        list(class = class(cnd),
             message = sub("\n.*", "", conditionMessage(cnd))),
        class = "sweep_error"
      )
    })
  })
  lazy <- vapply(outcomes, inherits, NA, c("tbl_lazy", "dtplyr_step"))
  if (any(lazy)) {
    stop("These probes return a lazy value; collect it in the probe: ",
         paste(names(outcomes)[lazy], collapse = ", "), call. = FALSE)
  }
  saveRDS(outcomes, out)
  cat(length(outcomes), "probes,",
      sum(vapply(outcomes, inherits, NA, "sweep_error")), "errors\n")
} else if (identical(args[[1L]], "compare")) {
  base <- readRDS(args[[2L]])
  head <- readRDS(args[[3L]])
  if (!identical(sort(names(base)), sort(names(head)))) {
    stop("BASE and HEAD ran different probes.", call. = FALSE)
  }
  misses <- 0L
  repairs <- 0L
  for (name in names(base)) {
    base_failed <- inherits(base[[name]], "sweep_error")
    head_failed <- inherits(head[[name]], "sweep_error")
    if (base_failed && !head_failed) {
      repairs <- repairs + 1L
      cat(sprintf("%-70s | repair: base failed with %s\n", name,
                  base[[name]]$message))
    } else if (!base_failed && head_failed) {
      misses <- misses + 1L
      cat(sprintf("%-70s | head fails: %s | MISS\n", name,
                  head[[name]]$message))
    } else if (!base_failed && !identical(base[[name]], head[[name]])) {
      misses <- misses + 1L
      cat(sprintf("%-70s | values differ | MISS\n", name))
    }
  }
  cat(length(base), "probes,", misses, "misses,", repairs, "repairs\n")
} else {
  stop("The first argument is `run` or `compare`.", call. = FALSE)
}
