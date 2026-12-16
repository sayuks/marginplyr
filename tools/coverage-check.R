#!/usr/bin/env Rscript

# One line-coverage verdict for CI and explicit local measurements. An output
# path writes the same measured result as Cobertura after the verdict is
# calculated.
# A shard measures part of the test files and saves its raw result with each
# test file's duration; a merge of every shard's result reports all of those
# durations and reaches the verdict the unsharded run would; its durations
# output is the shard-balancing table's format, so refreshing that table is a
# copy of it. A repeat prints again the verdict a saved log of a run holds.
# A changed-lines run reaches no verdict: it lists the R/ lines a change adds
# that the test files the change edits leave unexecuted, and exits 0 either
# way.

args <- commandArgs(trailingOnly = TRUE)
usage <- paste0(
  "Usage: coverage-check.R [--cobertura <output>]\n",
  "       coverage-check.R --shard <index>/<count> --output <result.rds>\n",
  "       coverage-check.R --merge <directory> [--cobertura <output>]",
  " [--durations <output.tsv>]\n",
  "       coverage-check.R --repeat-verdict <log>\n",
  "       coverage-check.R --changed-lines [--base <revision>]",
  " [--head <revision>]"
)
changed <- length(args) > 0L && identical(args[[1L]], "--changed-lines")
pairs <- if (changed) args[-1L] else args
option <- function(name) {
  position <- match(name, pairs)
  if (is.na(position)) NULL else pairs[[position + 1L]]
}
flags <- if (length(pairs) %% 2L == 0L) sort(pairs[c(TRUE, FALSE)]) else NA
mode <- if (changed) {
  if (
    anyNA(flags) || !all(flags %in% c("--base", "--head")) ||
      anyDuplicated(flags)
  ) {
    stop(usage, call. = FALSE)
  }
  "changed"
} else if (
  identical(flags, character()) || identical(flags, "--cobertura")
) {
  "check"
} else if (
  identical(flags, c("--output", "--shard")) &&
    grepl("^[0-9]+/[0-9]+$", option("--shard"))
) {
  "shard"
} else if (
  "--merge" %in% flags &&
    all(flags %in% c("--cobertura", "--durations", "--merge")) &&
    !anyDuplicated(flags)
) {
  "merge"
} else if (identical(flags, "--repeat-verdict")) {
  "repeat"
} else {
  stop(usage, call. = FALSE)
}

source("tools/coverage-check-lib.R")
status <- switch(mode,
  check = coverage_check(option("--cobertura")),
  shard = {
    shard <- as.integer(strsplit(option("--shard"), "/", fixed = TRUE)[[1L]])
    coverage_check_shard(shard[[1L]], shard[[2L]], option("--output"))
  },
  merge = {
    cov <- coverage_merge(option("--merge"))
    durations <- attr(cov, "marginplyr_durations")
    coverage_report_durations(
      durations,
      paste0("All coverage shards: ", nrow(durations), " test files")
    )
    if (!is.null(option("--durations"))) {
      coverage_write_durations(durations, option("--durations"))
    }
    coverage_verdict(cov, option("--cobertura"))
  },
  `repeat` = coverage_repeat_verdict(option("--repeat-verdict")),
  changed = coverage_check_changed(
    if (is.null(option("--base"))) "origin/main" else option("--base"),
    if (is.null(option("--head"))) "HEAD" else option("--head")
  )
)
quit(status = status, save = "no")
