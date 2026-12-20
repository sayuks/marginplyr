# Exercise tools/hunt/replay.R against the installed marginplyr: a patch reaches
# both a script and a test file, the run without it reports the unpatched
# function, each file starts with an empty global environment, the exit status
# says whether anything failed, and a library without marginplyr is refused.
replay <- normalizePath("tools/hunt/replay.R", mustWork = FALSE)
rscript <- file.path(R.home("bin"), "Rscript")
library_path <- dirname(find.package("marginplyr"))
Sys.setenv(LANGUAGE = "en")
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)

workspace <- tempfile("hunt-replay-")
dir.create(workspace)
setwd(workspace)

run <- function(..., library = library_path) {
  output <- suppressWarnings(system2(
    rscript, c(shQuote(replay), shQuote(library), ...),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(output, "status")
  list(
    status = if (is.null(status)) 0L else status,
    output = paste(output, collapse = "\n")
  )
}
exits <- function(result, status) {
  expect(result$status == status, result$output)
}
shows <- function(result, text) {
  expect(grepl(text, result$output, fixed = TRUE), result$output)
}

# The script binds `result`, so the file after it shows whether that stayed.
writeLines(c(
  'cat("at start: [", ls(globalenv(), all.names = TRUE), "]\\n", sep = "")',
  "suppressMessages(library(marginplyr))",
  "result <- summarize_with_margins(",
  '  data.frame(g = "a"), n = dplyr::n(), .grouping = rollup(g)',
  ")",
  'cat("labels:", as.character(result$g), "\\n")'
), "claim.R")
writeLines(c(
  "at_start <- ls(globalenv(), all.names = TRUE)",
  'test_that("the global environment starts empty", {',
  "  expect_identical(at_start, character())",
  "})",
  'test_that("the total row reads Total", {',
  "  result <- summarize_with_margins(",
  '    data.frame(g = "a"), n = dplyr::n(), .grouping = rollup(g)',
  "  )",
  '  expect_identical(as.character(result$g), c("a", "Total"))',
  "})"
), "test-claim.R")
writeLines(c(
  "utils::assignInNamespace(",
  '  "normalize_margin_label", function(.margin_label) "PATCHED", ns = ns',
  ")"
), "patch.R")

# Without `--patch`, in both orders, so each kind of file also runs second.
for (files in list(c("claim.R", "test-claim.R"),
                   c("test-claim.R", "claim.R"))) {
  baseline <- run(files)
  exits(baseline, 0L)
  shows(baseline, "at start: []")
  shows(baseline, "labels: a Total")
  shows(baseline, "test-claim.R: 2 tests, 0 failed or errored, 0 skipped")

  patched <- run("--patch", "patch.R", files)
  exits(patched, 1L)
  shows(patched, "at start: []")
  shows(patched, "labels: a PATCHED")
  shows(patched, paste0(
    "test-claim.R: 2 tests, 1 failed or errored, 0 skipped\n",
    "  FAILED: the total row reads Total"
  ))
}

# A test file's errors and skips, one raised outside `test_that()`, and a file
# testthat cannot run.
writeLines(c(
  'test_that("passes", expect_true(TRUE))',
  'test_that("errors", stop("boom"))',
  'test_that("skips", skip("not here"))'
), "test-counts.R")
writeLines(c(
  'test_that("passes", expect_true(TRUE))',
  'stop("boom")'
), "test-outside.R")
counts <- run("test-counts.R")
exits(counts, 1L)
shows(counts, paste0(
  "test-counts.R: 3 tests, 1 failed or errored, 1 skipped\n",
  "  FAILED: errors"
))
outside <- run("test-outside.R")
exits(outside, 1L)
shows(outside, "  FAILED: (code outside `test_that()`)")
writeLines("x <- (", "test-unparsed.R")
unparsed <- run("test-unparsed.R")
exits(unparsed, 1L)
shows(unparsed, "test-unparsed.R: did not run")

# A script is evaluated as `Rscript` evaluates it: a visible value prints and a
# warning appears where it was raised. One that raises fails the run and the
# file after it still runs.
writeLines(c('paste("visible", "value")', 'warning("early")', 'cat("late\\n")'),
           "printing.R")
writeLines('stop("script boom")', "raises.R")
printed <- run("printing.R")
exits(printed, 0L)
shows(printed, '[1] "visible value"')
expect(
  regexpr("early", printed$output) < regexpr("late", printed$output),
  printed$output
)
raised <- run("raises.R", "printing.R")
exits(raised, 1L)
shows(raised, "script boom")
shows(raised, '[1] "visible value"')

# A library that does not hold marginplyr is refused before any file runs,
# although another library on the path holds it.
dir.create("empty-library")
refused <- run("claim.R", library = "empty-library")
expect(refused$status != 0L, refused$output)
shows(refused, "Loaded marginplyr from ")
expect(!grepl("labels:", refused$output, fixed = TRUE), refused$output)
cat("Hunt replay command fixtures passed.\n")
