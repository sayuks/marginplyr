# Exercise sharded coverage through tools/coverage-check.R on a small package:
# merged shard results must reproduce the unsharded verdict, uncovered lines
# and per-line hits, the merge refuses an incomplete set of shards, legs are
# assigned from the duration table, and each leg and the merge report every
# test file's duration. The changed-lines mode, on a git history of the same
# package, lists exactly the added R/ lines its edited test files leave at
# zero hits.
source_root <- normalizePath(".")
rscript <- file.path(R.home("bin"), "Rscript")
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)

# A package in the shape coverage-check-lib.R reads: one asserted optional
# Suggest, no exclusions, four test files so a three-way split is uneven, and
# a duration table that omits one of them and names one the tree lacks.
write_fixture <- function(root) {
  for (path in c("R", "tests/testthat", "inst/suggests", "tools")) {
    dir.create(file.path(root, path), recursive = TRUE)
  }
  writeLines(
    c(
      "Package: shardfixture",
      "Version: 0.0.1",
      "Title: Coverage Shard Fixture",
      "Description: Coverage shard fixture.",
      "License: MIT",
      "Encoding: UTF-8",
      paste0(
        "Authors@R: person(\"A\", \"B\", role = c(\"aut\", \"cre\"), ",
        "email = \"a@b.c\")"
      ),
      "Suggests: testthat (>= 3.0.0)",
      "Config/testthat/edition: 3"
    ),
    file.path(root, "DESCRIPTION")
  )
  writeLines("export(alpha, beta, gamma)", file.path(root, "NAMESPACE"))
  writeLines(
    c(
      "alpha <- function(x) {", "  x + 1", "}",
      "beta <- function(x) {", "  if (x > 0) {", "    return(\"positive\")",
      "  }", "  \"other\"", "}"
    ),
    file.path(root, "R", "alpha.R")
  )
  writeLines(
    c(
      "gamma <- function(x) {", "  x * 2", "}",
      "unused <- function() {", "  \"never\"", "}"
    ),
    file.path(root, "R", "gamma.R")
  )
  writeLines("coverage: {}", file.path(root, "codecov.yml"))
  writeLines(
    c(
      "library(testthat)", "library(shardfixture)",
      "test_check(\"shardfixture\")"
    ),
    file.path(root, "tests", "testthat.R")
  )
  writeLines(
    c(
      "optional_suggest_spec <- function() {",
      "  list(testthat = list(asserted = TRUE, companions = character()))",
      "}"
    ),
    file.path(root, "tests/testthat/helper-optional-backends.R")
  )
  tests <- list(
    `test-a.R` = "expect_equal(alpha(1), 2)",
    `test-b.R` = c(
      "expect_equal(beta(1), \"positive\")",
      "expect_equal(alpha(2), 3)"
    ),
    # Suite scans read other test files, so a shard must keep every file.
    `test-c.R` = c(
      "expect_equal(gamma(2), 4)",
      "expect_true(file.exists(test_path(\"test-b.R\")))"
    ),
    # The slowest file by construction, so durations are wall-clock per file.
    `test-d.R` = c("Sys.sleep(1)", "expect_equal(alpha(3), 4)")
  )
  for (name in names(tests)) {
    writeLines(
      c("test_that(\"fixture\", {", paste0("  ", tests[[name]]), "})"),
      file.path(root, "tests/testthat", name)
    )
  }
  writeLines(
    c(
      "# Fixture durations.", "file\tseconds", "test-b.R\t5",
      "test-c.R\t3", "test-d.R\t2", "test-z.R\t100"
    ),
    file.path(root, "tools", "coverage-shard-durations.tsv")
  )
  file.copy(
    file.path(source_root, "inst/suggests/guard.R"),
    file.path(root, "inst/suggests")
  )
  for (path in c("coverage-check.R", "coverage-check-lib.R",
                 "coverage-durations-reporter.R", "required-test-suggests.R")) {
    file.copy(file.path(source_root, "tools", path), file.path(root, "tools"))
  }
}

# Each invocation gets its own RUNNER_TEMP, as each CI leg has its own runner;
# covr would otherwise reuse the previous install and its traces. GITHUB_ACTIONS
# is set either way, so the verdict's output does not depend on where this runs.
run <- function(args, summary = NULL, github = FALSE) {
  runner <- tempfile("runner-")
  dir.create(runner)
  on.exit(unlink(runner, recursive = TRUE), add = TRUE)
  env <- c(
    paste0("RUNNER_TEMP=", runner),
    paste0("GITHUB_ACTIONS=", tolower(github)),
    if (!is.null(summary)) paste0("GITHUB_STEP_SUMMARY=", summary)
  )
  output <- suppressWarnings(system2(
    rscript, c("tools/coverage-check.R", args),
    stdout = TRUE, stderr = TRUE, env = env
  ))
  status <- attr(output, "status")
  list(
    status = if (is.null(status)) 0L else status,
    output = paste(output, collapse = "\n")
  )
}

in_root <- function(root, args, summary = NULL, github = FALSE) {
  previous <- setwd(root)
  on.exit(setwd(previous), add = TRUE)
  run(args, summary, github)
}

# The verdict lines a reader compares: the tally and the uncovered list.
verdict <- function(output) {
  lines <- strsplit(output, "\n", fixed = TRUE)[[1L]]
  start <- grep("^covr [^:]+: [0-9]+/[0-9]+ lines", lines)
  expect(length(start) == 1L, paste("No coverage tally in:", output))
  lines[start:length(lines)]
}

line_hits <- function(path) {
  classes <- xml2::xml_find_all(xml2::read_xml(path), "//class")
  sort(unlist(lapply(classes, function(class) {
    lines <- xml2::xml_find_all(class, "./lines/line")
    paste(
      xml2::xml_attr(class, "filename"),
      xml2::xml_attr(lines, "number"),
      xml2::xml_attr(lines, "hits"),
      sep = ":"
    )
  })))
}

git <- function(root, ...) {
  output <- suppressWarnings(system2(
    "git",
    shQuote(c(
      "-C", root, "-c", "user.name=fixture",
      "-c", "user.email=fixture@example.invalid", "-c", "commit.gpgsign=false",
      ...
    )),
    stdout = TRUE, stderr = TRUE
  ))
  expect(is.null(attr(output, "status")), paste(output, collapse = "\n"))
  output
}

commit <- function(root, message) {
  git(root, "add", "-A")
  git(root, "commit", "-q", "-m", message)
  git(root, "rev-parse", "HEAD")
}

# Lines a changed-lines run prints, without covr's own installation output.
report <- function(output) {
  lines <- strsplit(output, "\n", fixed = TRUE)[[1L]]
  start <- grep("^Changed test files:", lines)
  expect(length(start) == 1L, paste("No changed-lines report in:", output))
  lines[start:length(lines)]
}

check_changed_lines <- function(workspace) {
  root <- file.path(workspace, "history")
  write_fixture(root)
  git(root, "init", "-q")
  base <- commit(root, "base")
  # A measured run would refuse this exclusion file, so a run that exits 0
  # with it present never reached covr.
  writeLines("R/gamma.R", file.path(root, ".covrignore"))
  writeLines(
    c("gamma <- function(x) {", "  y <- x * 2", "  y", "}"),
    file.path(root, "R", "gamma.R")
  )
  untested <- commit(root, "R lines and no test file")
  skipped <- in_root(
    root, c("--changed-lines", "--base", base, "--head", untested)
  )
  expect(
    skipped$status == 0L &&
      grepl(
        "2 added R/ lines, but no test file was added or modified",
        skipped$output,
        fixed = TRUE
      ),
    skipped$output
  )
  writeLines(
    c("test_that(\"fixture\", {", "  expect_equal(gamma(3), 6)", "})"),
    file.path(root, "tests/testthat", "test-g.R")
  )
  writeLines(
    c("gamma <- function(x) {", "  y <- x * 2", "}"),
    file.path(root, "R", "gamma.R")
  )
  git(root, "rm", "-q", "R/alpha.R")
  untouched <- commit(root, "a test file and no R line")
  # Neither a line deleted within gamma.R nor alpha.R's deletion adds one.
  none <- in_root(
    root, c("--changed-lines", "--base", untested, "--head", untouched)
  )
  expect(
    none$status == 0L &&
      grepl("No R/ line was added", none$output, fixed = TRUE),
    none$output
  )

  git(root, "reset", "-q", "--hard", base)
  # A new function only one branch of which the new test file reaches.
  writeLines(
    c(
      "delta <- function(x) {", "  if (x) {", "    \"yes\"", "  } else {",
      "    \"no\"", "  }", "}"
    ),
    file.path(root, "R", "delta.R")
  )
  writeLines("export(alpha, beta, delta, gamma)", file.path(root, "NAMESPACE"))
  # The measured copy keeps the test files it does not run.
  writeLines(
    c(
      "test_that(\"fixture\", {", "  expect_equal(delta(TRUE), \"yes\")",
      "  expect_true(file.exists(test_path(\"test-b.R\")))", "})"
    ),
    file.path(root, "tests/testthat", "test-e.R")
  )
  # Two lines replace one and the unused function is deleted: a hunk adding
  # lines that only an unedited test file (test-c.R) executes, and a hunk
  # adding none.
  writeLines(
    c("gamma <- function(x) {", "  y <- x * 2", "  y", "}"),
    file.path(root, "R", "gamma.R")
  )
  # A renamed source file contributes only the lines it changed, and a
  # renamed test file is selected: test-dd.R reaches alpha()'s line 2 but no
  # line of beta(), whose line 6 is listed. The configured inter-hunk context
  # would join the two hunks and add the unchanged line 5.
  git(root, "mv", "R/alpha.R", "R/aa.R")
  writeLines(
    c(
      "alpha <- function(x) {", "  x + 1L", "}",
      "beta <- function(x) {", "  if (x > 0) {",
      "    return(paste0(\"posi\", \"tive\"))", "  }", "  \"other\"", "}"
    ),
    file.path(root, "R", "aa.R")
  )
  git(root, "mv", "tests/testthat/test-d.R", "tests/testthat/test-dd.R")
  commit(root, "head")
  git(root, "update-ref", "refs/remotes/origin/main", base)
  git(root, "config", "diff.interHunkContext", "3")

  # Defaults: merge-base with origin/main, and HEAD.
  measured <- in_root(root, "--changed-lines")
  expect(measured$status == 0L, measured$output)
  # test-c.R alone executes gamma()'s new lines, and it is not run.
  expect(
    identical(
      report(measured$output),
      c(
        "Changed test files: test-dd.R, test-e.R",
        "Added R/ lines the changed test files leave unexecuted:",
        "R/aa.R:6",
        "R/delta.R:5",
        "R/gamma.R:2",
        "R/gamma.R:3",
        paste(
          "A listed line may still run under a test file this change did",
          "not edit; test-coverage in CI gives the verdict."
        )
      )
    ),
    measured$output
  )

  writeLines(
    c(
      "test_that(\"fixture\", {", "  expect_equal(delta(FALSE), \"yes\")",
      "})"
    ),
    file.path(root, "tests/testthat", "test-f.R")
  )
  failing <- commit(root, "a failing test")
  failed <- in_root(
    root, c("--changed-lines", "--base", base, "--head", failing)
  )
  expect(failed$status != 0L, failed$output)

  for (bad in list(
    c("--changed-lines", "--base"),
    c("--changed-lines", "--base", base, "--base", base),
    c("--changed-lines", "--shard", "1/2"),
    c("--changed-lines", "--head", "no-such-revision")
  )) {
    refused <- in_root(root, bad)
    expect(
      refused$status != 0L,
      paste("Accepted", paste(bad, collapse = " "), refused$output)
    )
  }
}

main <- function() {
  workspace <- tempfile("coverage-shards-")
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  root <- file.path(workspace, "fixture")
  write_fixture(root)

  whole <- in_root(root, c("--cobertura", file.path(workspace, "whole.xml")))
  expect(whole$status == 1L, whole$output)
  expected <- verdict(whole$output)
  expect(any(expected == "R/gamma.R:5"), whole$output)
  # Under GitHub Actions each uncovered line is also a workflow command.
  annotated <- in_root(root, character(), github = TRUE)
  expect(
    annotated$status == 1L &&
      grepl(
        "::error file=R/gamma.R,line=5::",
        annotated$output,
        fixed = TRUE
      ) &&
      !grepl("::error", whole$output, fixed = TRUE),
    annotated$output
  )
  # The repeat prints the verdict from the tally on, without the commands, or
  # the last lines of a log that has no tally.
  log <- file.path(workspace, "verdict.log")
  writeLines(annotated$output, log)
  repeated <- run(c("--repeat-verdict", log))
  shown <- verdict(annotated$output)
  expect(
    repeated$status == 0L &&
      identical(
        repeated$output,
        paste(shown[!startsWith(shown, "::")], collapse = "\n")
      ),
    repeated$output
  )
  untallied <- c(paste("line", 1:45), "Error: no shard results")
  writeLines(untallied, log)
  repeated <- run(c("--repeat-verdict", log))
  expect(
    identical(
      repeated$output,
      paste(utils::tail(untallied, 40L), collapse = "\n")
    ),
    repeated$output
  )

  shards <- file.path(workspace, "shards")
  dir.create(shards)
  # Longest first onto the least-loaded leg: b (5), c (3), d (2), then
  # test-a.R, absent from the table, at the median known duration (3) onto
  # the leg holding d. The stale test-z.R row would otherwise take leg 1.
  assigned <- list("test-b.R", "test-c.R", c("test-a.R", "test-d.R"))
  for (index in 1:3) {
    result <- file.path(shards, paste0("coverage-shard-", index, ".rds"))
    summary <- file.path(workspace, paste0("summary-", index, ".md"))
    leg <- in_root(
      root, c("--shard", paste0(index, "/3"), "--output", result), summary
    )
    expect(leg$status == 0L, leg$output)
    durations <- attr(readRDS(result), "marginplyr_shard")$durations
    expect(
      is.data.frame(durations) &&
        setequal(durations$file, assigned[[index]]) &&
        all(is.finite(durations$seconds) & durations$seconds >= 0),
      paste(
        "Shard", index, "durations:",
        paste(capture.output(durations), collapse = "\n")
      )
    )
    if (index == 3L) {
      expect(
        durations$seconds[durations$file == "test-d.R"] >= 1 &&
          durations$seconds[durations$file == "test-a.R"] < 1,
        "test-d.R's one-second sleep is not attributed to it"
      )
    }
    lines <- readLines(summary)
    expect(
      all(vapply(assigned[[index]], function(file) {
        any(grepl(paste0("| ", file, " |"), lines, fixed = TRUE))
      }, logical(1))),
      paste(c("Shard summary lacks a file row:", lines), collapse = "\n")
    )
  }
  merged_summary <- file.path(workspace, "summary-merged.md")
  refreshed <- file.path(workspace, "durations.tsv")
  merged <- in_root(
    root,
    c(
      "--merge", shards, "--cobertura",
      file.path(workspace, "merged.xml"), "--durations", refreshed
    ),
    merged_summary
  )
  expect(merged$status == 1L, merged$output)
  expect(
    identical(verdict(merged$output), expected),
    paste("Merged verdict differs:", merged$output, "Unsharded:", whole$output)
  )
  expect(
    identical(
      line_hits(file.path(workspace, "merged.xml")),
      line_hits(file.path(workspace, "whole.xml"))
    ),
    "Merged line hits differ"
  )
  # alpha() runs in three test files, which fall in two shards.
  expect(
    all(
      c("R/alpha.R:2:3", "R/gamma.R:5:0") %in%
        line_hits(file.path(workspace, "merged.xml"))
    ),
    "Merged hits are not summed"
  )
  # The aggregate lists every leg's files with the leg that ran each.
  lines <- readLines(merged_summary)
  for (index in 1:3) {
    for (file in assigned[[index]]) {
      expect(
        any(grepl(paste0("| ", index, " | ", file, " |"), lines, fixed = TRUE)),
        paste(c("Merged summary lacks", file, lines), collapse = "\n")
      )
    }
  }

  # The merge writes the committed table's format for the next refresh.
  refreshed_table <- utils::read.delim(refreshed, comment.char = "#")
  expect(
    identical(names(refreshed_table), c("file", "seconds")) &&
      identical(
        refreshed_table$file,
        c("test-a.R", "test-b.R", "test-c.R", "test-d.R")
      ) &&
      all(is.finite(refreshed_table$seconds)) &&
      grepl("^#", readLines(refreshed, 1L)),
    paste(readLines(refreshed), collapse = "\n")
  )

  for (bad in c("0/3", "4/3", "1/0", "1/5", "2")) {
    refused <- in_root(
      root, c("--shard", bad, "--output", file.path(workspace, "bad.rds"))
    )
    expect(
      refused$status != 0L && !file.exists(file.path(workspace, "bad.rds")),
      paste("Accepted shard", bad, refused$output)
    )
  }

  unlink(file.path(shards, "coverage-shard-2.rds"))
  missing <- in_root(
    root,
    c("--merge", shards, "--cobertura", file.path(workspace, "missing.xml"))
  )
  expect(
    missing$status != 0L &&
      grepl("exactly 3 shard results", missing$output, fixed = TRUE) &&
      !file.exists(file.path(workspace, "missing.xml")),
    missing$output
  )

  empty <- file.path(workspace, "empty")
  dir.create(empty)
  none <- in_root(root, c("--merge", empty))
  expect(
    none$status != 0L &&
      grepl("no shard results", none$output, fixed = TRUE),
    none$output
  )

  # A shard measured against a different test inventory is not this tree's.
  writeLines(
    c("test_that(\"fixture\", {", "  expect_equal(gamma(1), 2)", "})"),
    file.path(root, "tests/testthat/test-e.R")
  )
  leg <- in_root(
    root,
    c("--shard", "2/3", "--output", file.path(shards, "coverage-shard-2.rds"))
  )
  expect(leg$status == 0L, leg$output)
  unlink(file.path(root, "tests/testthat/test-e.R"))
  stale <- in_root(root, c("--merge", shards))
  expect(
    stale$status != 0L && grepl("test files", stale$output, fixed = TRUE),
    stale$output
  )
  check_changed_lines(workspace)
  cat("Coverage shard command fixtures passed.\n")
}
main()
