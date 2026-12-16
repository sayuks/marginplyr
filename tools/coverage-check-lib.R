# Strict line-coverage check for CI and explicit local measurements.

source("tools/required-test-suggests.R")

# Refuses every repository-level route that could shrink covr's denominator.
coverage_verify_policy <- function(root = ".") {
  ignored <- file.path(root, c(".covrignore", "inst/.covrignore"))
  present <- ignored[file.exists(ignored)]
  if (length(present) > 0L) {
    stop(
      "Coverage exclusions are forbidden: ",
      paste(present, collapse = ", "),
      call. = FALSE
    )
  }

  sources <- list.files(
    file.path(root, "R"),
    pattern = "[.][Rr]$",
    full.names = TRUE
  )
  if (length(sources) == 0L) {
    stop("Coverage found no R source files.", call. = FALSE)
  }
  excluded <- unlist(lapply(sources, function(path) {
    parsed <- utils::getParseData(parse(path, keep.source = TRUE))
    comments <- parsed[parsed$token == "COMMENT", , drop = FALSE]
    matches <- grepl(
      "#[[:space:]]*nocov\\b",
      comments$text,
      perl = TRUE,
      ignore.case = TRUE
    )
    if (!any(matches)) {
      return(character())
    }
    paste0(path, ":", comments$line1[matches])
  }), use.names = FALSE)
  if (length(excluded) > 0L) {
    stop(
      "Coverage exclusions are forbidden: ",
      paste(excluded, collapse = ", "),
      call. = FALSE
    )
  }

  if (!requireNamespace("yaml", quietly = TRUE)) {
    stop("Coverage policy verification requires yaml.", call. = FALSE)
  }
  config <- yaml::read_yaml(file.path(root, "codecov.yml"))
  if ("ignore" %in% names(config)) {
    stop("Codecov ignore rules are forbidden.", call. = FALSE)
  }
  invisible(TRUE)
}

# Checks that a local R profile or environment cannot redirect covr exclusions.
coverage_verify_runtime <- function() {
  if (nzchar(Sys.getenv("COVR_COVRIGNORE", ""))) {
    stop("COVR_COVRIGNORE must be unset for coverage.", call. = FALSE)
  }
  # covr >= 4.0.0 leaves this option unset and falls back to the environment
  # variable refused above, then to the same default name (covr's
  # string_setting()).
  covrignore <- getOption("covr.covrignore")
  if (!is.null(covrignore) && !identical(unclass(covrignore), ".covrignore")) {
    stop("Nonstandard covr exclusion option: covr.covrignore", call. = FALSE)
  }
  expected <- list(
    covr.exclude_pattern = "#[[:space:]]*nocov",
    covr.exclude_start = "#[[:space:]]*nocov[[:space:]]*start",
    covr.exclude_end = "#[[:space:]]*nocov[[:space:]]*end"
  )
  for (name in names(expected)) {
    if (!identical(unclass(getOption(name)), expected[[name]])) {
      stop("Nonstandard covr exclusion option: ", name, call. = FALSE)
    }
  }
  invisible(TRUE)
}

# Runs tests against one instrumented package and returns a verdict without
# rounding. The Cobertura file, when requested, is written even on a miss so
# Codecov can show the uncovered lines for a failed CI run.
coverage_check <- function(cobertura = NULL, root = ".") {
  coverage_verdict(coverage_measure(root), cobertura, root)
}

# Measures the package at `path` under the test environment the verdict
# assumes; `root` is the checkout whose policy and Suggests are checked, and
# differs from `path` only for a shard's filtered copy of it.
coverage_measure <- function(root = ".", path = root) {
  coverage_verify_policy(root)
  if (!requireNamespace("covr", quietly = TRUE)) {
    stop("Coverage requires covr.", call. = FALSE)
  }
  coverage_verify_runtime()
  # `required_test_suggests()` is sourced from `tools/required-test-suggests.R`.
  packages <- required_test_suggests(root) # nolint: object_usage_linter.
  previous <- Sys.getenv("MARGINPLYR_REQUIRED_SUGGESTS", unset = NA_character_)
  on.exit(if (is.na(previous)) {
    Sys.unsetenv("MARGINPLYR_REQUIRED_SUGGESTS")
  } else {
    Sys.setenv(MARGINPLYR_REQUIRED_SUGGESTS = previous)
  }, add = TRUE)
  Sys.setenv(MARGINPLYR_REQUIRED_SUGGESTS = paste(packages, collapse = ","))

  previous_not_cran <- Sys.getenv("NOT_CRAN", unset = NA_character_)
  on.exit(if (is.na(previous_not_cran)) {
    Sys.unsetenv("NOT_CRAN")
  } else {
    Sys.setenv(NOT_CRAN = previous_not_cran)
  }, add = TRUE)
  # test_check() skips snapshots in a noninteractive process unless this is set.
  Sys.setenv(NOT_CRAN = "true")

  temporary <- Sys.getenv("RUNNER_TEMP", unset = tempdir())
  install_path <- file.path(normalizePath(temporary, winslash = "/"), "package")
  covr::package_coverage(
    path = path, type = "tests", quiet = FALSE,
    clean = FALSE, install_path = install_path
  )
}

# The tally line coverage_verdict() prints before the uncovered lines.
coverage_tally_pattern <- "^covr [^:]+: [0-9]+/[0-9]+ lines"

# Applies the complete-coverage verdict to a measured or merged result.
coverage_verdict <- function(cov, cobertura = NULL, root = ".") {
  lines <- covr::tally_coverage(cov, by = "line")
  if (nrow(lines) == 0L || anyNA(lines$value)) {
    stop("Coverage has no valid measured source lines.", call. = FALSE)
  }
  sources <- list.files(
    file.path(root, "R"),
    pattern = "[.][Rr]$",
    full.names = TRUE
  )
  executable <- sources[vapply(sources, function(path) {
    expressions <- as.list(parse(path, keep.source = TRUE))
    any(vapply(expressions, is.call, logical(1)))
  }, logical(1))]
  missing_files <- setdiff(
    file.path("R", basename(executable)),
    unique(lines$filename)
  )
  if (length(missing_files) > 0L) {
    stop(
      "Coverage omitted executable source files: ",
      paste(missing_files, collapse = ", "),
      call. = FALSE
    )
  }
  missed <- lines[lines$value == 0L, c("filename", "line"), drop = FALSE]
  cat(
    "covr ", as.character(utils::packageVersion("covr")), ": ",
    nrow(lines) - nrow(missed), "/", nrow(lines), " lines (",
    covr::percent_coverage(cov), "%).\n",
    sep = ""
  )
  if (!is.null(cobertura)) {
    covr::to_cobertura(cov, filename = cobertura)
  }
  if (nrow(missed) > 0L) {
    cat("Uncovered source lines:\n")
    write.table(
      missed, row.names = FALSE, col.names = FALSE, quote = FALSE, sep = ":"
    )
    if (identical(Sys.getenv("GITHUB_ACTIONS"), "true")) {
      cat(
        sprintf(
          "::error file=%s,line=%d::Not covered by the test suite.\n",
          missed$filename, as.integer(missed$line)
        ),
        sep = ""
      )
    }
    return(1L)
  }
  cat("Strict line coverage passed.\n")
  0L
}

# Prints again the verdict a log of coverage-check.R holds, from the tally
# on, or its last lines when the run stopped before one. Workflow commands are
# left out, so each annotation is raised once.
coverage_repeat_verdict <- function(log) {
  lines <- readLines(log)
  tally <- grep(coverage_tally_pattern, lines)
  shown <- if (length(tally) > 0L) {
    lines[tally[[1L]]:length(lines)]
  } else {
    utils::tail(lines, 40L)
  }
  writeLines(shown[!startsWith(shown, "::")])
  0L
}

coverage_durations_path <- "tools/coverage-shard-durations.tsv"

# Reads the committed per-test-file seconds under covr that shard assignment
# balances on. Its format is the one coverage_write_durations() produces.
coverage_shard_durations <- function(root = ".") {
  path <- file.path(root, coverage_durations_path)
  if (!file.exists(path)) {
    stop(
      "Coverage sharding needs ", coverage_durations_path, ".",
      call. = FALSE
    )
  }
  table <- utils::read.delim(
    path,
    comment.char = "#",
    colClasses = c("character", "numeric")
  )
  if (
    !identical(names(table), c("file", "seconds")) ||
      anyDuplicated(table$file) || !all(is.finite(table$seconds)) ||
      any(table$seconds < 0)
  ) {
    stop(
      coverage_durations_path, " must hold unique file rows with finite, ",
      "nonnegative seconds.",
      call. = FALSE
    )
  }
  table
}

# Writes per-file durations in the committed table's format, naming the CI
# run and commit they came from when GitHub Actions sets them. A file whose
# run never finished has no seconds and is left out.
coverage_write_durations <- function(durations, path) {
  durations <- durations[is.finite(durations$seconds), , drop = FALSE]
  durations <- durations[
    order(durations$file, method = "radix"), , drop = FALSE
  ]
  run <- Sys.getenv("GITHUB_RUN_ID", "local")
  sha <- Sys.getenv("GITHUB_SHA", "unknown")
  writeLines(
    c(
      paste0(
        "# Seconds each test file took under covr: ",
        "test-coverage.yaml run ", run
      ),
      paste0(
        "# at ", sha, ", covr ",
        as.character(utils::packageVersion("covr")), "."
      ),
      "file\tseconds",
      paste0(durations$file, "\t", sprintf("%.1f", durations$seconds))
    ),
    path
  )
  invisible(path)
}

# The test files shard `index` of `count` runs. Files are placed longest
# first, each on the leg with the least seconds so far (the lowest index on a
# tie), by the committed durations; a file the table lacks follows them in
# radix order at the median known duration, so the shards still partition the
# tree. Helpers and setup files are not test files and stay in every shard.
coverage_shard_files <- function(index, count, root = ".") {
  files <- sort(
    list.files(file.path(root, "tests/testthat"), pattern = "^test.*[.][Rr]$"),
    method = "radix"
  )
  valid <- function(value) {
    length(value) == 1L && !is.na(value) && value >= 1L
  }
  if (!valid(count) || !valid(index) || index > count) {
    stop(
      "Coverage shard must be <index>/<count> with 1 <= index <= count.",
      call. = FALSE
    )
  }
  table <- coverage_shard_durations(root)
  seconds <- table$seconds[match(files, table$file)]
  known <- !is.na(seconds)
  default <- if (any(known)) stats::median(seconds[known]) else 1
  placement <- c(
    which(known)[order(-seconds[known], files[known], method = "radix")],
    which(!known)
  )
  seconds[!known] <- default
  load <- numeric(count)
  shard <- integer(length(files))
  for (position in placement) {
    shard[[position]] <- which.min(load)
    load[[shard[[position]]]] <- load[[shard[[position]]]] + seconds[[position]]
  }
  empty <- setdiff(seq_len(count), shard)
  if (length(empty) > 0L) {
    stop(
      "Coverage shard count ", count, " leaves shard ", empty[[1L]],
      " without test files among the ", length(files), ".",
      call. = FALSE
    )
  }
  files[shard == index]
}

# Parses tests/testthat.R under `copy` and gives its one top-level
# test_check() call a filter that runs only `files`. Every test file stays in
# the copy, since suite scans read test files they do not run. Returns the
# script's path, its expressions and the call's position in them, for the
# caller to amend further and write back.
coverage_filter_test_check <- function(copy, files) {
  script <- file.path(copy, "tests", "testthat.R")
  expressions <- as.list(parse(script, keep.source = FALSE))
  check <- which(vapply(expressions, function(expression) {
    is.call(expression) && identical(expression[[1L]], quote(test_check))
  }, logical(1)))
  if (length(check) != 1L) {
    stop(
      "Coverage filtering needs one top-level test_check() call in ",
      "tests/testthat.R.",
      call. = FALSE
    )
  }
  # testthat matches the filter against each file name without its `test-`
  # prefix and extension.
  names <- sub("^test[-_]?", "", sub("[.][Rr]$", "", files))
  if (!all(grepl("^[A-Za-z0-9._-]+$", names))) {
    stop(
      "Coverage cannot filter test file names outside [A-Za-z0-9._-].",
      call. = FALSE
    )
  }
  expressions[[check]]$filter <- paste0(
    "^(",
    paste(gsub(".", "[.]", names, fixed = TRUE), collapse = "|"),
    ")$"
  )
  list(script = script, expressions = expressions, check = check)
}

# Measures one shard and saves the raw covr result for coverage_merge(). The
# shard runs from a copy of `root` that coverage_filter_test_check() limits to
# the shard's files; the same rewrite wraps its reporter so the result also
# records each test file's seconds.
coverage_check_shard <- function(index, count, output, root = ".") {
  files <- coverage_shard_files(index, count, root)
  copy <- file.path(tempfile("coverage-shard-"), basename(normalizePath(root)))
  dir.create(copy, recursive = TRUE)
  on.exit(unlink(dirname(copy), recursive = TRUE), add = TRUE)
  entries <- setdiff(list.files(root, all.files = TRUE, no.. = TRUE), ".git")
  if (!all(file.copy(file.path(root, entries), copy, recursive = TRUE))) {
    stop("Coverage shard could not copy ", root, call. = FALSE)
  }
  filtered <- coverage_filter_test_check(copy, files)
  script <- filtered$script
  expressions <- filtered$expressions
  check <- filtered$check
  timing <- file.path(dirname(copy), "durations.tsv")
  reporter <- as.list(expressions[[check]])[["reporter"]]
  if (is.null(reporter)) reporter <- quote(testthat::check_reporter())
  reporter_script <- normalizePath(
    file.path(root, "tools", "coverage-durations-reporter.R")
  )
  expressions[[check]]$reporter <- bquote(
    source(.(reporter_script), local = new.env())$value(.(reporter), .(timing))
  )
  writeLines(unlist(lapply(expressions, deparse)), script)
  started <- proc.time()[["elapsed"]]
  cov <- coverage_measure(root, copy)
  elapsed <- proc.time()[["elapsed"]] - started
  recorded <- if (file.exists(timing)) {
    utils::read.delim(
      timing, header = FALSE, col.names = c("file", "seconds"),
      colClasses = c("character", "numeric")
    )
  } else {
    data.frame(file = character(), seconds = numeric())
  }
  # A file whose run never reached end_file() keeps its row with NA seconds.
  durations <- data.frame(
    file = files,
    seconds = recorded$seconds[match(files, recorded$file)]
  )
  attr(cov, "marginplyr_shard") <- list(
    index = index, count = count, files = files, durations = durations
  )
  saveRDS(cov, output)
  coverage_report_durations(
    cbind(shard = index, durations),
    paste0(
      "Coverage shard ", index, "/", count, ": ", length(files),
      " test files, ", sprintf("%.0f", elapsed), " s under covr"
    )
  )
  cat(
    "Coverage shard ", index, "/", count, " measured ", length(files),
    " test files.\n",
    sep = ""
  )
  0L
}

# Prints per-file durations, slowest first, as a markdown table and appends it
# to the GitHub Actions job summary when one is set. It observes and never
# changes a verdict.
coverage_report_durations <- function(durations, title) {
  durations <- durations[
    order(-durations$seconds, durations$file), , drop = FALSE
  ]
  summed <- sum(durations$seconds, na.rm = TRUE)
  lines <- c(
    paste0("### ", title), "",
    paste0("Test files: ", sprintf("%.0f", summed), " s summed."), "",
    "| shard | file | seconds |", "|---:|---|---:|",
    sprintf(
      "| %d | %s | %.1f |",
      as.integer(durations$shard), durations$file, durations$seconds
    ),
    ""
  )
  writeLines(lines)
  summary <- Sys.getenv("GITHUB_STEP_SUMMARY")
  if (nzchar(summary)) cat(lines, file = summary, sep = "\n", append = TRUE)
  invisible(durations)
}

# Sums the per-expression hits of every shard result under `directory` into
# one covr result for coverage_verdict(). It refuses unless it holds exactly
# the shards that partition this tree's test files, each instrumenting the
# same expressions.
coverage_merge <- function(directory, root = ".") {
  paths <- list.files(
    directory, pattern = "[.]rds$", recursive = TRUE, full.names = TRUE
  )
  if (length(paths) == 0L) {
    stop("Coverage merge found no shard results in ", directory, call. = FALSE)
  }
  legs <- lapply(paths, readRDS)
  shards <- lapply(legs, attr, "marginplyr_shard")
  if (any(vapply(shards, is.null, logical(1)))) {
    stop("Coverage merge found a result that is not a shard.", call. = FALSE)
  }
  count <- shards[[1L]]$count
  indices <- vapply(shards, `[[`, numeric(1), "index")
  counts <- vapply(shards, `[[`, numeric(1), "count")
  if (
    any(counts != count) ||
      !identical(sort(as.integer(indices)), seq_len(count))
  ) {
    stop(
      "Coverage merge requires exactly ", count, " shard results, one per ",
      "index; found indices ", paste(sort(indices), collapse = ", "), " of ",
      paste(unique(counts), collapse = ", "), ".",
      call. = FALSE
    )
  }
  legs <- legs[order(indices)]
  shards <- shards[order(indices)]
  for (index in seq_len(count)) {
    expected_files <- coverage_shard_files(index, count, root)
    if (!identical(shards[[index]]$files, expected_files)) {
      stop(
        "Coverage shard ", index, "/", count, " ran different test files ",
        "than this tree assigns it.",
        call. = FALSE
      )
    }
  }
  # Each shard instruments its own copy, so expressions are matched by their
  # path below that copy and their source position.
  relative_keys <- function(cov) {
    prefix <- paste0(attr(cov, "root"), "/")
    vapply(cov, function(entry) {
      file <- utils::getSrcFilename(entry$srcref, full.names = TRUE)
      paste(
        c(sub(prefix, "", file, fixed = TRUE), entry$srcref),
        collapse = ":"
      )
    }, character(1), USE.NAMES = FALSE)
  }
  merged <- legs[[1L]]
  keys <- relative_keys(merged)
  for (leg in legs[-1L]) {
    leg_keys <- relative_keys(leg)
    if (
      !setequal(keys, leg_keys) || anyDuplicated(keys) ||
        anyDuplicated(leg_keys)
    ) {
      stop(
        "Coverage shards instrumented different source expressions.",
        call. = FALSE
      )
    }
    values <- vapply(leg, `[[`, numeric(1), "value")[match(keys, leg_keys)]
    for (position in seq_along(merged)) {
      merged[[position]]$value <- merged[[position]]$value + values[[position]]
    }
  }
  attr(merged, "marginplyr_shard") <- NULL
  attr(merged, "marginplyr_durations") <- do.call(
    rbind,
    lapply(shards, function(shard) cbind(shard = shard$index, shard$durations))
  )
  # Cobertura names the checkout as its source, as an unsharded run does.
  package <- attr(merged, "package")
  package$path <- normalizePath(root)
  attr(merged, "package") <- package
  merged
}

# Runs git in `root` and returns its output, stopping with that output when
# git fails.
coverage_git <- function(root, ...) {
  output <- suppressWarnings(system2(
    "git", shQuote(c("-C", root, ...)), stdout = TRUE, stderr = TRUE
  ))
  if (!is.null(attr(output, "status"))) {
    stop(
      "git ", paste(c(...), collapse = " "), " failed:\n",
      paste(output, collapse = "\n"),
      call. = FALSE
    )
  }
  output
}

# The `R/` lines the diff from `base` to `head` adds, as covr's
# "R/<file>.R:<line>" keys at `head`. Renames are detected, so a moved file
# contributes only the lines it changed. The prefixes and the inter-hunk
# context are given, so `diff.noprefix` and `diff.interHunkContext` cannot
# change the headers or hunks read here.
coverage_added_lines <- function(base, head, root = ".") {
  diff <- coverage_git(
    root, "diff", "-U0", "--inter-hunk-context=0", "-M", "--no-color",
    "--no-ext-diff", "--src-prefix=a/", "--dst-prefix=b/", base, head,
    "--", "R/"
  )
  added <- character()
  file <- NA_character_
  for (line in diff) {
    if (startsWith(line, "+++ ")) {
      file <- if (startsWith(line, "+++ b/")) substring(line, 7L) else NA
      next
    }
    hunk <- regmatches(
      line, regexec("^@@ -[0-9,]+ \\+([0-9]+)(,([0-9]+))? @@", line)
    )[[1L]]
    if (length(hunk) == 0L || is.na(file)) next
    start <- as.integer(hunk[[2L]])
    count <- if (nzchar(hunk[[4L]])) as.integer(hunk[[4L]]) else 1L
    # paste0() would turn a deletion hunk's empty line range into "<file>:".
    if (count == 0L) next
    added <- c(added, paste0(file, ":", start + seq_len(count) - 1L))
  }
  added
}

# The test files the diff from `base` to `head` adds, modifies or renames
# into, by file name.
coverage_changed_tests <- function(base, head, root = ".") {
  paths <- coverage_git(
    root, "diff", "--name-only", "-M", "--diff-filter=AMR", base, head,
    "--", "tests/testthat/"
  )
  paths <- paths[dirname(paths) == "tests/testthat"]
  sort(basename(paths)[grepl("^test.*[.][Rr]$", basename(paths))])
}

# Lists the `R/` lines the change from the merge-base of `base` and `head` to
# `head` adds that the test files it edits leave at zero hits. It measures a
# copy of the committed `head`, never the working tree, and runs no covr when
# the change adds no `R/` line or edits no test file. A listed line may run
# under a test file the change did not edit, so the list is advice and the
# result is 0 whether or not it is empty.
coverage_check_changed <- function(base, head, root = ".") {
  commit <- function(revision) {
    coverage_git(
      root, "rev-parse", "--verify", "--quiet", paste0(revision, "^{commit}")
    )
  }
  head <- commit(head)
  base <- coverage_git(root, "merge-base", commit(base), head)
  range <- paste0(substr(base, 1L, 12L), "..", substr(head, 1L, 12L))
  added <- coverage_added_lines(base, head, root)
  if (length(added) == 0L) {
    cat("No R/ line was added in ", range, "; nothing to measure.\n", sep = "")
    return(0L)
  }
  tests <- coverage_changed_tests(base, head, root)
  if (length(tests) == 0L) {
    cat(
      range, " has ", length(added), " added R/ lines, but no test file was ",
      "added or modified, so none was measured; test-coverage in CI gives ",
      "the verdict.\n",
      sep = ""
    )
    return(0L)
  }
  copy <- file.path(
    tempfile("coverage-changed-"), basename(normalizePath(root))
  )
  dir.create(copy, recursive = TRUE)
  on.exit(unlink(dirname(copy), recursive = TRUE), add = TRUE)
  archive <- file.path(dirname(copy), "head.tar")
  coverage_git(root, "archive", "--format=tar", "--output", archive, head)
  if (utils::untar(archive, exdir = copy) != 0L) {
    stop("Coverage could not extract ", head, call. = FALSE)
  }
  filtered <- coverage_filter_test_check(copy, tests)
  writeLines(
    unlist(lapply(filtered$expressions, deparse)), filtered$script
  )
  cov <- coverage_measure(copy, copy)
  lines <- covr::tally_coverage(cov, by = "line")
  zero <- paste0(lines$filename, ":", lines$line)[lines$value == 0L]
  missed <- added[added %in% zero]
  cat("Changed test files: ", paste(tests, collapse = ", "), "\n", sep = "")
  if (length(missed) == 0L) {
    cat("Every added R/ line covr measures ran under them.\n")
    return(0L)
  }
  cat("Added R/ lines the changed test files leave unexecuted:\n")
  writeLines(missed)
  cat(
    "A listed line may still run under a test file this change did not ",
    "edit; test-coverage in CI gives the verdict.\n",
    sep = ""
  )
  0L
}
