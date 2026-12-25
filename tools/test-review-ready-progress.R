# Exercises the real reporter and process boundary with a small disposable
# package. Run from the repository root with the review dependencies installed.
source(".github/scripts/cran-note-policy.R")
source("tools/review-ready-check-lib.R")
source("tools/review-ready-progress.R")
source("tools/review-ready-timing.R")
source("tools/review-ready-priority.R")

local({
  root <- normalizePath(".", winslash = "/")
  workspace <- tempfile("review-ready-progress-smoke-")
  package <- file.path(workspace, "fixture")
  dir.create(file.path(package, "tests", "testthat"), recursive = TRUE)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  writeLines(c(
    "Package: fixture", "Version: 0.0.1", "Title: Progress Fixture",
    "Description: Exercises live progress during source package checks.",
    'Authors@R: person("A", "B", email="a@example.com", role=c("aut", "cre"))',
    "License: GPL-3", "Suggests: testthat, withr", "Config/testthat/edition: 3"
  ), file.path(package, "DESCRIPTION"))
  writeLines(character(), file.path(package, "NAMESPACE"))
  writeLines(
    gsub("marginplyr", "fixture", readLines("tests/testthat.R"), fixed = TRUE),
    file.path(package, "tests", "testthat.R")
  )
  writeLines(
    'test_that("first", expect_true(TRUE))',
    file.path(package, "tests", "testthat", "test-first.R")
  )
  for (i in 1:6) {
    writeLines(
      paste0('test_that("additional ', i, '", expect_true(TRUE))'),
      file.path(
        package, "tests", "testthat", paste0("test-additional-", i, ".R")
      )
    )
  }
  stopifnot(file.copy(
    "tests/testthat/helper-review-timing.R",
    file.path(package, "tests", "testthat", "helper-review-timing.R")
  ))
  # A failed build is reported with what it printed.
  empty <- file.path(workspace, "empty")
  dir.create(empty)
  build <- start_review_ready_build(
    empty, workspace, file.path(R.home("bin"), "R")
  )
  output <- capture.output({
    failed <- tryCatch(
      collect_review_ready_tarball(build), error = conditionMessage
    )
  })
  stopifnot(
    startsWith(failed, "R CMD build failed with status "),
    any(grepl("DESCRIPTION", output, fixed = TRUE))
  )
  # What a finished build left running ends when the build is collected.
  stub <- file.path(workspace, "stub")
  dir.create(stub)
  writeLines(c(
    "#!/bin/sh",
    paste0(
      shQuote(file.path(R.home("bin"), "Rscript")),
      " -e 'writeLines(as.character(Sys.getpid()), \"pid\"); ",
      "file.rename(\"pid\", \"ready\"); Sys.sleep(600)' &"
    ),
    "while [ ! -f ready ]; do sleep 0.1; done", "touch stub_1.tar.gz"
  ), file.path(stub, "R"))
  Sys.chmod(file.path(stub, "R"), "0755")
  invisible(capture.output(collect_review_ready_tarball(
    start_review_ready_build(empty, stub, file.path(stub, "R"))
  )))
  left <- as.integer(readLines(file.path(stub, "ready")))
  deadline <- Sys.time() + 10
  while (left %in% ps::ps_pids() && Sys.time() < deadline) Sys.sleep(0.1)
  stopifnot(!left %in% ps::ps_pids())

  # Both parts' findings are kept, and one that both report counts once.
  part <- function(status, notes = character(), warnings = character(),
                   errors = character()) {
    list(
      status = status, timeout = FALSE, errors = errors,
      warnings = warnings, notes = notes,
      stdout = paste0("part ", status, "\n"), checkdir = paste0("/dir", status)
    )
  }
  merged <- merge_review_ready_results(
    part(0L, notes = c("checking a ... [2s/3s] NOTE\n  /dir0/x",
                       "checking b ... NOTE\n  one", "tests NOTE"),
         warnings = "tests WARNING", errors = "tests ERROR"),
    part(1L, notes = c("checking a ... [4s/9s] NOTE\n\n  /dir1/x",
                       "checking b ... [4s/9s] NOTE\n  one\n  two",
                       "rest NOTE"),
         warnings = "rest WARNING", errors = "rest ERROR")
  )
  stopifnot(
    identical(merged$status, 1L),
    identical(merged$warnings, c("rest WARNING", "tests WARNING")),
    identical(merged$errors, c("rest ERROR", "tests ERROR")),
    identical(merged$notes, c(
      "checking a ... [4s/9s] NOTE\n\n  /dir1/x",
      "checking b ... [4s/9s] NOTE\n  one\n  two", "rest NOTE", "tests NOTE"
    )),
    identical(merged$stdout, "part 1\npart 0\n"),
    "--as-cran" %in% review_ready_check_parts$tests$args,
    # The tests are all that the part running the rest omits.
    identical(
      review_ready_check_parts$rest,
      list(args = c("--as-cran", "--no-tests"), env = character())
    )
  )
  # A part that was killed fails the check, whichever it is.
  for (statuses in list(c(-9L, 0L), c(0L, -9L), c(-9L, 1L), c(NA, 0L))) {
    killed <- lapply(statuses, function(status) {
      result <- part(status)
      # A part killed at its start names no check directory.
      if (!identical(status, 0L)) result$checkdir <- character()
      result
    })
    killed <- merge_review_ready_results(killed[[1L]], killed[[2L]])
    stopifnot(!review_ready_check_outcome(killed, "unpublished")$passed)
  }
  stopifnot(review_ready_check_outcome(
    merge_review_ready_results(part(0L), part(0L)), "unpublished"
  )$passed)
  local({
    source("tools/review-ready-lint.R", local = TRUE)
    files <- list.files("tools", "[.]R$", full.names = TRUE)
    shards <- review_ready_lint_shards(files, 5L)
    stopifnot(
      length(shards) == 5L, all(lengths(shards) > 0L),
      identical(sort(unlist(shards)), sort(files))
    )
  })
  local({
    repo <- file.path(workspace, "lint")
    dir.create(file.path(repo, "R"), recursive = TRUE)
    dir.create(file.path(repo, "tools"))
    stopifnot(file.copy(
      file.path("tools", c("check-nolint.R", "review-ready-lint.R")),
      file.path(repo, "tools")
    ))
    writeLines(
      c("Package: lintfixture", "Version: 0.0.1"),
      file.path(repo, "DESCRIPTION")
    )
    writeLines(character(), file.path(repo, "NAMESPACE"))
    # Reports assignments with `=`, and kills the process that reads `killer`.
    writeLines(c(
      "assignment <- lintr::assignment_linter()",
      "linters <- list(fixture = lintr::Linter(function(source_expression) {",
      '  if (any(grepl("^killer", source_expression$content))) {',
      "    tools::pskill(Sys.getpid(), 9L)",
      "  }",
      "  assignment(source_expression)",
      '}, linter_level = "expression"))'
    ), file.path(repo, ".lintr.R"))
    step <- function(package, tool) {
      writeLines(package, file.path(repo, "R", "one.R"))
      writeLines(tool, file.path(repo, "tools", "two.R"))
      processx::run(
        file.path(R.home("bin"), "Rscript"),
        file.path("tools", "review-ready-lint.R"),
        wd = repo, error_on_status = FALSE, stderr_to_stdout = TRUE,
        env = c("current", LINTR_ERROR_ON_LINT = "true", GITHUB_ACTIONS = "")
      )
    }
    expect_step <- function(result, passed, text) {
      if (!identical(result$status == 0L, passed) ||
            !grepl(text, result$stdout, fixed = TRUE)) {
        cat(result$stdout)
        stop("the lint step did not report: ", text, call. = FALSE)
      }
    }
    expect_step(step("a <- 1", "b <- 1"), TRUE, "Every nolint marker")
    expect_step(step("a = 1", "b <- 1"), FALSE, "R/one.R:1:")
    expect_step(step("a <- 1", "b = 1"), FALSE, "two.R:1:")
    # The larger file is in the first group; the lints are in file order, and
    # each file is linted once.
    larger <- file.path(repo, "R", "two.R")
    writeLines(c("b = 1", rep("# filler", 50L)), larger)
    report <- step("a = 1", "b <- 1")$stdout
    ordered <- regmatches(report, gregexpr("R/[a-z]+[.]R:1:", report))[[1L]]
    unlink(larger)
    stopifnot(identical(ordered, c("R/one.R:1:", "R/two.R:1:")))
    expect_step(
      step("a <- 1", paste0("b <- 1 # no", "lint: line_length_linter.")),
      FALSE, "names line_length_linter, which suppresses no lint"
    )
    expect_step(
      step("killer <- 1", "b <- 1"), FALSE, "A lint process returned no result"
    )
  })
  repos <- review_ready_offline_repos(workspace)
  writeLines(
    'test_that("skipped", skip("fixture all skipped"))',
    file.path(package, "tests", "testthat", "test-skipped.R")
  )
  # The edition-2 teardown queue exercises cleanup after source_file returns.
  cleanup_line <- paste0(
    "local({ local_edition(2); teardown({ Sys.sleep(0.15); ",
    'cat(sprintf("%.9f", as.numeric(Sys.time())), "\\n", ',
    'file=Sys.getenv("FIXTURE_CLEANUP"), append=TRUE) }) })'
  )
  writeLines(c(
    cleanup_line,
    'test_that("cleanup", expect_snapshot(cat("fixture snapshot\\n")))'
  ), file.path(package, "tests", "testthat", "test-cleanup.R"))
  dir.create(file.path(package, "tests", "testthat", "_snaps"))
  writeLines(
    c(
      "# cleanup", "", "    Code", '      cat("fixture snapshot\\n")',
      "    Output", "      fixture snapshot"
    ),
    file.path(package, "tests", "testthat", "_snaps", "cleanup.md")
  )
  modes <- c(
    "pass", "delayed", "fail", "error", "worker", "teardown",
    "startup", "unsupported", "shape", "recorder"
  )
  for (mode in modes) {
    fail <- mode %in% c("fail", "error", "worker", "teardown", "startup")
    helper <- file.path(package, "tests", "testthat", "helper-worker-startup.R")
    setup_line <- paste0(
      'cat(paste("setup", Sys.getpid(), ',
      'sprintf("%.9f", proc.time()[["elapsed"]]), sep="\\t"), "\\n", ',
      'file=paste0(Sys.getenv("FIXTURE_LIFECYCLE"), ".", Sys.getpid()), ',
      "append=TRUE)"
    )
    teardown_line <- paste0(
      'withr::defer({ cat(paste("teardown", Sys.getpid(), ',
      'sprintf("%.9f", proc.time()[["elapsed"]]), sep="\\t"), "\\n", ',
      'file=paste0(Sys.getenv("FIXTURE_LIFECYCLE"), ".", Sys.getpid()), ',
      "append=TRUE); Sys.sleep(0.2) }, envir=.GlobalEnv)"
    )
    writeLines(c("Sys.sleep(0.2)", setup_line, teardown_line), helper)
    if (mode == "startup") {
      writeLines('stop("fixture worker startup failure")', helper)
    }
    expression <- switch(
      mode,
      pass = 'test_that("second", expect_true(TRUE))',
      delayed = 'test_that("second", expect_true(TRUE))',
      shape = 'test_that("second", expect_true(TRUE))',
      fail = 'test_that("second", expect_true(FALSE))',
      error = 'test_that("second", stop("fixture error"))',
      worker = 'test_that("worker exits", quit(status = 17L, save = "no"))',
      teardown = c(
        'withr::defer(stop("fixture teardown failure"), envir = .GlobalEnv)',
        'test_that("second", expect_true(TRUE))'
      ),
      startup = 'test_that("second", expect_true(TRUE))',
      unsupported = 'test_that("second", expect_true(TRUE))',
      recorder = 'test_that("second", expect_true(TRUE))'
    )
    writeLines(
      expression, file.path(package, "tests", "testthat", "test-second.R")
    )
    writeLines(
      review_ready_priority_desc(
        readLines(file.path(package, "DESCRIPTION")),
        c(paste0("additional-", 1:6), "cleanup", "first", "second", "skipped")
      ),
      file.path(package, "DESCRIPTION")
    )
    check_dir <- file.path(workspace, mode)
    timing <- file.path(check_dir, "timing")
    metadata <- list(
      version = 1L, sha = strrep("a", 40L),
      started_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC"),
      scope = "full", reason = "Progress reporter fixture"
    )
    stopifnot(review_ready_timing_prepare(package, timing, metadata))
    saveRDS(metadata, file.path(check_dir, "invocation.rds"))
    recorder <- file.path(root, "tools", "review-ready-timing.R")
    if (mode == "unsupported") {
      text <- readLines(recorder)
      stopifnot(sum(grepl('identical(version, "3.3.2")', text,
                          fixed = TRUE)) == 1L)
      text <- sub(
        'identical(version, "3.3.2")',
        'identical(version, "0.0.0")',
        text,
        fixed = TRUE
      )
      recorder <- file.path(check_dir, "unsupported.R")
      writeLines(text, recorder)
    }
    if (mode == "shape") {
      recorder <- file.path(check_dir, "shape.R")
      text <- readLines(file.path(root, "tools", "review-ready-timing.R"))
      text <- sub(
        'snapshotter <- SubprocessSnapshotReporter$new(snap_dir = "_snaps")',
        "snapshotter <- NULL",
        text,
        fixed = TRUE
      )
      writeLines(text, recorder)
    }
    progress_reporter <- file.path(
      root, "tools", "review-ready-progress-reporter.R"
    )
    if (mode == "delayed") {
      text <- readLines(progress_reporter)
      delayed_line <- paste0(
        '        Sys.sleep(0.2); cat(sprintf("%.9f", as.numeric(Sys.time())), ',
        '"\\n", file=Sys.getenv("FIXTURE_REPLAY"), append=TRUE); ',
        "completed_file <<- filename"
      )
      text <- sub(
        "        completed_file <<- filename", delayed_line, text, fixed = TRUE
      )
      progress_reporter <- file.path(check_dir, "delayed-reporter.R")
      writeLines(text, progress_reporter)
    }
    if (mode == "recorder") {
      blocker <- paste0(
        # Another worker may add a file while this one removes the directory.
        'local({ p <- Sys.getenv("MARGINPLYR_REVIEW_TIMING"); ',
        "while (dir.exists(p)) unlink(p, recursive=TRUE); ",
        'writeLines("blocked", p) })'
      )
      writeLines(blocker, helper)
    }
    polls <- new.env()
    polls$count <- 0L
    count_poll <- function() {
      polls$count <- polls$count + 1L
    }
    output <- capture.output({
      result <- review_ready_progress_check(
        package,
        args = c("--no-manual", "--no-vignettes"),
        build_args = character(),
        check_dir = check_dir,
        error_on = "never",
        repos = repos,
        beside = count_poll,
        env = c(
          TESTTHAT_PARALLEL = "true", TESTTHAT_CPUS = "10", NOT_CRAN = "true",
          MARGINPLYR_REVIEW_TIMING = timing,
          MARGINPLYR_REVIEW_TIMING_HELPER = recorder,
          FIXTURE_CLEANUP = file.path(check_dir, "cleanup.txt"),
          FIXTURE_LIFECYCLE = file.path(check_dir, "lifecycle.tsv"),
          FIXTURE_REPLAY = file.path(check_dir, "replay.txt"),
          MARGINPLYR_REVIEW_PROGRESS_REPORTER = progress_reporter
        )
      )
    })
    # Ten files let native testthat start all ten configured workers.
    stopifnot(
      "Starting 10 test processes." %in% trimws(output),
      polls$count > 1L,
      identical(result$status == 0L, !fail),
      identical(length(result$errors) == 0L, !fail)
    )
    terminal <- c(
      metadata,
      list(
        repository_contracts = "passed",
        status = if (fail) "failed" else "passed",
        heavy_check = if (fail) "failed" else "passed"
      )
    )
    saveRDS(terminal, file.path(check_dir, "result.rds"))
    final_output <- capture.output(review_ready_timing_finish(
      timing, terminal, review_ready_test_transcript(check_dir)
    ))
    cat(final_output, sep = "\n")
    cat("\n")
    if (mode != "recorder") {
      evidence <- readRDS(file.path(timing, "evidence.rds"))
      if (!identical(evidence$eligible, mode %in% c("pass", "delayed"))) {
        cat(review_ready_test_transcript(check_dir), sep = "\n")
        print(list.files(timing, recursive = TRUE))
        for (p in list.files(timing, "[.]disabled$", full.names = TRUE)) {
          cat(readLines(p), sep = "\n")
        }
      }
      stopifnot(identical(evidence$eligible, mode %in% c("pass", "delayed")))
    }
    if (mode %in% c("pass", "delayed")) {
      stopifnot(
        evidence$actual_workers == 10L, nrow(evidence$files) == 10L,
        all(evidence$files$valid_pair), sum(evidence$files$eligible) == 9L,
        evidence$files$all_skipped[evidence$files$file == "test-skipped.R"],
        evidence$files$duration[evidence$files$file == "test-cleanup.R"] >= 0.15
      )
      cleanup <- as.numeric(readLines(file.path(check_dir, "cleanup.txt")))
      end <- subset(
        evidence$observations, file == "test-cleanup.R" & event == "end"
      )
      stopifnot(length(cleanup) == 1L, end$wall >= cleanup)
    }
    if (mode == "pass") {
      proposal <- review_ready_priority_propose(package, check_dir)
      stopifnot(
        proposal$eligible, length(proposal$selected) == 10L,
        "skipped" %in% proposal$selected,
        !file.exists(file.path(proposal$directory, "priority.patch"))
      )
      reject <- function(name, edit = function(path) NULL, verdict = terminal,
                         transcript = review_ready_test_transcript(check_dir)) {
        copy <- file.path(check_dir, name)
        dir.create(copy)
        stopifnot(all(file.copy(list.files(timing, full.names = TRUE), copy)))
        unlink(file.path(copy, "evidence.rds"))
        edit(copy)
        invisible(capture.output(
          review_ready_timing_finish(copy, verdict, transcript)
        ))
        stopifnot(identical(
          readRDS(file.path(copy, "evidence.rds"))$eligible, FALSE
        ))
      }
      reject("duplicate", function(path) {
        log <- list.files(path, "[.]tsv$", full.names = TRUE)
        log <- log[basename(log) != "file-results.tsv"][[1L]]
        cat(readLines(log)[[1L]], "\n", file = log, append = TRUE)
      })
      reject("incomplete", function(path) {
        log <- list.files(path, "^[0-9]+[.]tsv$", full.names = TRUE)[[1L]]
        writeLines(head(readLines(log), -1L), log)
      })
      reject("truncated", function(path) {
        log <- list.files(path, "^[0-9]+[.]tsv$", full.names = TRUE)[[1L]]
        bytes <- readBin(log, "raw", n = file.info(log)$size)
        writeBin(head(bytes, -1L), log)
      })
      reject("malformed", function(path) {
        log <- list.files(path, "^[0-9]+[.]tsv$", full.names = TRUE)[[1L]]
        cat("end\tunknown.R\t1\tNaN\t-1\n", file = log, append = TRUE)
      })
      reject("count", transcript = "Starting 4 test processes.")
      reject(
        "cancelled", verdict = modifyList(terminal, list(status = "cancelled"))
      )
      reject(
        "stale-sha",
        verdict = modifyList(terminal, list(sha = strrep("b", 40L)))
      )
      blocked <- file.path(timing, "evidence.rds")
      unlink(blocked)
      dir.create(blocked)
      diagnostic <- capture.output(review_ready_timing_finish(
        timing, terminal, review_ready_test_transcript(check_dir)
      ))
      stopifnot(
        any(grepl("Review-ready timing disabled:", diagnostic, fixed = TRUE)),
        dir.exists(blocked)
      )
      unlink(blocked, recursive = TRUE)
    }
    if (mode == "delayed") {
      replay <- as.numeric(readLines(file.path(check_dir, "replay.txt")))
      stopifnot(
        length(replay) == 10L,
        any(subset(evidence$observations, event == "end")$wall < min(replay))
      )
    }
    if (mode %in% c("pass", "delayed")) {
      lifecycle_files <- list.files(
        check_dir, "^lifecycle[.]tsv[.][0-9]+$", full.names = TRUE
      )
      lifecycle <- do.call(rbind, lapply(lifecycle_files, function(path) {
        read.delim(
          path, header = FALSE, col.names = c("phase", "pid", "elapsed")
        )
      }))
      for (pid in unique(evidence$observations$pid)) {
        interval <- evidence$observations[evidence$observations$pid == pid, ]
        setup <- lifecycle$elapsed[
          lifecycle$pid == pid & lifecycle$phase == "setup"
        ]
        teardown <- lifecycle$elapsed[
          lifecycle$pid == pid & lifecycle$phase == "teardown"
        ]
        stopifnot(
          length(setup) == 1L, length(teardown) == 1L,
          all(interval$elapsed >= setup), all(interval$elapsed <= teardown)
        )
      }
    }
    if (mode %in% c("unsupported", "shape", "recorder")) {
      transcript <- review_ready_test_transcript(check_dir)
      stopifnot(any(grepl(
        "Review-ready timing disabled:", c(transcript, final_output),
        fixed = TRUE
      )))
    }
    unlink(helper)
    if (mode == "worker") {
      exited <- any(grepl(
        "testthat subprocess exited in file 'test-second.R'", output,
        fixed = TRUE
      ))
      # callr reports the closed connection instead of the exit status when the
      # worker is still alive as its connection closes.
      cause <- any(grepl(paste0(
        "R session (crashed with exit code 17|",
        "closed the process connection, killed)"
      ), output))
      if (!(exited && cause)) cat(output, sep = "\n")
      stopifnot(
        "worker exit was not forwarded" = exited,
        "worker exit cause was not forwarded" = cause
      )
      next
    }
    if (mode == "teardown") {
      stopifnot(
        any(grepl(
          "At least one parallel worker failed to run teardown", output,
          fixed = TRUE
        )),
        any(grepl("fixture teardown failure", output, fixed = TRUE))
      )
      next
    }
    if (mode == "startup") {
      stopifnot(
        any(grepl("testthat subprocess failed to start", output, fixed = TRUE)),
        any(grepl("fixture worker startup failure", output, fixed = TRUE))
      )
      next
    }
    events <- readLines(file.path(check_dir, "test-progress.tsv"))
    expected_done <- paste0(
      "done\t",
      c(
        paste0("test-additional-", 1:6, ".R"),
        "test-first.R", "test-second.R", "test-skipped.R", "test-cleanup.R"
      )
    )
    stopifnot(
      identical(events[[1L]], "total\t10"),
      setequal(events[startsWith(events, "done\t")], expected_done),
      identical(tail(events, 1L), "finished")
    )
    if (mode == "unsupported") {
      # Saved output must not change the native transcript's test verdict.
      native <- list.files(
        check_dir, "^testthat[.]Rout$", recursive = TRUE, full.names = TRUE
      )
      stopifnot(
        length(native) == 1L,
        file.copy(native, paste0(native, ".save"))
      )
    }
    transcript <- review_ready_test_transcript(check_dir)
    tally <- if (fail) {
      "[ FAIL 1 | WARN 0 | SKIP 1 | PASS 8 ]"
    } else {
      "[ FAIL 0 | WARN 0 | SKIP 1 | PASS 9 ]"
    }
    stopifnot(tally %in% trimws(transcript))
  }
  cat("Real progress reporter and process checks passed.\n")
})
