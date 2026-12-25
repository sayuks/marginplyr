# Public-command contracts use disposable Git repositories and real OS locks.
# External tools, process inspection and the account-home adapter use
# replacements.
source("tools/review-ready-priority.R")
local({
  root <- normalizePath(".", winslash = "/")
  workspace <- tempfile("review-ready-process-")
  dir.create(workspace)
  workspace <- normalizePath(workspace, winslash = "/")
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  library <- file.path(workspace, "library")
  dir.create(library)
  rscript <- file.path(R.home("bin"), "Rscript")
  run_state <- new.env(parent = emptyenv())
  run_state$runs <- list()
  captured <- new.env(parent = emptyenv())
  on.exit(
    for (run in run_state$runs) {
      if (run$is_alive()) run$kill_tree()
      run$wait()
    },
    add = TRUE,
    after = FALSE
  )
  expect <- function(value, label) {
    if (!isTRUE(value)) stop(label, call. = FALSE)
  }
  command <- function(program, args, wd = workspace, env = NULL) {
    processx::run(program, args, wd = wd, env = env, error_on_status = TRUE)
  }
  git <- function(repo, ...) trimws(command("git", c(...), repo)$stdout)
  install_tool <- function(name, code, exports) {
    path <- file.path(workspace, name)
    dir.create(file.path(path, "R"), recursive = TRUE)
    writeLines(
      c(
        paste("Package:", name),
        "Version: 99.0.0",
        "Title: External Tool Fixture",
        "Description: A disposable external tool for process contracts.",
        "License: GPL-3",
        paste0(
          'Authors@R: person("A", "B", email="a@example.com", ',
          'role=c("aut", "cre"))'
        )
      ),
      file.path(path, "DESCRIPTION")
    )
    writeLines(paste0("export(", exports, ")"), file.path(path, "NAMESPACE"))
    writeLines(code, file.path(path, "R", "tool.R"))
    command(
      file.path(R.home("bin"), "R"),
      c(
        "CMD", "INSTALL", "--no-byte-compile",
        paste0("--library=", library), path
      )
    )
  }
  install_tool("spelling", c(
    "spell_check_package <- function(...) {",
    '  cat("fixture spelling executed\\n")',
    paste0(
      '  if (Sys.getenv("FIXTURE_LARGE_OUTPUT") == "true") ',
      'cat(strrep("fixture stdout payload\\n", 65536L))'
    ),
    '  ready <- Sys.getenv("FIXTURE_OUTPUT_READY")',
    '  if (nzchar(ready)) writeLines("ready", ready)',
    paste0(
      '  if (file.exists("spelling-failure")) ',
      'return(data.frame(word="failure"))'
    ),
    '  baseline_ready <- Sys.getenv("FIXTURE_BASELINE_READY")',
    '  baseline_release <- Sys.getenv("FIXTURE_BASELINE_RELEASE")',
    '  if (nzchar(baseline_ready)) writeLines("ready", baseline_ready)',
    paste0(
      "  while (nzchar(baseline_release) && !file.exists(baseline_release)) ",
      "Sys.sleep(0.05)"
    ),
    "  data.frame()",
    "}"
  ), "spell_check_package")
  install_tool("pkgload", c(
    paste0(
      "load_all <- function(...) { options(fixture.loaded=TRUE); ",
      'cat("fixture package loaded\\n") }'
    )
  ), "load_all")
  install_tool("lintr", c(
    "lint_package <- function(...) {",
    paste0(
      '  stopifnot(isTRUE(getOption("fixture.loaded")), ',
      'Sys.getenv("LINTR_ERROR_ON_LINT") == "true")'
    ),
    '  cat("fixture package-aware lintr executed\\n")',
    "}",
    "lint_dir <- function(path = \".\", ...) {",
    paste0(
      '  stopifnot(identical(path, "tools"), ',
      'isTRUE(getOption("fixture.loaded")), ',
      'Sys.getenv("LINTR_ERROR_ON_LINT") == "true")'
    ),
    '  cat("fixture tools lintr executed\\n")',
    '  if (file.exists("tools-lint-failure")) {',
    '    stop("fixture tools lintr failed", call. = FALSE)',
    "  }",
    "}"
  ), c("lint_package", "lint_dir"))
  install_tool("roxygen2", c(
    ".onLoad <- function(...) {",
    paste0(
      '  if (Sys.getenv("FIXTURE_MISSING_ROXYGEN") == "true") ',
      'stop("fixture roxygen unavailable")'
    ),
    "}",
    "roxygenise <- function(...) {",
    '  cat("fixture roxygen executed\\n")',
    '  mode <- Sys.getenv("FIXTURE_ROXYGEN")',
    paste0(
      '  if (mode == "failure") { writeLines("partial help", ',
      '"man/fixture.Rd"); stop("fixture generation failed") }'
    ),
    '  if (mode == "changed") writeLines("regenerated help", "man/fixture.Rd")',
    '  if (mode == "added") writeLines("added help", "man/added.Rd")',
    '  if (mode == "deleted") unlink("man/fixture.Rd")',
    '  if (mode == "namespace") writeLines("export(new_export)", "NAMESPACE")',
    paste0(
      '  if (mode == "description") cat("RoxygenNote: 99.0.0\\n", ',
      'file = "DESCRIPTION", append = TRUE)'
    ),
    '  if (mode == "source") writeLines("changed <- TRUE", "R/fixture.R")',
    "}"
  ), "roxygenise")
  args <- commandArgs(trailingOnly = TRUE)
  baseline_only <- "--baseline-only" %in% args
  bin <- file.path(workspace, "bin")
  dir.create(bin)
  writeLines(
    c("#!/bin/sh", "echo 'fixture jarl executed'", "test ! -f jarl-failure"),
    file.path(bin, "jarl")
  )
  Sys.chmod(file.path(bin, "jarl"), "0755")
  writeLines(
    c("#!/bin/sh", "echo '99.0.0'"),
    file.path(bin, "quarto")
  )
  Sys.chmod(file.path(bin, "quarto"), "0755")
  if ("--source-only" %in% args || baseline_only) {
    writeLines(
      c("#!/bin/sh", "echo 'fixture pdflatex 99.0.0'"),
      file.path(bin, "pdflatex")
    )
    Sys.chmod(file.path(bin, "pdflatex"), "0755")
  }
  account <- file.path(workspace, "account")
  dir.create(account)
  # LANGUAGE keeps base R diagnostics untranslated, so a case may pin their
  # text whatever the caller's locale.
  env <- c(
    R_LIBS = paste(c(library, .libPaths()), collapse = .Platform$path.sep),
    PATH = paste(bin, Sys.getenv("PATH"), sep = .Platform$path.sep),
    TESTTHAT_PARALLEL = "false",
    LANGUAGE = "en"
  )
  make_repo <- function(name, account_home = account) {
    repo <- file.path(workspace, name)
    dir.create(repo)
    paths <- c(
      "tools/review-ready.R",
      "tools/duckdb-json.R",
      "tools/review-ready-check-lib.R",
      "tools/review-ready-fifo.R",
      "tools/review-ready-lint.R",
      "tools/review-ready-progress.R",
      "tools/review-ready-progress-reporter.R",
      "tools/review-ready-timing.R",
      "tools/review-ready-priority.R",
      "tools/dependency-requirements.R",
      "tools/required-test-suggests.R",
      "tools/repository-contracts.R",
      ".github/scripts/cran-note-policy.R",
      "inst/suggests/guard.R"
    )
    for (relative in paths) {
      dir.create(
        dirname(file.path(repo, relative)),
        recursive = TRUE,
        showWarnings = FALSE
      )
      expect(
        file.copy(file.path(root, relative), file.path(repo, relative)),
        relative
      )
    }
    workflow_files <- list.files(
      file.path(root, ".github/workflows"),
      full.names = FALSE
    )
    for (relative in c("tools/ci-workflow-contracts.json", workflow_files)) {
      if (!grepl("/", relative, fixed = TRUE)) {
        relative <- file.path(".github/workflows", relative)
      }
      dir.create(
        dirname(file.path(repo, relative)),
        recursive = TRUE,
        showWarnings = FALSE
      )
      expect(
        file.copy(file.path(root, relative), file.path(repo, relative)),
        relative
      )
    }
    runner <- file.path(repo, "tools/review-ready-check-lib.R")
    text <- readLines(runner)
    account_expr <- 'path.expand(paste0("~", Sys.info()[["user"]]))'
    expect(
      sum(grepl(account_expr, text, fixed = TRUE)) == 1L,
      paste(
        "fixture must replace exactly one account-home adapter before",
        "invoking the runner"
      )
    )
    text <- sub(
      account_expr,
      encodeString(account_home, quote = '"'),
      text,
      fixed = TRUE
    )
    writeLines(text, runner)
    writeLines(
      c(
        "Package: fixture",
        "Version: 0.0.1",
        "Title: Process Fixture",
        paste(
          "Description: Exercises the repository command in a disposable",
          "package."
        ),
        paste0(
          'Authors@R: person("A", "B", email="a@example.com", ',
          'role=c("aut", "cre"))'
        ),
        "License: GPL-3",
        "Suggests: testthat, stats, processx",
        "Config/testthat/edition: 3",
        "Config/marginplyr/cran-status: unpublished",
        paste(
          "Config/Needs/review: digest, filelock, jsonlite, lintr, pkgload,",
          "processx, ps, R6, rcmdcheck, roxygen2, spelling, testthat, yaml"
        )
      ),
      file.path(repo, "DESCRIPTION")
    )
    writeLines(character(), file.path(repo, "NAMESPACE"))
    writeLines(
      c(
        "check_nolint <- function(root, files) NULL",
        "nolint_candidate_files <- function(root) character()",
        "check_nolint_main <- function(load = TRUE, inert = NULL) {",
        '  stopifnot(!load, isTRUE(getOption("fixture.loaded")))',
        '  cat("fixture nolint check executed\\n")',
        "0L",
        "}"
      ),
      file.path(repo, "tools", "check-nolint.R")
    )
    writeLines(c("/.review-ready/"), file.path(repo, ".gitignore"))
    writeLines(
      c("^\\.review-ready$", "^tools$", "^\\.github$"),
      file.path(repo, ".Rbuildignore")
    )
    dir.create(file.path(repo, "tests", "testthat"), recursive = TRUE)
    expect(
      file.copy(
        file.path(root, "tests/testthat/helper-review-timing.R"),
        file.path(repo, "tests/testthat/helper-review-timing.R")
      ),
      "common timing helper"
    )
    writeLines(
      "optional_suggest_spec <- function() list(stats = TRUE)",
      file.path(repo, "tests", "testthat", "helper-optional-backends.R")
    )
    writeLines(
      gsub(
        "marginplyr",
        "fixture",
        readLines(file.path(root, "tests/testthat.R")),
        fixed = TRUE
      ),
      file.path(repo, "tests", "testthat.R")
    )
    writeLines(
      paste0(
        'test_that("committed revision", expect_identical(',
        'readLines(system.file("revision.txt", package="fixture")), ',
        '"submitted"))'
      ),
      file.path(repo, "tests", "testthat", "test-revision.R")
    )
    for (i in 1:8) {
      writeLines(
        paste0('test_that("additional ', i, '", expect_true(TRUE))'),
        file.path(
          repo, "tests", "testthat", paste0("test-additional-", i, ".R")
        )
      )
    }
    writeLines(
      c(
        'test_that("owned child", {',
        '  release <- Sys.getenv("FIXTURE_RELEASE")',
        "  if (nzchar(release)) local({",
        paste0(
          '    child <- processx::process$new(file.path(R.home("bin"),',
          '"Rscript"), c("-e","Sys.sleep(600)"), cleanup_tree=TRUE, ',
          "supervise=TRUE)"
        ),
        paste0(
          "    on.exit({ if(child$is_alive()) child$kill_tree(); ",
          "child$wait() })"
        ),
        '    ready <- Sys.getenv("FIXTURE_READY")',
        '    pending <- paste0(ready, ".pending")',
        paste0(
          "    writeLines(c(as.character(child$get_pid()), tempdir(), ",
          'tools::R_user_dir("fixture","cache")), pending)'
        ),
        paste0(
          "    if (!file.rename(pending, ready)) ",
          'stop("fixture ready signal was not published")'
        ),
        "    while (!file.exists(release)) Sys.sleep(0.05)",
        "  })",
        "  expect_true(TRUE)",
        "})"
      ),
      file.path(repo, "tests", "testthat", "test-owned-child.R")
    )
    priority <- c(paste0("additional-", 1:8), "owned-child", "revision")
    writeLines(
      review_ready_priority_desc(
        readLines(file.path(repo, "DESCRIPTION")),
        priority
      ),
      file.path(repo, "DESCRIPTION")
    )
    writeLines("submitted", file.path(repo, "inst", "revision.txt"))
    # Only the part of the check without the tests runs an example.
    dir.create(file.path(repo, "man"))
    writeLines(
      c(
        "\\name{held}", "\\alias{held}", "\\title{Held example}",
        "\\description{Holds the check open where a fixture asks for it.}",
        "\\examples{",
        'ready <- Sys.getenv("FIXTURE_EXAMPLE_READY")',
        "if (nzchar(ready)) {",
        "  writeLines(as.character(Sys.getpid()), ready)",
        "  Sys.sleep(600)",
        "}",
        "}"
      ),
      file.path(repo, "man", "held.Rd")
    )
    dir.create(file.path(repo, "investigation"))
    writeLines("note <- TRUE", file.path(repo, "investigation", "note.R"))
    git(repo, "init", "--quiet")
    git(repo, "config", "user.email", "fixture@example.com")
    git(repo, "config", "user.name", "Fixture")
    git(repo, "add", ".")
    git(repo, "commit", "--quiet", "-m", "fixture")
    repo
  }
  start <- function(repo, scope = "source", extra = character()) {
    cat(
      "Runner fixture: ", basename(repo), " --scope ", scope, "\n",
      sep = ""
    )
    flush.console()
    values <- Sys.getenv()
    values <- values[names(values) != "QUARTO_PATH"]
    values[names(env)] <- env
    values[names(extra)] <- extra
    run <- processx::process$new(
      rscript,
      c(
        "tools/review-ready.R", "--scope", scope,
        "--reason", "fixture explicit judgment"
      ),
      wd = repo,
      env = values,
      stdout = "|",
      stderr = "2>&1",
      cleanup_tree = TRUE,
      supervise = TRUE
    )
    run_state$runs[[length(run_state$runs) + 1L]] <- run
    run
  }
  drain_output <- function(run, timeout = 0L) {
    run$poll_io(timeout)
    key <- as.character(run$get_pid())
    captured[[key]] <- c(captured[[key]], run$read_output())
    invisible(NULL)
  }
  collected_output <- function(run) {
    paste0(captured[[as.character(run$get_pid())]], collapse = "")
  }
  fail_command <- function(run, label, output = collected_output(run)) {
    cat(output, "\n", sep = "")
    stop(label, call. = FALSE)
  }
  finish <- function(run, status = 0L, timeout = 120000L) {
    deadline <- Sys.time() + timeout / 1000
    repeat {
      drain_output(run, 50L)
      if (!run$is_alive() || Sys.time() >= deadline) break
    }
    timed_out <- run$is_alive()
    if (timed_out) {
      run$kill_tree()
      run$wait()
      fail_command(
        run,
        paste0(
          "Command timed out after ", timeout / 1000,
          " seconds; expected status ", status,
          ", actual status ", run$get_exit_status(), "."
        )
      )
    }
    run$wait()
    output <- paste0(collected_output(run), run$read_all_output())
    captured[[as.character(run$get_pid())]] <- NULL
    if (!identical(run$get_exit_status(), status)) {
      fail_command(
        run,
        paste0(
          "Command failed: expected status ", status,
          ", actual status ", run$get_exit_status(), "."
        ),
        output
      )
    }
    output
  }
  artifact_directory <- function(output) {
    lines <- strsplit(output, "\n", fixed = TRUE)[[1L]]
    directory <- sub(
      "^Artifacts: ", "", grep("^Artifacts: ", lines, value = TRUE)
    )
    expect(
      length(directory) == 1L,
      "command names exactly one artifact directory"
    )
    directory
  }
  result_record <- function(output) {
    readRDS(file.path(artifact_directory(output), "result.rds"))
  }
  source("tools/fixtures/workflow-contract-cases.R", local = TRUE)
  source("tools/fixtures/review-dependency-contract-cases.R", local = TRUE)
  source("tools/fixtures/patch-leftover-cases.R", local = TRUE)
  cases <- if (baseline_only) {
    list()
  } else if ("--dependency-contracts-only" %in% args) {
    review_dep_contract_cases()
  } else if ("--workflow-contracts-only" %in% args) {
    workflow_contract_cases()
  } else {
    wf <- workflow_contract_cases()
    dep <- review_dep_contract_cases()
    left <- patch_leftover_cases()
    c(
      stats::setNames(wf, paste0("workflow-", names(wf))),
      stats::setNames(dep, paste0("dependency-", names(dep))),
      stats::setNames(left, paste0("leftover-", names(left)))
    )
  }
  for (name in names(cases)) {
    contracts <- make_repo(paste0("contract-", name))
    cases[[name]]$edit(contracts)
    git(contracts, "add", "-A")
    git(contracts, "commit", "--allow-empty", "-qm", name)
    sha <- git(contracts, "rev-parse", "HEAD")
    for (scope in c("source", "full")) {
      # Successful full behavior belongs to the retained real heavy fixtures
      # below.
      if (scope == "full" && is.null(cases[[name]]$diagnostic)) next
      status <- if (is.null(cases[[name]]$diagnostic)) 0L else 1L
      output <- finish(start(contracts, scope), status)
      record <- result_record(output)
      stage <- if (!is.null(cases[[name]]$local_stage)) {
        cases[[name]]$local_stage
      } else {
        if (status == 0L) "passed" else "failed"
      }
      expect(
        identical(record$sha, sha) &&
          identical(record$scope, scope) &&
          identical(record$repository_contracts, stage) &&
          (
            stage == "not-run" ||
              grepl(
                "==> Repository contract consistency",
                output,
                fixed = TRUE
              )
          ),
        "repository contract outcome identifies its pinned SHA, scope and stage"
      )
      diagnostic <- if (is.null(cases[[name]]$local_diagnostic)) {
        cases[[name]]$diagnostic
      } else {
        cases[[name]]$local_diagnostic
      }
      if (status != 0L) {
        forbidden <- paste0(
          "Waiting for heavy|Build source tarball|",
          "Source-tarball R CMD check|fixture roxygen executed|",
          "fixture spelling executed"
        )
        expect(
          grepl(diagnostic, output, fixed = TRUE) && !grepl(forbidden, output),
          paste(
            "contract drift fails before package work or heavy admission:",
            name, scope
          )
        )
      }
      for (leftover in cases[[name]]$names) {
        expect(
          grepl(leftover, output, fixed = TRUE),
          paste("the contract failure names", leftover)
        )
      }
      if (status == 0L) {
        expect(
          identical(record$heavy_check, "omitted") &&
            grepl(
              "Package build/check, the complete suite and snapshots omitted",
              output,
              fixed = TRUE
            ),
          "legal source controls explicitly record heavy omissions"
        )
      }
      expect(
        identical(
          git(contracts, "status", "--porcelain=v1", "--untracked-files=all"),
          ""
        ) &&
          identical(git(contracts, "rev-parse", "HEAD"), sha),
        "contract checks never repair committed inputs"
      )
      state <- file.path(account, ".local/state/marginplyr/review-ready-fifo")
      expect(
        !dir.exists(state),
        "contract failures and source controls never request shared admission"
      )
    }
  }
  contract_flags <- c(
    "--workflow-contracts-only",
    "--dependency-contracts-only"
  )
  if (any(contract_flags %in% commandArgs(trailingOnly = TRUE))) {
    cat("Repository contract public-command fixtures passed.\n")
    return(invisible(NULL))
  }
  if (!baseline_only) {
    missing_repo <- make_repo("missing-priority")
    writeLines(
      'test_that("new file", expect_true(TRUE))',
      file.path(missing_repo, "tests", "testthat", "test-new.R")
    )
    git(missing_repo, "add", ".")
    git(missing_repo, "commit", "-qm", "unregistered test")
    for (scope in c("source", "full")) {
      rejected <- finish(start(missing_repo, scope), 1L)
      expect(
        grepl("missing registrations: new", rejected, fixed = TRUE) &&
          !grepl(
            paste0(
              "==> Test dependency syntax|Waiting for heavy|",
              "Source-tarball R CMD check"
            ),
            rejected
          ),
        "both scopes reject missing registration before baseline or admission"
      )
      # The record helpers are defined with the first source run below.
      missing_record <- readLines(
        file.path(artifact_directory(rejected), "record.md")
      )
      expect(
        sum(grepl(": not run$", missing_record)) == 7L &&
          any(missing_record == "Terminal outcome: failed (exit 1)"),
        paste(
          "a run rejected before any check records the contract and six checks",
          "as not run"
        )
      )
      expect(
        identical(git(missing_repo, "status", "--porcelain"), ""),
        "registration validation never repairs submitted source"
      )
    }
    duplicate_repo <- make_repo("duplicate-priority")
    writeLines(
      review_ready_priority_desc(
        readLines(file.path(duplicate_repo, "DESCRIPTION")),
        c("revision", "additional-1", "revision")
      ),
      file.path(duplicate_repo, "DESCRIPTION")
    )
    git(duplicate_repo, "add", "DESCRIPTION")
    git(duplicate_repo, "commit", "-qm", "concurrent duplicate registrations")
    duplicate_sha <- git(duplicate_repo, "rev-parse", "HEAD")
    for (scope in c("source", "full")) {
      rejected <- finish(start(duplicate_repo, scope), 1L)
      expect(
        grepl("revision (positions 1, 3)", rejected, fixed = TRUE) &&
          grepl(duplicate_sha, rejected, fixed = TRUE) &&
          identical(result_record(rejected)$status, "failed") &&
          !grepl(
            paste0(
              "Waiting for heavy|Source-tarball R CMD check|",
              "fixture spelling executed"
            ),
            rejected
          ),
        paste(
          "both scopes reject duplicate submitted metadata before heavy",
          "admission without source edits"
        )
      )
      expect(
        identical(git(duplicate_repo, "status", "--porcelain"), "") &&
          identical(git(duplicate_repo, "rev-parse", "HEAD"), duplicate_sha),
        "duplicate preflight preserves the committed source and SHA"
      )
    }

    if ("--priority-only" %in% commandArgs(trailingOnly = TRUE)) {
      return(invisible(NULL))
    }
  }
  check_test_timeout <- function(repo) {
    writeLines(
      'test_that("timeout", { Sys.sleep(30); expect_true(TRUE) })',
      file.path(repo, "tests", "testthat", "test-timeout.R")
    )
    writeLines(
      review_ready_priority_desc(
        readLines(file.path(repo, "DESCRIPTION")),
        c(paste0("additional-", 1:8), "owned-child", "revision", "timeout")
      ),
      file.path(repo, "DESCRIPTION")
    )
    git(repo, "add", ".")
    git(repo, "commit", "--quiet", "-m", "timeout fixture")
    timed <- finish(
      start(repo, "full", c(`_R_CHECK_TESTS_ELAPSED_TIMEOUT_` = "2")),
      1L
    )
    expect(
      grepl(
        "elapsed time limit|timed out|TIMEOUT",
        timed,
        ignore.case = TRUE
      ) &&
        grepl("Source-tarball R CMD check", timed, fixed = TRUE) &&
        !grepl("missing registrations", timed, fixed = TRUE),
      "native R timeout is visible and fails terminal verdict"
    )
  }
  if ("--timeout-only" %in% commandArgs(trailingOnly = TRUE)) {
    check_test_timeout(make_repo("timeout-only"))
    return(invisible(NULL))
  }

  repo <- make_repo("first")
  output <- finish(start(repo))
  expect(
    all(vapply(
      c(
        "Test dependency syntax",
        "Required test Suggests",
        "fixture roxygen executed",
        "fixture spelling executed",
        "fixture jarl executed",
        "fixture package loaded",
        "fixture package-aware lintr executed",
        "fixture tools lintr executed",
        "fixture nolint check executed",
        "fixture explicit judgment",
        git(repo, "rev-parse", "HEAD")
      ),
      grepl,
      logical(1),
      x = output,
      fixed = TRUE
    )),
    "source executes six checks and records its scope/reason/SHA"
  )
  expect(
    grepl(
      paste0(
        "Package build/check, the complete suite and snapshots omitted: ",
        "fixture explicit judgment"
      ),
      output,
      fixed = TRUE
    ),
    paste(
      "source explicitly records package build/check, complete suite and",
      "snapshots omission"
    )
  )
  expect(
    !grepl("Waiting for heavy", output, fixed = TRUE),
    "source never requests admission"
  )
  labels <- c(
    "==> Test dependency syntax",
    "==> Required test Suggests",
    "==> Documentation consistency",
    "==> Package spelling",
    "==> jarl",
    "==> package-aware lintr"
  )
  positions <- vapply(
    labels,
    function(label) regexpr(label, output, fixed = TRUE)[[1L]],
    integer(1)
  )
  expect(
    all(positions > 0L) && all(diff(positions) > 0L),
    "six checks run in the required order"
  )
  expect(
    identical(
      git(repo, "status", "--porcelain=v1", "--untracked-files=all"),
      ""
    ),
    "successful generation preserves the submitting worktree"
  )
  artifacts <- artifact_directory(output)
  expect(
    file.exists(file.path(artifacts, "source", "inst", "revision.txt")) &&
      !file.exists(file.path(artifacts, "source", "investigation")) &&
      !file.exists(file.path(artifacts, "source.tar")) &&
      !file.exists(file.path(artifacts, "documentation-before")),
    paste(
      "a successful run keeps one extracted tree without investigation/,",
      "its archive or a preserved copy"
    )
  )

  # The record's lines: design/agents/pr.md's template is the one authority for
  # their labels, and the runner keeps its own copy of them.
  record_template <- local({
    lines <- readLines("design/agents/pr.md")
    start_line <- grep("^### Illustrative verification comment$", lines)
    expect(length(start_line) == 1L, "pr.md has one verification template")
    fences <- grep("^```", lines)
    opening <- fences[fences > start_line][[1L]]
    closing <- fences[fences > opening][[1L]]
    lines[(opening + 1L):(closing - 1L)]
  })
  record_label <- function(line) sub(": .*$", "", line)
  agent_labels <- c(
    "Comparison baseline/target SHAs and basis",
    "Consumers/effects and change-specific checks",
    "Execution handle",
    "NOTE dispositions"
  )
  record_lines <- function(output) {
    path <- file.path(artifact_directory(output), "record.md")
    expect(file.exists(path), "a run with a run directory writes record.md")
    lines <- readLines(path)
    expect(
      identical(
        vapply(lines, record_label, character(1), USE.NAMES = FALSE),
        vapply(record_template, record_label, character(1), USE.NAMES = FALSE)
      ),
      "record.md carries pr.md's template labels, in its order"
    )
    template_labels <- vapply(record_template, record_label, character(1))
    agent_lines <- record_template[template_labels %in% agent_labels]
    expect(
      length(agent_lines) == length(agent_labels) &&
        all(agent_lines %in% lines),
      "the four agent-owned lines are the template's own placeholders"
    )
    lines
  }
  record_value <- function(lines, label) {
    prefix <- paste0(label, ": ")
    line <- lines[startsWith(lines, prefix)]
    expect(length(line) == 1L, paste("record.md has one", label, "line"))
    substring(line, nchar(prefix) + 1L)
  }
  check_labels <- c(
    "Test dependency-declaration scan",
    "Required optional test Suggests presence/version",
    "Roxygen regeneration and committed-source consistency",
    "Package spelling",
    "jarl check .",
    "Package-aware lintr after pkgload::load_all()"
  )
  contract_label <- paste0(
    "Repository contract consistency ",
    "(workflow, review dependencies and patch leftovers)"
  )
  source_omission <- paste0(
    "package build/check, complete suite and snapshots omitted"
  )
  expect_outcomes <- function(lines, contract, checks, label) {
    actual_checks <- unname(vapply(
      check_labels,
      function(name) record_value(lines, name),
      character(1)
    ))
    expect(
      identical(record_value(lines, contract_label), contract) &&
        identical(actual_checks, checks),
      paste(label, "records the contract and six check outcomes")
    )
  }
  passed_lines <- record_lines(output)
  expect(
    identical(
      record_value(passed_lines, "Submitted SHA"),
      git(repo, "rev-parse", "HEAD")
    ) &&
      identical(record_value(passed_lines, "Scope"), "source") &&
      identical(
        record_value(passed_lines, "Reason"),
        "fixture explicit judgment"
      ) &&
      identical(
        record_value(passed_lines, "Heavy verification"),
        source_omission
      ) &&
      identical(record_value(passed_lines, "Terminal outcome"), "passed") &&
      identical(
        record_value(passed_lines, "Artifact directory"),
        paste0(".review-ready/runs/", basename(artifacts), "/")
      ),
    "a passing source run fills the lines the runner owns"
  )
  expect_outcomes(
    passed_lines,
    "passed",
    rep("passed", 6L),
    "a passing source run"
  )
  console_lines <- strsplit(output, "\n", fixed = TRUE)[[1L]]
  console_lines <- console_lines[nzchar(console_lines)]
  expect(
    grepl("record.md", tail(console_lines, 1L), fixed = TRUE),
    "the console's last line names the record"
  )
  expect(
    identical(
      names(readRDS(file.path(artifacts, "result.rds"))),
      c(
        "version", "sha", "started_utc", "scope", "reason",
        "repository_contracts", "status", "heavy_check"
      )
    ),
    "the record leaves result.rds's fields as they were"
  )
  for (stage in c("jarl", "scan", "tools-lint")) {
    stopped_repo <- make_repo(paste0("record-", stage))
    if (stage == "jarl") {
      file.create(file.path(stopped_repo, "jarl-failure"))
    } else if (stage == "tools-lint") {
      file.create(file.path(stopped_repo, "tools-lint-failure"))
    } else {
      writeLines(
        'test_that("undeclared", neverdeclaredfixture::missing())',
        file.path(stopped_repo, "tests", "testthat", "test-undeclared.R")
      )
      writeLines(
        review_ready_priority_desc(
          readLines(file.path(stopped_repo, "DESCRIPTION")),
          c(paste0("additional-", 1:8), "owned-child", "revision", "undeclared")
        ),
        file.path(stopped_repo, "DESCRIPTION")
      )
    }
    git(stopped_repo, "add", ".")
    git(stopped_repo, "commit", "--quiet", "-m", "baseline stops here")
    stopped <- record_lines(finish(start(stopped_repo), 1L))
    expected_checks <- if (stage == "jarl") {
      c(rep("passed", 4L), "failed", "not run")
    } else if (stage == "tools-lint") {
      c(rep("passed", 5L), "failed")
    } else {
      c("failed", rep("not run", 5L))
    }
    expect_outcomes(
      stopped,
      "passed",
      expected_checks,
      paste("a source run stopping at", stage)
    )
    expect(
      identical(
        record_value(stopped, "Terminal outcome"),
        "failed (exit 1)"
      ) &&
        identical(
          record_value(stopped, "Heavy verification"),
          source_omission
        ),
      "a failed source run's record states its failure and the omission"
    )
  }
  cancelled_ready <- file.path(workspace, "record-cancel-ready")
  cancelled_repo <- make_repo("record-cancel")
  cancelled_run <- start(
    cancelled_repo,
    "source",
    c(
      FIXTURE_BASELINE_READY = cancelled_ready,
      FIXTURE_BASELINE_RELEASE = file.path(workspace, "record-cancel-never")
    )
  )
  cancel_deadline <- Sys.time() + 60
  while (!file.exists(cancelled_ready)) {
    drain_output(cancelled_run, 50L)
    if (!cancelled_run$is_alive() || Sys.time() > cancel_deadline) {
      fail_command(
        cancelled_run,
        "A source run did not reach its spelling check."
      )
    }
  }
  cancelled_run$signal(2L)
  cancelled_lines <- record_lines(finish(cancelled_run, 130L, 30000L))
  expect_outcomes(
    cancelled_lines,
    "passed",
    c(rep("passed", 3L), "failed", "not run", "not run"),
    "a cancelled source run"
  )
  expect(
    identical(
      record_value(cancelled_lines, "Terminal outcome"),
      "cancelled (130)"
    ),
    "a cancelled run's record says cancelled (130)"
  )
  json_repo <- make_repo("json-prerequisite")
  description <- readLines(file.path(json_repo, "DESCRIPTION"))
  writeLines(
    sub(
      "Suggests: testthat, stats, processx",
      "Suggests: testthat, stats, processx, duckdb",
      description,
      fixed = TRUE
    ),
    file.path(json_repo, "DESCRIPTION")
  )
  writeLines(
    "optional_suggest_spec <- function() list(stats = TRUE, duckdb = TRUE)",
    file.path(json_repo, "tests", "testthat", "helper-optional-backends.R")
  )
  # Native provisioning is exercised by test-duckdb-json-provision.R.
  writeLines(
    'required_test_suggests <- function(...) c("stats", "duckdb")',
    file.path(json_repo, "tools", "required-test-suggests.R")
  )
  writeLines(
    paste0(
      "duckdb_json_acquire <- function(...) ",
      'stop("fixture JSON preparation unavailable")'
    ),
    file.path(json_repo, "tools", "duckdb-json.R")
  )
  git(json_repo, "add", ".")
  git(json_repo, "commit", "-qm", "JSON prerequisite boundary")
  json_source <- finish(start(json_repo, "source"))
  expect(
    !grepl("Prepare DuckDB JSON", json_source, fixed = TRUE),
    "source scope never prepares JSON"
  )
  json_full <- finish(start(json_repo, "full"), 1L)
  expect(
    grepl("fixture JSON preparation unavailable", json_full, fixed = TRUE) &&
      !grepl("FIFO accepted|Waiting for heavy|Build source tarball", json_full),
    "full JSON preparation failure precedes admission and the check"
  )
  documentation <- make_repo("documentation")
  dir.create(file.path(documentation, "R"))
  writeLines("committed help", file.path(documentation, "man", "fixture.Rd"))
  writeLines("fixture <- TRUE", file.path(documentation, "R", "fixture.R"))
  git(documentation, "add", ".")
  git(documentation, "commit", "-qm", "documentation input")
  documentation_sha <- git(documentation, "rev-parse", "HEAD")
  for (scope in c("source", "full")) {
    missing <- finish(
      start(documentation, scope, c(FIXTURE_MISSING_ROXYGEN = "true")),
      1L
    )
    expect(
      grepl(
        "Missing review-ready prerequisites: roxygen2",
        missing,
        fixed = TRUE
      ) &&
        !grepl("fixture roxygen executed|Waiting for heavy", missing),
      "both scopes require the declared generator before checks or admission"
    )
    modes <- c(
      "failure", "changed", "added", "deleted",
      "namespace", "description", "source"
    )
    for (mode in modes) {
      rejected <- finish(
        start(documentation, scope, c(FIXTURE_ROXYGEN = mode)),
        1L
      )
      diagnostic <- switch(
        mode,
        failure = "fixture generation failed",
        changed = "man/fixture.Rd",
        added = "man/added.Rd",
        deleted = "man/fixture.Rd",
        namespace = "NAMESPACE",
        description = "DESCRIPTION",
        source = "R/fixture.R"
      )
      later_stages <- paste0(
        "fixture spelling executed|fixture jarl executed|",
        "fixture package loaded|Waiting for heavy|",
        "Source-tarball R CMD check"
      )
      expect(
        grepl(diagnostic, rejected, fixed = TRUE) &&
          grepl("Documentation consistency", rejected, fixed = TRUE) &&
          !grepl(later_stages, rejected) &&
          identical(result_record(rejected)$sha, documentation_sha) &&
          identical(result_record(rejected)$status, "failed"),
        paste(
          scope, mode,
          "stops before later checks or admission with a pinned failure and",
          "useful differences"
        )
      )
      expect(
        identical(
          git(
            documentation, "status", "--porcelain=v1", "--untracked-files=all"
          ),
          ""
        ) &&
          identical(
            git(documentation, "rev-parse", "HEAD"),
            documentation_sha
          ) &&
          identical(
            readLines(file.path(documentation, "man", "fixture.Rd")),
            "committed help"
          ) &&
          !file.exists(file.path(documentation, "man", "added.Rd")),
        "generation failure never repairs or mutates the submitting worktree"
      )
      content <- switch(
        mode,
        changed = c(
          "changed: man/fixture.Rd",
          "-committed help",
          "+regenerated help"
        ),
        added = c("added: man/added.Rd", "+added help"),
        deleted = c("removed: man/fixture.Rd", "-committed help")
      )
      if (!is.null(content)) {
        expect(
          all(vapply(content, grepl, logical(1), x = rejected, fixed = TRUE)),
          paste(
            mode,
            "output lists the path by kind with an actionable content diff"
          )
        )
      }
    }
  }
  # Only the dependency's infinite-wait return is replaced; guards use real
  # locks.
  null_lock_profile <- file.path(workspace, "null-lock.R")
  writeLines(
    c(
      "local({",
      '  namespace <- asNamespace("filelock")',
      "  lock <- filelock::lock",
      '  unlockBinding("lock", namespace)',
      '  assign("lock", function(path, exclusive = TRUE, timeout = Inf) {',
      paste0(
        "    if (is.infinite(timeout) && ",
        'basename(path) == "review-ready-heavy.lock") return(NULL)'
      ),
      "    lock(path, exclusive = exclusive, timeout = timeout)",
      "  }, namespace)",
      '  lockBinding("lock", namespace)',
      "})"
    ),
    null_lock_profile
  )
  null_lock <- finish(
    start(repo, "full", c(R_PROFILE_USER = null_lock_profile)),
    1L
  )
  expect(
    grepl(
      "Cannot acquire heavy package-check capacity",
      null_lock,
      fixed = TRUE
    ) &&
      !grepl("capacity acquired|Source-tarball R CMD check", null_lock) &&
      identical(result_record(null_lock)$status, "failed"),
    "an unexpected infinite-wait timeout fails without starting the check"
  )

  unusable_home <- file.path(workspace, "unusable-account")
  dir.create(
    file.path(
      unusable_home, ".local", "state", "marginplyr", "review-ready-heavy.lock"
    ),
    recursive = TRUE
  )
  unusable_repo <- make_repo("unusable-lock", unusable_home)
  unusable <- finish(start(unusable_repo, "full"), 1L, 30000L)
  expect(
    grepl("Cannot open lock file", unusable, fixed = TRUE) &&
      !grepl("capacity acquired|Source-tarball R CMD check", unusable) &&
      identical(result_record(unusable)$status, "failed"),
    "an unusable heavy-lock target fails without starting the check"
  )
  flooded <- finish(start(repo, extra = c(FIXTURE_LARGE_OUTPUT = "true")))
  expect(
    grepl("Six mandatory checks passed", flooded, fixed = TRUE) &&
      length(
        gregexpr("fixture stdout payload", flooded, fixed = TRUE)[[1L]]
      ) == 65536L,
    "source completes and retains child output larger than a pipe buffer"
  )
  profile <- file.path(root, "tools", "fixtures", "review-ready-ps-errors.R")
  race_marker <- file.path(workspace, "race-injected")
  actual_git <- unname(Sys.which("git"))
  writeLines(
    c("#!/bin/sh", "sleep 0.2", paste("exec", shQuote(actual_git), '"$@"')),
    file.path(bin, "git")
  )
  Sys.chmod(file.path(bin, "git"), "0755")
  exited <- finish(start(
    repo,
    extra = c(
      R_PROFILE_USER = profile,
      FIXTURE_INSPECTION_MODE = "exited",
      FIXTURE_RACE_INJECTED = race_marker
    )
  ))
  expect(
    file.exists(race_marker) &&
      grepl("Six mandatory checks passed", exited, fixed = TRUE),
    paste(
      "an exited leader's generic process-inspection error does not fail",
      "the command"
    )
  )
  transient_marker <- file.path(workspace, "transient-race")
  refreshed <- finish(start(
    repo,
    extra = c(
      R_PROFILE_USER = profile,
      FIXTURE_INSPECTION_MODE = "transient",
      FIXTURE_RACE_INJECTED = transient_marker
    )
  ))
  unlink(file.path(bin, "git"))
  expect(
    file.exists(transient_marker) &&
      file.exists(paste0(transient_marker, "-refreshed")) &&
      identical(readLines(transient_marker)[[2L]], "live leader") &&
      grepl("Six mandatory checks passed", refreshed, fixed = TRUE),
    paste(
      "a transient child-handle ENOENT accepts a fresh valid snapshot while",
      "its leader lives"
    )
  )
  shared <- file.path(
    account, ".local", "state", "marginplyr", "review-ready-heavy.lock"
  )
  dir.create(dirname(shared), recursive = TRUE, showWarnings = FALSE)
  lock <- filelock::lock(shared, timeout = 0)
  on.exit(if (!is.null(lock)) filelock::unlock(lock), add = TRUE)
  # Capacity is occupied, yet source-only work and failed preflight finish.
  queue_state <- file.path(dirname(shared), "review-ready-fifo", "state.rds")
  before_baselines <- readRDS(queue_state)
  finish(start(repo))
  lib_env <- new.env(parent = globalenv())
  sys.source(
    file.path(root, "tools", "review-ready-check-lib.R"),
    envir = lib_env
  )
  expect_full_prereq_error <- function(expr, expected, absent = character()) {
    err <- tryCatch(
      {
        force(expr)
        NULL
      },
      error = function(cnd) conditionMessage(cnd)
    )
    expect(
      is.character(err) &&
        grepl("--scope full", err, fixed = TRUE) &&
        all(vapply(expected, grepl, logical(1), x = err, fixed = TRUE)) &&
        !any(vapply(absent, grepl, logical(1), x = err, fixed = TRUE)),
      paste("full prerequisite error names:", paste(expected, collapse = ", "))
    )
  }
  expect_full_prereq_error(
    lib_env$review_ready_full_tools(
      find_quarto = function() "",
      find_command = function(cmd) "/fixture/pdflatex",
      probe_command = function(cmd, runner) TRUE
    ),
    expected = "quarto",
    absent = "pdflatex"
  )
  expect_full_prereq_error(
    lib_env$review_ready_full_tools(
      find_quarto = function() "/fixture/quarto",
      find_command = function(cmd) "/fixture/pdflatex",
      runner = function(command, args, directory, capture = TRUE) {
        if (identical(command, "/fixture/quarto")) {
          stop("Operation not permitted")
        }
        list(status = 0L, output = "ok")
      }
    ),
    expected = "quarto",
    absent = "pdflatex"
  )
  expect_full_prereq_error(
    lib_env$review_ready_full_tools(
      find_quarto = function() "/fixture/quarto",
      find_command = function(cmd) "",
      probe_command = function(cmd, runner) TRUE
    ),
    expected = "pdflatex",
    absent = "quarto"
  )
  expect_full_prereq_error(
    lib_env$review_ready_full_tools(
      find_quarto = function() "/fixture/quarto",
      find_command = function(cmd) "/fixture/pdflatex",
      runner = function(command, args, directory, capture = TRUE) {
        status <- if (identical(command, "/fixture/pdflatex")) 126L else 0L
        list(status = status, output = character())
      }
    ),
    expected = "pdflatex",
    absent = "quarto"
  )
  expect_full_prereq_error(
    lib_env$review_ready_full_tools(
      find_quarto = function() NULL,
      find_command = function(cmd) "",
      probe_command = function(cmd, runner) TRUE
    ),
    expected = c("quarto", "pdflatex")
  )
  found_full <- lib_env$review_ready_full_tools(
    find_quarto = function() "/fixture/quarto",
    find_command = function(cmd) "/fixture/pdflatex",
    runner = function(command, args, directory, capture = TRUE) {
      expect(identical(args, "--version"), "probe runs --version")
      list(status = 0L, output = "ok")
    }
  )
  expect(
    identical(
      found_full,
      list(quarto = "/fixture/quarto", pdflatex = "/fixture/pdflatex")
    ),
    "full prerequisites return located quarto and pdflatex paths"
  )
  make_restricted_bin <- function(name, quarto_mode, pdflatex_mode) {
    dir_path <- file.path(workspace, paste0("restricted-", name))
    dir.create(dir_path)
    expect(
      file.symlink(actual_git, file.path(dir_path, "git")),
      "restricted bin links git"
    )
    expect(
      file.symlink(file.path(bin, "jarl"), file.path(dir_path, "jarl")),
      "restricted bin links jarl"
    )
    write_tool <- function(tool, mode) {
      if (identical(mode, "missing")) return(invisible(NULL))
      script <- if (identical(mode, "ok")) {
        c("#!/bin/sh", paste0("echo 'fixture ", tool, " ok'"))
      } else {
        c(
          "#!/bin/sh",
          paste0("echo 'fixture ", tool, " blocked' >&2"),
          "exit 126"
        )
      }
      target <- file.path(dir_path, tool)
      writeLines(script, target)
      Sys.chmod(target, "0755")
    }
    write_tool("quarto", quarto_mode)
    write_tool("pdflatex", pdflatex_mode)
    dir_path
  }
  full_prereq_cases <- list(
    list(
      name = "missing-quarto",
      quarto = "missing",
      pdflatex = "ok",
      expected = "Missing or inaccessible --scope full prerequisites: quarto."
    ),
    list(
      name = "inaccessible-quarto",
      quarto = "fail",
      pdflatex = "ok",
      expected = "Missing or inaccessible --scope full prerequisites: quarto."
    ),
    list(
      name = "missing-pdflatex",
      quarto = "ok",
      pdflatex = "missing",
      expected = "Missing or inaccessible --scope full prerequisites: pdflatex."
    ),
    list(
      name = "inaccessible-pdflatex",
      quarto = "ok",
      pdflatex = "fail",
      expected = "Missing or inaccessible --scope full prerequisites: pdflatex."
    ),
    list(
      name = "missing-both",
      quarto = "missing",
      pdflatex = "missing",
      expected = paste0(
        "Missing or inaccessible --scope full prerequisites: ",
        "quarto, pdflatex."
      )
    )
  )
  for (case in full_prereq_cases) {
    restricted <- make_restricted_bin(case$name, case$quarto, case$pdflatex)
    rejected <- finish(start(repo, "full", c(PATH = restricted)), 1L)
    expect(
      grepl(case$expected, rejected, fixed = TRUE) &&
        !grepl(
          paste0(
            "==> Test dependency syntax|fixture spelling executed|",
            "Prepare DuckDB JSON|Waiting for heavy|Source-tarball R CMD check"
          ),
          rejected
        ),
      paste("full fails fast before baseline/admission for", case$name)
    )
    rejected_lines <- record_lines(rejected)
    expect_outcomes(
      rejected_lines,
      "passed",
      rep("not run", 6L),
      paste("full prerequisite failure for", case$name)
    )
    expect(
      identical(
        record_value(rejected_lines, "Heavy verification"),
        "no check result"
      ) &&
        identical(
          record_value(rejected_lines, "Terminal outcome"),
          "failed (exit 1)"
        ),
      paste("full prerequisite failure writes failed record for", case$name)
    )
  }
  source_without_full_tools <- finish(
    start(
      repo,
      "source",
      c(PATH = file.path(workspace, "restricted-missing-both"))
    )
  )
  expect(
    grepl(
      "Six mandatory checks passed",
      source_without_full_tools,
      fixed = TRUE
    ),
    "source succeeds when quarto and pdflatex are absent"
  )
  file.create(file.path(repo, "jarl-failure"))
  git(repo, "add", ".")
  git(repo, "commit", "--quiet", "-m", "failing preflight")
  failed <- finish(start(repo, "full"), 1L)
  expect(
    grepl("jarl failed", failed, fixed = TRUE) &&
      !grepl("Waiting for heavy", failed, fixed = TRUE),
    "preflight fails before admission"
  )
  failed_lines <- record_lines(failed)
  expect(
    identical(record_value(failed_lines, "Scope"), "full") &&
      identical(
        record_value(failed_lines, "Heavy verification"),
        "no check result"
      ) &&
      identical(
        record_value(failed_lines, "Terminal outcome"),
        "failed (exit 1)"
      ),
    "a full run that fails its baseline records no check result"
  )
  expect_outcomes(
    failed_lines,
    "passed",
    c(rep("passed", 4L), "failed", "not run"),
    "a full baseline failure"
  )
  expect(
    identical(readRDS(queue_state), before_baselines),
    "source and failed baselines never register"
  )
  if (baseline_only) {
    cat("Baseline and pre-admission public-command fixtures passed.\n")
    return(invisible(NULL))
  }
  if ("--source-only" %in% args) {
    cat(
      "Repository contract, priority and source public-command fixtures ",
      "passed.\n",
      sep = ""
    )
    return(invisible(NULL))
  }
  git(repo, "rm", "--quiet", "jarl-failure")
  git(repo, "commit", "--quiet", "-m", "repair preflight")
  submitted <- git(repo, "rev-parse", "HEAD")
  waiter <- start(repo, "full")
  deadline <- Sys.time() + 30
  repeat {
    drain_output(waiter, 100L)
    observed <- collected_output(waiter)
    if (grepl("Waiting for heavy", observed, fixed = TRUE)) break
    if (!waiter$is_alive() || Sys.time() > deadline) {
      fail_command(waiter, "Full fixture did not reach shared admission.")
    }
  }
  # Observe only the waiting runner, after baseline children have exited.
  waiter_handle <- ps::ps_handle(waiter$get_pid())
  descriptors <- vapply(c(1, 1, 2), function(delay) {
    Sys.sleep(delay)
    drain_output(waiter)
    expect(
      waiter$is_alive() &&
        !grepl("capacity acquired", collected_output(waiter), fixed = TRUE),
      "occupied capacity keeps the measured runner waiting"
    )
    ps::ps_num_fds(waiter_handle)
  }, integer(1))
  cat(
    "Waiting runner descriptors at 1/2/4 seconds: ",
    paste(descriptors, collapse = "/"),
    "\n",
    sep = ""
  )
  # Baseline process finalizers may close pipes after registration; only growth
  # matters.
  expect(
    max(descriptors) - descriptors[[1L]] <= 2L,
    "heavy admission waiting keeps descriptor use bounded"
  )
  # Change HEAD only after the submission has reached the occupied slot.
  writeLines("later", file.path(repo, "inst", "revision.txt"))
  git(repo, "add", ".")
  git(repo, "commit", "--quiet", "-m", "later revision must not be checked")
  filelock::unlock(lock)
  lock <- NULL
  checked <- finish(waiter)
  expect(
    grepl(submitted, checked, fixed = TRUE) &&
      grepl("fixture roxygen executed", checked, fixed = TRUE) &&
      grepl("Starting 10 test processes.", checked, fixed = TRUE) &&
      length(
        gregexpr(
          "Source-tarball R CMD check --as-cran",
          checked,
          fixed = TRUE
        )[[1L]]
      ) == 1L &&
      grepl("Full package check passed", checked, fixed = TRUE),
    "automatic admission checks submitted source once with ten workers"
  )
  stage <- function(text) regexpr(text, checked, fixed = TRUE)[[1L]]
  expect(
    stage("==> Build source tarball") > 0L &&
      stage("==> Build source tarball") < stage("FIFO accepted sequence "),
    "the tarball is collected before capacity is requested"
  )
  checked_lines <- record_lines(checked)
  count_pattern <- paste0(
    "R CMD check: ([0-9]+) ERROR[(]s[)], ",
    "([0-9]+) WARNING[(]s[)], ([0-9]+) NOTE[(]s[)]"
  )
  checked_counts <- regmatches(
    checked,
    regexec(count_pattern, checked)
  )[[1L]]
  expect(
    length(checked_counts) == 4L &&
      identical(
        record_value(checked_lines, "Heavy verification"),
        paste0(
          "source-tarball check: ", checked_counts[[2L]], " ERROR, ",
          checked_counts[[3L]], " WARNING, ", checked_counts[[4L]], " NOTE"
        )
      ) &&
      identical(record_value(checked_lines, "Terminal outcome"), "passed"),
    "a passing full run counts its check result into Heavy verification"
  )
  expect_outcomes(
    checked_lines,
    "passed",
    rep("passed", 6L),
    "a passing full run"
  )
  timing_files <- list.files(
    file.path(repo, ".review-ready", "runs"),
    "^evidence[.]rds$",
    recursive = TRUE,
    full.names = TRUE
  )
  expect(length(timing_files) == 1L, "only full scope produces timing evidence")
  timing <- readRDS(timing_files[[1L]])
  expect(
    isTRUE(timing$eligible) &&
      identical(timing$sha, submitted) &&
      timing$actual_workers == 10L &&
      nrow(timing$files) == 10L &&
      all(timing$files$eligible),
    "terminal full evidence identifies the pinned source and every worker file"
  )
  wait_for <- function(run, predicate, label, timeout = 45) {
    deadline <- Sys.time() + timeout
    repeat {
      drain_output(run, 50L)
      if (predicate()) return(invisible(NULL))
      if (!run$is_alive() || Sys.time() > deadline) {
        actual <- if (run$is_alive()) "running" else run$get_exit_status()
        fail_command(
          run,
          paste0(
            label, ": readiness condition unmet; actual status ", actual, "."
          )
        )
      }
    }
  }
  waiting <- function(run) {
    wait_for(
      run,
      function() {
        grepl("Waiting for heavy", collected_output(run), fixed = TRUE)
      },
      "waiter reached admission"
    )
    collected_output(run)
  }
  finalizing_repo <- make_repo("timing-finalization")
  recorder <- file.path(finalizing_repo, "tools", "review-ready-timing.R")
  text <- readLines(recorder)
  boundary <- paste0(
    "review_ready_timing_finish <- function(directory, terminal, transcript) {"
  )
  expect(
    sum(text == boundary) == 1L,
    "fixture replaces one timing-output boundary"
  )
  text[text == boundary] <- paste(
    boundary,
    paste(
      c(
        '  ready <- Sys.getenv("FIXTURE_FINAL_READY")',
        '  if (identical(terminal$status, "passed") && nzchar(ready)) {',
        '    writeLines("ready", ready)',
        "    repeat Sys.sleep(0.05)",
        "  }"
      ),
      collapse = "\n"
    ),
    sep = "\n"
  )
  writeLines(text, recorder)
  git(finalizing_repo, "add", ".")
  git(finalizing_repo, "commit", "--quiet", "-m", "timing output barrier")
  final_marker <- file.path(workspace, "final-output-ready")
  finalizing <- start(
    finalizing_repo,
    "full",
    c(FIXTURE_FINAL_READY = final_marker)
  )
  wait_for(
    finalizing,
    function() file.exists(final_marker),
    "timing output reached terminal boundary"
  )
  finalizing$signal(2L)
  final_output <- finish(finalizing, 130L, 30000L)
  expect(
    identical(result_record(final_output)$status, "cancelled"),
    "cancellation during timing output replaces the provisional success result"
  )
  final_lines <- record_lines(final_output)
  expect(
    identical(
      record_value(final_lines, "Terminal outcome"),
      "cancelled (130)"
    ) &&
      grepl(
        paste0(
          "^source-tarball check: [0-9]+ ERROR, [0-9]+ WARNING, ",
          "[0-9]+ NOTE$"
        ),
        record_value(final_lines, "Heavy verification")
      ),
    "a cancellation after a provisional pass records cancelled (130)"
  )
  evidence <- list.files(
    file.path(finalizing_repo, ".review-ready", "runs"),
    "^evidence[.]rds$",
    recursive = TRUE,
    full.names = TRUE
  )
  expect(
    length(evidence) == 1L &&
      identical(readRDS(evidence[[1L]])$eligible, FALSE),
    "cancelled timing finalization cannot leave eligible evidence"
  )
  marker <- file.path(workspace, "ready-after-output")
  buffered <- start(
    repo,
    extra = c(FIXTURE_LARGE_OUTPUT = "true", FIXTURE_OUTPUT_READY = marker)
  )
  wait_for(
    buffered,
    function() file.exists(marker),
    "marker follows large child output"
  )
  buffered_output <- finish(buffered)
  expect(
    grepl("Six mandatory checks passed", buffered_output, fixed = TRUE) &&
      length(
        gregexpr("fixture stdout payload", buffered_output, fixed = TRUE)[[1L]]
      ) == 65536L,
    "marker wait retains every child output record until terminal completion"
  )
  # A cancelled waiter remains cancelled after the occupied slot is released.
  lock <- filelock::lock(shared, timeout = 0)
  cancelled <- start(repo, "full")
  waiting(cancelled)
  Sys.sleep(0.5)
  cancelled$signal(2L)
  cancelled_output <- finish(cancelled, 130L, 30000L)
  filelock::unlock(lock)
  lock <- NULL
  expect(
    grepl("cancelled", cancelled_output, fixed = TRUE) &&
      !grepl(
        "capacity acquired|Source-tarball R CMD check",
        cancelled_output
      ) &&
      identical(result_record(cancelled_output)$status, "cancelled") &&
      !cancelled$is_alive(),
    "cancelled waiter records cancellation and never starts after release"
  )

  git(repo, "reset", "--hard", submitted)
  clone <- file.path(workspace, "separate-clone")
  command("git", c("clone", "--quiet", "--no-local", repo, clone))
  linked <- file.path(workspace, "linked-worktree")
  git(repo, "worktree", "add", "--quiet", "--detach", linked, submitted)
  owned <- function(name) {
    c(
      FIXTURE_RELEASE = file.path(workspace, paste0(name, "-release")),
      FIXTURE_READY = file.path(workspace, paste0(name, "-ready"))
    )
  }
  sequence_of <- function(output) {
    lines <- strsplit(output, "\n", fixed = TRUE)[[1L]]
    as.numeric(sub(
      "^FIFO accepted sequence ([0-9]+)[.].*$",
      "\\1",
      grep("^FIFO accepted sequence ", lines, value = TRUE)
    ))
  }
  registered <- function(run, ahead) {
    wait_for(
      run,
      function() {
        grepl(
          paste0(": ", ahead, " earlier live waiter(s)."),
          collected_output(run),
          fixed = TRUE
        )
      },
      "observable FIFO registration/count barrier"
    )
    sequence_of(collected_output(run))
  }
  another <- file.path(workspace, "another-worktree")
  git(repo, "worktree", "add", "--quiet", "--detach", another, submitted)
  first_env <- owned("clone")
  second_env <- owned("linked")
  third_env <- owned("another")
  lock <- filelock::lock(shared, timeout = 0)
  first <- start(clone, "full", first_env)
  b <- registered(first, 0)
  second <- start(linked, "full", second_env)
  c_sequence <- registered(second, 1)
  # A live suspended head keeps its position, including arrivals at release.
  first$signal(tools::SIGSTOP)
  filelock::unlock(lock)
  lock <- NULL
  third <- start(another, "full", third_env)
  d <- registered(third, 2)
  expect(
    b < c_sequence && c_sequence < d,
    "acceptance order is B, C, D across clone/worktrees"
  )
  descriptors <- vapply(c(1, 1, 2), function(delay) {
    Sys.sleep(delay)
    drain_output(second)
    ready_paths <- c(
      first_env[["FIXTURE_READY"]],
      second_env[["FIXTURE_READY"]],
      third_env[["FIXTURE_READY"]]
    )
    expect(
      !any(file.exists(ready_paths)) &&
        !grepl("capacity acquired", collected_output(second), fixed = TRUE),
      "a suspended live head prevents successors from taking free capacity"
    )
    ps::ps_num_fds(ps::ps_handle(second$get_pid()))
  }, integer(1))
  cat(
    "FIFO follower descriptors at 1/2/4 seconds: ",
    paste(descriptors, collapse = "/"),
    "\n",
    sep = ""
  )
  # Baseline process finalizers may close pipes after registration; only growth
  # matters.
  expect(
    max(descriptors) - descriptors[[1L]] <= 2L,
    "FIFO metadata/liveness polling keeps descriptors bounded"
  )
  first$signal(tools::SIGCONT)
  wait_for(
    first,
    function() file.exists(first_env[["FIXTURE_READY"]]),
    "B admitted automatically",
    60
  )
  expect(
    !any(file.exists(c(
      second_env[["FIXTURE_READY"]],
      third_env[["FIXTURE_READY"]]
    ))),
    "only B owns heavy capacity"
  )
  file.create(first_env[["FIXTURE_RELEASE"]])
  first_output <- finish(first)
  wait_for(
    second,
    function() file.exists(second_env[["FIXTURE_READY"]]),
    "C follows B",
    60
  )
  expect(
    !file.exists(third_env[["FIXTURE_READY"]]),
    "D cannot overlap or overtake C"
  )
  file.create(second_env[["FIXTURE_RELEASE"]])
  finish(second)
  wait_for(
    third,
    function() file.exists(third_env[["FIXTURE_READY"]]),
    "D follows C",
    60
  )
  file.create(third_env[["FIXTURE_RELEASE"]])
  finish(third)
  expect(
    grepl("elapsed wait [0-9]+[.][0-9]+ seconds", first_output) &&
      !grepl("ETA", first_output, fixed = TRUE),
    "admission reports actual elapsed wait without an ETA"
  )

  # A middle cancellation and dead head leave only the live successor.
  lock <- filelock::lock(shared, timeout = 0)
  dead_head <- start(clone, "full")
  registered(dead_head, 0)
  middle <- start(linked, "full")
  middle_sequence <- registered(middle, 1)
  survivor <- start(another, "full")
  registered(survivor, 2)
  middle$signal(2L)
  middle_output <- finish(middle, 130L)
  registered(survivor, 1)
  ps::ps_kill(ps::ps_handle(dead_head$get_pid()))
  registered(survivor, 0)
  dead_head$wait()
  survivor$signal(2L)
  finish(survivor, 130L)
  # Killing a middle waiter also lets its successor advance without head death.
  head <- start(clone, "full")
  registered(head, 0)
  dead_middle <- start(linked, "full")
  registered(dead_middle, 1)
  tail <- start(another, "full")
  registered(tail, 2)
  ps::ps_kill(ps::ps_handle(dead_middle$get_pid()))
  registered(tail, 1)
  dead_middle$wait()
  head$signal(2L)
  finish(head, 130L)
  registered(tail, 0)
  tail$signal(2L)
  finish(tail, 130L)
  retry <- start(linked, "full")
  retry_sequence <- registered(retry, 0)
  retry$signal(2L)
  retry_output <- finish(retry, 130L)
  expect(
    retry_sequence > middle_sequence &&
      !identical(
        result_record(retry_output)$started_utc,
        result_record(middle_output)$started_utc
      ),
    "retry has a fresh invocation identity and acceptance sequence"
  )
  filelock::unlock(lock)
  lock <- NULL

  # Launch order cannot outrank successful six-check acceptance.
  lock <- filelock::lock(shared, timeout = 0)
  baseline_ready <- file.path(workspace, "baseline-ready")
  baseline_release <- file.path(workspace, "baseline-release")
  tarballs <- function() {
    Sys.glob(file.path(clone, ".review-ready", "runs", "*", "*.tar.gz"))
  }
  built_before <- tarballs()
  launched_first <- start(
    clone,
    "full",
    c(
      FIXTURE_BASELINE_READY = baseline_ready,
      FIXTURE_BASELINE_RELEASE = baseline_release
    )
  )
  wait_for(
    launched_first,
    function() file.exists(baseline_ready),
    "first launch is still in baseline"
  )
  wait_for(
    launched_first,
    function() length(setdiff(tarballs(), built_before)) == 1L,
    "the tarball is built while the baseline checks run"
  )
  accepted_first <- start(linked, "full")
  earlier_sequence <- registered(accepted_first, 0)
  file.create(baseline_release)
  later_sequence <- registered(launched_first, 1)
  expect(
    earlier_sequence < later_sequence,
    "registration after all six checks decides acceptance order"
  )
  launched_first$signal(2L)
  finish(launched_first, 130L)
  accepted_first$signal(2L)
  finish(accepted_first, 130L)
  filelock::unlock(lock)
  lock <- NULL

  # Kill after guarding but before acceptance to leave an interrupted
  # registration.
  orphan_profile <- file.path(workspace, "orphan-profile.R")
  orphan_marker <- file.path(workspace, "orphan-guard")
  writeLines(
    c(
      "local({",
      '  namespace <- asNamespace("filelock")',
      "  acquire <- filelock::lock",
      '  unlockBinding("lock", namespace)',
      '  assign("lock", function(path, exclusive = TRUE, timeout = Inf) {',
      "    guard <- acquire(path, exclusive = exclusive, timeout = timeout)",
      '    if (startsWith(basename(path), "request-") && !is.null(guard)) {',
      '      marker <- Sys.getenv("FIXTURE_ORPHAN_MARKER")',
      '      pending <- paste0(marker, ".pending")',
      "      writeLines(path, pending)",
      paste0(
        "      if (!file.rename(pending, marker)) ",
        'stop("fixture orphan marker was not published")'
      ),
      "      Sys.sleep(600)",
      "    }",
      "    guard",
      "  }, namespace)",
      '  lockBinding("lock", namespace)',
      "})"
    ),
    orphan_profile
  )
  orphan <- start(
    clone,
    "full",
    c(
      R_PROFILE_USER = orphan_profile,
      FIXTURE_ORPHAN_MARKER = orphan_marker
    )
  )
  wait_for(
    orphan,
    function() file.exists(orphan_marker),
    "guard predates registration"
  )
  orphan_path <- readLines(orphan_marker)[[1L]]
  orphan$signal(9L)
  orphan$wait()
  recovered <- start(clone, "full")
  registered(recovered, 0)
  expect(
    !file.exists(orphan_path),
    "an ended interrupted registration's guard is reclaimed"
  )
  recovered$signal(2L)
  finish(recovered, 130L)

  # Corrupt, incompatible and ambiguous state never bypasses FIFO ownership.
  bad_account <- file.path(workspace, "bad-state-account")
  bad_repo <- make_repo("bad-state", bad_account)
  bad_queue <- file.path(
    bad_account, ".local", "state", "marginplyr", "review-ready-fifo"
  )
  dir.create(bad_queue, recursive = TRUE)
  state_path <- file.path(bad_queue, "state.rds")
  clean_state <- list(version = 1L, counter = 50, requests = list())
  reject_state <- function(pattern) {
    output <- finish(start(bad_repo, "full"), 1L, 30000L)
    expect(
      grepl(pattern, output, fixed = TRUE) &&
        !grepl("capacity acquired|Source-tarball R CMD check", output) &&
        identical(result_record(output)$status, "failed"),
      "unsafe FIFO state fails visibly before the check"
    )
  }
  expect(
    file.symlink(file.path(bad_queue, "missing-state"), state_path),
    "dangling state fixture"
  )
  reject_state("Unsafe or missing Review-ready FIFO file")
  expect(
    nzchar(Sys.readlink(state_path)),
    "a dangling state link is preserved on rejection"
  )
  unlink(state_path)
  writeLines("corrupt", state_path)
  reject_state("Review-ready failed")
  incompatible <- clean_state
  incompatible$version <- 99L
  saveRDS(incompatible, state_path)
  reject_state("Incompatible Review-ready FIFO state")
  live_orphan_name <- paste0(
    "request-", strrep("b", 32L), "-", Sys.getpid(), "-",
    sprintf("%.6f", as.numeric(ps::ps_create_time())), ".lock"
  )
  live_orphan_guard <- filelock::lock(
    file.path(bad_queue, live_orphan_name),
    timeout = 0
  )
  on.exit(
    if (!is.null(live_orphan_guard)) filelock::unlock(live_orphan_guard),
    add = TRUE
  )
  live_active <- clean_state
  live_active$requests <- list(
    list(sequence = 49, guard = live_orphan_name, phase = "active")
  )
  saveRDS(live_active, state_path)
  reject_state(
    "Review-ready FIFO active ownership conflicts with free capacity"
  )
  saveRDS(clean_state, state_path)
  reject_state("Ambiguous live unregistered Review-ready FIFO guard")
  expect(
    identical(readRDS(state_path), clean_state),
    "an unexplained live guard cannot be bypassed"
  )
  filelock::unlock(live_orphan_guard)
  live_orphan_guard <- NULL
  unlink(file.path(bad_queue, live_orphan_name))
  # A PID with a different OS creation time is not the owner of that
  # registration.
  ambiguous_name <- paste0(
    "request-", strrep("a", 32L), "-", Sys.getpid(), "-",
    sprintf("%.6f", as.numeric(ps::ps_create_time()) - 100), ".lock"
  )
  ambiguous_guard <- filelock::lock(
    file.path(bad_queue, ambiguous_name),
    timeout = 0
  )
  on.exit(
    if (!is.null(ambiguous_guard)) filelock::unlock(ambiguous_guard),
    add = TRUE
  )
  ambiguous <- clean_state
  ambiguous$requests <- list(
    list(sequence = 49, guard = ambiguous_name, phase = "waiting")
  )
  saveRDS(ambiguous, state_path)
  reject_state("Ambiguous Review-ready FIFO guard ownership")
  expect(
    identical(readRDS(state_path), ambiguous),
    "ambiguous ownership preserves the possible earlier waiter"
  )
  filelock::unlock(ambiguous_guard)
  ambiguous_guard <- NULL
  # The same inactive guard can now be positively acquired and safely reclaimed.
  after_ambiguity <- start(bad_repo, "full")
  registered(after_ambiguity, 0)
  after_ambiguity$signal(2L)
  finish(after_ambiguity, 130L)
  expect(
    !file.exists(file.path(bad_queue, ambiguous_name)),
    "inactive owned guards are reclaimed with positive evidence"
  )
  saveRDS(ambiguous, state_path)
  reject_state("Unsafe or missing Review-ready FIFO file")
  saveRDS(clean_state, state_path)
  unlink(state_path)
  reject_state("Missing Review-ready FIFO state")
  saveRDS(clean_state, state_path)
  unlink(file.path(bad_queue, "metadata.lock"))
  dir.create(file.path(bad_queue, "metadata.lock"))
  reject_state("Unsafe or missing Review-ready FIFO file")

  # Ordinary cancellation must collect the owned work of both parts of the
  # check before releasing the slot.
  active_env <- owned("ordinary-cancel")
  example_ready <- file.path(workspace, "ordinary-cancel-example")
  running <- start(
    repo, "full", c(active_env, FIXTURE_EXAMPLE_READY = example_ready)
  )
  wait_for(
    running,
    function() {
      file.exists(active_env[["FIXTURE_READY"]]) &&
        file.exists(example_ready) &&
        length(readLines(example_ready, warn = FALSE)) == 1L
    },
    "owned child and example started",
    60
  )
  observed <- readLines(active_env[["FIXTURE_READY"]])
  child <- ps::ps_handle(as.integer(observed[[1L]]))
  example <- ps::ps_handle(as.integer(readLines(example_ready)))
  expect(
    all(startsWith(observed[2:3], file.path(repo, ".review-ready", "runs"))),
    "child temporary/cache outputs stay in invocation artifacts"
  )
  running$signal(2L)
  deadline <- Sys.time() + 30
  repeat {
    drain_output(running)
    probe <- filelock::lock(shared, timeout = 0)
    if (!is.null(probe)) {
      expect(
        !ps::ps_is_running(child) && !ps::ps_is_running(example),
        "both parts' owned work exits before shared slot is released"
      )
      filelock::unlock(probe)
      break
    }
    expect(
      Sys.time() < deadline,
      "ordinary cancellation releases capacity after cleanup"
    )
    Sys.sleep(0.02)
  }
  finish(running, 130L)

  inspection_env <- owned("live-inspection")
  inspection_gate <- file.path(workspace, "inspection-gate")
  inspection_blocked <- file.path(workspace, "inspection-blocked")
  file.create(inspection_gate)
  inspecting <- start(
    repo,
    "full",
    c(
      inspection_env,
      R_PROFILE_USER = profile,
      FIXTURE_INSPECTION_MODE = "live",
      FIXTURE_INSPECTION_GATE = inspection_gate,
      FIXTURE_INSPECTION_BLOCKED = inspection_blocked
    )
  )
  wait_for(
    inspecting,
    function() {
      file.exists(inspection_blocked) &&
        grepl(
          "Waiting for owned-process cleanup",
          collected_output(inspecting),
          fixed = TRUE
        )
    },
    "live inspection failure reaches guarded cleanup"
  )
  child <- ps::ps_handle(
    as.integer(readLines(inspection_env[["FIXTURE_READY"]])[[1L]])
  )
  leader <- ps::ps_handle(as.integer(readLines(inspection_blocked)[[1L]]))
  probe <- filelock::lock(shared, timeout = 0)
  if (!is.null(probe)) filelock::unlock(probe)
  expect(
    is.null(probe) &&
      inspecting$is_alive() &&
      ps::ps_is_running(leader) &&
      ps::ps_is_running(child),
    "live inspection errors keep capacity occupied while owned children remain"
  )
  unlink(inspection_gate)
  inspected <- finish(inspecting, 1L)
  expect(
    grepl("No such file or directory", inspected, fixed = TRUE) &&
      !grepl("Full package check passed", inspected, fixed = TRUE) &&
      !ps::ps_is_running(child),
    "live inspection failure is preserved after owned child cleanup"
  )
  probe <- filelock::lock(shared, timeout = 0)
  expect(
    !is.null(probe),
    "capacity is released after the unknown live work is collected"
  )
  filelock::unlock(probe)

  # Observe processx's actual abrupt-parent cleanup without promising exclusion.
  abrupt_env <- owned("abrupt-cancel")
  abrupt <- start(repo, "full", abrupt_env)
  wait_for(
    abrupt,
    function() file.exists(abrupt_env[["FIXTURE_READY"]]),
    "abrupt fixture child started",
    60
  )
  descendants <- ps::ps_children(
    ps::ps_handle(abrupt$get_pid()),
    recursive = TRUE
  )
  abrupt$signal(9L)
  abrupt$wait()
  Sys.sleep(1)
  survived <- vapply(descendants, ps::ps_is_running, logical(1))
  cat(
    "Abrupt processx cleanup on ", Sys.info()[["sysname"]], ": ",
    sum(!survived), "/", length(descendants),
    " observed descendants stopped after one second; ",
    "delayed descendants are an accepted limit.\n",
    sep = ""
  )
  if (any(survived)) {
    ps::ps_kill(descendants[survived])
    expect(
      all(ps::ps_wait(descendants[survived], timeout = 10000L)),
      "abrupt fixture survivors collected"
    )
  }

  # Native R test timeouts and check warnings fail; every ordinary NOTE is
  # shown.
  check_test_timeout(repo)
  git(repo, "reset", "--hard", submitted)
  dir.create(file.path(repo, "R"))
  writeLines(
    "fixture_export <- function() TRUE",
    file.path(repo, "R", "export.R")
  )
  writeLines("export(fixture_export)", file.path(repo, "NAMESPACE"))
  writeLines("nonstandard top-level file", file.path(repo, "unexpected.txt"))
  git(repo, "add", ".")
  git(repo, "commit", "--quiet", "-m", "warning and NOTE fixture")
  warned <- finish(start(repo, "full"), 1L)
  expect(
    grepl("1 WARNING(s)", warned, fixed = TRUE) &&
      grepl("review required", warned, fixed = TRUE) &&
      grepl("unexpected.txt", warned, fixed = TRUE),
    "check warning fails and unclassified NOTE remains visible"
  )
  warned_lines <- record_lines(warned)
  expect(
    startsWith(
      record_value(warned_lines, "Heavy verification"),
      "source-tarball check: 0 ERROR, 1 WARNING, "
    ) &&
      identical(
        record_value(warned_lines, "Terminal outcome"),
        "failed (exit 1)"
      ),
    "a failed check counts its warning into the record"
  )
  git(repo, "reset", "--hard", submitted)

  # An error in the part without the tests fails a check whose tests pass.
  example <- file.path(repo, "man", "held.Rd")
  writeLines(
    sub(
      "ready <- ", 'stop("planted example fault"); ready <- ',
      readLines(example), fixed = TRUE
    ),
    example
  )
  git(repo, "commit", "--quiet", "-am", "example fault fixture")
  broken <- finish(start(repo, "full"), 1L)
  expect(
    grepl("planted example fault", broken, fixed = TRUE) &&
      grepl("1 ERROR(s)", broken, fixed = TRUE) &&
      startsWith(
        record_value(record_lines(broken), "Heavy verification"),
        "source-tarball check: 1 ERROR, "
      ),
    "an example's error fails the invocation with its message"
  )
  git(repo, "reset", "--hard", submitted)

  # A native worker exit fails once; no retry can turn it into passing
  # evidence.
  writeLines(
    'test_that("native worker exit", quit(status=17L,save="no"))',
    file.path(repo, "tests", "testthat", "test-native-exit.R")
  )
  writeLines(
    review_ready_priority_desc(
      readLines(file.path(repo, "DESCRIPTION")),
      c(paste0("additional-", 1:8), "owned-child", "revision", "native-exit")
    ),
    file.path(repo, "DESCRIPTION")
  )
  git(repo, "add", ".")
  git(repo, "commit", "--quiet", "-m", "native exit fixture")
  failure <- finish(start(repo, "full"), 1L)
  expect(
    grepl("testthat subprocess exited", failure, fixed = TRUE) &&
      length(
        gregexpr(
          "Source-tarball R CMD check --as-cran",
          failure,
          fixed = TRUE
        )[[1L]]
      ) == 1L &&
      !grepl("Full package check passed|passed-after-retry|Retrying", failure),
    "terminal native failure is retained without retry"
  )
  git(repo, "reset", "--hard", submitted)

  # The dependency scan and required versions are mechanical pre-admission
  # checks.
  lock <- filelock::lock(shared, timeout = 0)
  writeLines(
    'test_that("undeclared", neverdeclaredfixture::missing())',
    file.path(repo, "tests", "testthat", "test-undeclared.R")
  )
  writeLines(
    review_ready_priority_desc(
      readLines(file.path(repo, "DESCRIPTION")),
      c(paste0("additional-", 1:8), "owned-child", "revision", "undeclared")
    ),
    file.path(repo, "DESCRIPTION")
  )
  git(repo, "add", ".")
  git(repo, "commit", "--quiet", "-m", "undeclared dependency fixture")
  rejected <- finish(start(repo, "full"), 1L, 30000L)
  expect(
    grepl("undeclared package candidates", rejected, fixed = TRUE) &&
      !grepl("Waiting for heavy", rejected, fixed = TRUE),
    "undeclared test dependency fails before capacity"
  )
  git(repo, "reset", "--hard", submitted)
  description <- readLines(file.path(repo, "DESCRIPTION"))
  writeLines(
    sub(
      "testthat, stats, processx",
      "testthat, stats (>= 9999.0.0), processx",
      description,
      fixed = TRUE
    ),
    file.path(repo, "DESCRIPTION")
  )
  git(repo, "add", ".")
  git(repo, "commit", "--quiet", "-m", "required version fixture")
  rejected <- finish(start(repo, "full"), 1L, 30000L)
  expect(
    grepl("requires usable optional Suggests", rejected, fixed = TRUE) &&
      !grepl("Waiting for heavy", rejected, fixed = TRUE),
    "unsuitable required Suggests version fails before capacity"
  )
  git(repo, "reset", "--hard", submitted)
  filelock::unlock(lock)
  lock <- NULL

  runs_root <- file.path(repo, ".review-ready", "runs")
  metadata <- readRDS(
    file.path(list.dirs(runs_root, recursive = FALSE)[[1L]], "invocation.rds")
  )
  expired <- function(name, age, result = "passed") {
    path <- file.path(runs_root, name)
    dir.create(path)
    item <- metadata
    item$started_utc <- format(
      Sys.time() - age,
      "%Y-%m-%dT%H:%M:%OS6Z",
      tz = "UTC"
    )
    saveRDS(item, file.path(path, "invocation.rds"))
    file.create(file.path(path, "active.lock"))
    if (!is.null(result)) {
      saveRDS(list(status = result), file.path(path, "result.rds"))
    }
    writeLines(
      "recent log must not renew start",
      file.path(path, "console.log")
    )
    path
  }
  week <- 7 * 24 * 60 * 60
  young <- expired("before-threshold", week - 60)
  boundary <- expired("at-threshold", week)
  old_failure <- expired("expired-failure", week + 10, "failed")
  killed <- expired("killed-no-result", week + 10, NULL)
  active <- expired("active-expired", week + 10)
  guard <- filelock::lock(file.path(active, "active.lock"), timeout = 0)
  on.exit(if (!is.null(guard)) filelock::unlock(guard), add = TRUE)
  uncertain <- expired("uncertain", week + 10)
  unlink(file.path(uncertain, "active.lock"))
  invalid <- expired("invalid-time", week + 10)
  writeLines("broken", file.path(invalid, "invocation.rds"))
  outside <- file.path(workspace, "other-worktree-data")
  dir.create(outside)
  symlink <- file.path(runs_root, "foreign-symlink")
  expect(file.symlink(outside, symlink), "fixture symlink")
  before_retention <- readRDS(queue_state)
  finish(start(repo))
  expect(
    identical(readRDS(queue_state), before_retention),
    "retention preserves acceptance sequencing and live coordination"
  )
  expect(
    !any(dir.exists(c(boundary, old_failure, killed))) &&
      all(dir.exists(c(young, active, uncertain, invalid, outside))),
    "seven-day start-time expiry protects active, uncertain and foreign data"
  )
  filelock::unlock(guard)
  guard <- NULL
  finish(start(repo))
  expect(!dir.exists(active), "inactive expired run is removed as a unit")
  expect(
    identical(
      git(repo, "status", "--porcelain=v1", "--untracked-files=all"),
      ""
    ),
    "all invocation artifacts are ignored by Git"
  )
  tarballs <- list.files(
    runs_root,
    "[.]tar[.]gz$",
    recursive = TRUE,
    full.names = TRUE
  )
  expect(
    length(tarballs) > 0L &&
      !any(grepl("[.]review-ready", utils::untar(tarballs[[1L]], list = TRUE))),
    "source tarball excludes invocation storage"
  )
  foreign <- list.dirs(
    file.path(linked, ".review-ready", "runs"),
    recursive = FALSE
  )[[1L]]
  foreign_metadata <- readRDS(file.path(foreign, "invocation.rds"))
  foreign_metadata$started_utc <- format(
    Sys.time() - week - 10,
    "%Y-%m-%dT%H:%M:%OS6Z",
    tz = "UTC"
  )
  saveRDS(foreign_metadata, file.path(foreign, "invocation.rds"))
  finish(start(repo))
  expect(dir.exists(foreign), "retention never sweeps another worktree")
  cat(
    "Source, pinning, clone/worktree exclusion, cancellation, failure and ",
    "retention contracts passed.\n",
    sep = ""
  )
})
