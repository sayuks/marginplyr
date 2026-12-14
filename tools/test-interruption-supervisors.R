# Exercise both supervisors with disposable worker executables at the Rscript
# boundary. Real package checkpoint acceptance is a separate manual run.
local({
  # Keep base R diagnostics untranslated so the supervisor failure match holds
  # under any caller locale.
  Sys.setenv(LANGUAGE = "en")
  root <- normalizePath(".")
  workspace <- tempfile("supervisor-fixtures-")
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  rscript <- file.path(R.home("bin"), "Rscript")
  expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)
  # The supervisors collect their workers. run()'s unconditional tree sweep
  # races with processx's exiting supervision helper on this Mac.
  command <- function(cmd, args, wd) {
    processx::run(cmd, args, wd = wd, error_on_status = FALSE, timeout = 120000)
  }
  interrupt_supervisor <- function(args, repo, evidence) {
    run <- processx::process$new(
      rscript, args, wd = repo, stdout = "|", stderr = "|",
      cleanup_tree = TRUE, supervise = TRUE
    )
    on.exit({
      if (run$is_alive()) run$kill_tree()
      run$wait(timeout = 10000L)
    }, add = TRUE)
    deadline <- Sys.time() + 10
    repeat {
      pids <- list.files(evidence, pattern = "^pid$", recursive = TRUE)
      if (length(pids)) break
      expect(
        run$is_alive() && Sys.time() < deadline,
        "Worker did not start before supervisor interrupt"
      )
      Sys.sleep(0.01)
    }
    expect(run$signal(2L), "Cannot interrupt supervisor")
    run$wait(timeout = 10000L)
    expect(!run$is_alive(), "Interrupted supervisor did not finish")
    list(
      status = run$get_exit_status(),
      stdout = run$read_all_output(),
      stderr = run$read_all_error()
    )
  }
  modes <- c(
    "success", "missing", "invalid", "identity", "effects", "early",
    "timeout", "after_checkpoint", "supervisor", "supervisor_interrupt",
    "verdict"
  )
  no_signal_modes <- c(
    "missing", "invalid", "identity", "effects", "early",
    "timeout", "supervisor_interrupt"
  )
  for (kind in c("competing-conditions", "sqlite-interruption")) {
    repo <- file.path(workspace, kind)
    result <- command(
      "git", c("clone", "--quiet", "--shared", root, repo), root
    )
    expect(result$status == 0L, result$stderr)
    paths <- c(
      "tools/interruption-supervisor.R",
      paste0("tools/", kind, "/run.R")
    )
    for (path in paths) {
      ok <- file.copy(file.path(root, path), file.path(repo, path),
                      overwrite = TRUE)
      expect(ok, path)
    }
    # Shorten only the command's deadline in this committed disposable source.
    entry <- file.path(repo, "tools", kind, "run.R")
    entry_source <- readLines(entry)
    for (mode in modes) {
      timeout <- if (mode %in% c("timeout", "after_checkpoint")) 1L else 10L
      updated <- sub("timeout = (30|45)", paste("timeout =", timeout),
                     entry_source)
      writeLines(updated, entry)
      worker <- c(
        "args <- commandArgs(TRUE); directory <- args[[2L]]",
        'writeLines(as.character(Sys.getpid()), file.path(directory, "pid"))',
        paste0(
          'case <- jsonlite::read_json(file.path(directory, "case.json"), ',
          "simplifyVector = TRUE)"
        ),
        sprintf('mode <- "%s"', mode),
        'if (mode == "early") stop("early worker failure")',
        'if (mode == "missing") quit(status = 0L)',
        'if (mode %in% c("timeout", "supervisor_interrupt")) Sys.sleep(60)',
        paste0(
          "notification <- list(pid = Sys.getpid(), ",
          "operation = case$operation, checkpoint = case$checkpoint, ",
          "effects = c(2,5), inserted = TRUE, rolled_back = TRUE, ",
          'hit = TRUE, savepoint = "fixture")'
        ),
        'if (mode == "identity") notification$pid <- 1L',
        paste0(
          'if (mode == "effects") { notification$effects <- 0; ',
          "notification$hit <- FALSE }"
        ),
        'pending <- file.path(directory,"reached.pending")',
        paste0(
          "jsonlite::write_json(notification, pending, auto_unbox=TRUE, ",
          'null="null")'
        ),
        'if (mode == "invalid") writeLines("{invalid", pending)',
        'stopifnot(file.rename(pending, file.path(directory,"reached.json")))',
        paste0(
          'if (mode == "supervisor" && case$mode == "sigint") ',
          'dir.create(file.path(directory,"delivery.json"))'
        ),
        paste0(
          'if (mode %in% c("invalid","identity","effects") || ',
          '(mode == "supervisor" && case$mode == "sigint")) Sys.sleep(60)'
        ),
        paste0(
          'if (case$mode == "sigint") tryCatch({ ',
          'while (!file.exists(file.path(directory,"resume"))) Sys.sleep(.01)',
          " }, interrupt=function(cnd) NULL)"
        ),
        'if (mode == "after_checkpoint") Sys.sleep(60)',
        paste0(
          'if (mode != "verdict") jsonlite::write_json(list(passed=TRUE), ',
          'file.path(directory,"verdict.json"), auto_unbox=TRUE)'
        )
      )
      writeLines(worker, file.path(repo, "tools", kind, "worker.R"))
      git_steps <- list(
        c("config", "user.name", "Supervisor fixture"),
        c("config", "user.email", "fixture@example.com"),
        c("add", "-A"),
        c("commit", "--allow-empty", "-qm", mode)
      )
      for (args in git_steps) {
        result <- command("git", args, repo)
        expect(result$status == 0L, result$stderr)
      }
      evidence <- file.path(workspace, paste(kind, mode, sep = "-"))
      args <- c(file.path("tools", kind, "run.R"), evidence)
      result <- if (mode == "supervisor_interrupt") {
        interrupt_supervisor(args, repo, evidence)
      } else {
        command(rscript, args, repo)
      }
      output <- paste(result$stdout, result$stderr)
      expect(result$status == if (mode == "success") 0L else 1L, output)
      summary <- jsonlite::read_json(file.path(evidence, "summary.json"))
      expect(length(summary) > 0L, "Missing summary")
      if (mode != "success") {
        row <- tail(summary, 1L)[[1L]]
        expect(!is.null(row$failure) && !isTRUE(row$verdict$passed), output)
        fragment <- switch(
          mode,
          missing = "never confirmed checkpoint",
          invalid = "invalid",
          identity = "identity mismatch",
          effects = "not established before signal",
          early = "never confirmed checkpoint",
          timeout = "never confirmed checkpoint",
          after_checkpoint = "deadline exceeded",
          supervisor_interrupt = "Supervisor interrupted",
          supervisor = "cannot open",
          verdict = "verdict missing"
        )
        expect(grepl(fragment, row$failure, fixed = TRUE), output)
        if (mode %in% no_signal_modes) {
          expect(is.null(row$delivered), "Invalid checkpoint received SIGINT")
        }
      }
      pid_files <- list.files(
        evidence, pattern = "^pid$", recursive = TRUE, full.names = TRUE
      )
      for (path in pid_files) {
        pid <- as.integer(readLines(path))
        alive <- tryCatch(
          ps::ps_is_running(ps::ps_handle(pid)),
          error = function(cnd) FALSE
        )
        expect(!alive, paste("Owned worker remains", pid))
      }
      cat(kind, mode, "passed\n")
    }
  }
})
