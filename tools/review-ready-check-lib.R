# Checks a pinned committed source tree through the repository command.

# Resolves the account home independently of caller HOME and cache overrides.
review_ready_account_home <- function() {
  path.expand(paste0("~", Sys.info()[["user"]]))
}

# Collects descendant identities; a ps child-disappearance race gets one
# refresh. A live parent's unresolved inspection error remains fatal.
review_ready_children <- function(process) {
  if (!process$is_alive()) return(list())
  snapshot <- function() {
    ps::ps_children(ps::ps_handle(process$get_pid()), recursive = TRUE)
  }
  tryCatch(
    snapshot(),
    error = function(cnd) {
      if (!process$is_alive()) return(list())
      if (
        !inherits(cnd, "os_error") ||
          !inherits(cnd, "ps_error") ||
          !identical(cnd$errno, 2L)
      ) {
        stop(cnd)
      }
      # Linux ps can lose a child between its PID map and handle creation.
      tryCatch(snapshot(), error = function(repeated) {
        if (!process$is_alive()) return(list())
        stop(cnd)
      })
    }
  )
}

# Adds the process's live descendants to the `children` recorded so far.
review_ready_record_children <- function(process, children) {
  for (child in review_ready_children(process)) {
    children[[as.character(ps::ps_pid(child))]] <- child
  }
  children
}

# Stops owned descendants and confirms exit before capacity may be released.
review_ready_stop_process <- function(process, children = list()) {
  suspendInterrupts({
    reported <- NULL
    repeat {
      stopped <- tryCatch(
        {
          children <- review_ready_record_children(process, children)
          if (process$is_alive()) process$kill_tree()
          process$wait()
          if (!length(children)) {
            TRUE
          } else {
            ps::ps_kill(children)
            all(ps::ps_wait(children, timeout = 1000L))
          }
        },
        error = function(cnd) cnd
      )
      if (isTRUE(stopped)) break
      if (
        inherits(stopped, "error") &&
          !identical(reported, conditionMessage(stopped))
      ) {
        reported <- conditionMessage(stopped)
        cat("Waiting for owned-process cleanup: ", reported, "\n", sep = "")
      }
      Sys.sleep(0.2)
    }
  })
  invisible(NULL)
}

# Streams one external command and retains its process handle through cleanup.
review_ready_run_system <- function(command, args = character(), directory,
                                    env = character(), capture = FALSE) {
  child_env <- Sys.getenv()
  child_env[names(env)] <- env
  process <- processx::process$new(
    command, args, wd = directory, env = child_env,
    stdout = "|", stderr = "|",
    cleanup_tree = TRUE, supervise = TRUE
  )
  children <- list()
  on.exit(review_ready_stop_process(process, children), add = TRUE)
  output <- character()
  errors <- character()
  repeat {
    children <- review_ready_record_children(process, children)
    process$poll_io(200L)
    lines <- process$read_output_lines()
    diagnostic <- process$read_error_lines()
    if (capture) {
      errors <- c(errors, diagnostic)
    } else if (length(diagnostic)) {
      cat(paste0(diagnostic, "\n"), sep = "")
    }
    if (capture) {
      output <- c(output, lines)
    } else if (length(lines)) {
      cat(paste0(lines, "\n"), sep = "")
    }
    if (!process$is_alive()) break
  }
  process$wait()
  lines <- process$read_all_output_lines()
  if (capture) {
    output <- c(output, lines)
  } else if (length(lines)) {
    cat(paste0(lines, "\n"), sep = "")
  }
  diagnostic <- process$read_all_error_lines()
  if (capture) {
    errors <- c(errors, diagnostic)
  } else if (length(diagnostic)) {
    cat(paste0(diagnostic, "\n"), sep = "")
  }
  if (process$get_exit_status() != 0L) output <- c(output, errors)
  list(status = process$get_exit_status(), output = output)
}

# Both scopes require an explicit human-readable AI judgment.
parse_review_ready_args <- function(args) {
  if (
    length(args) != 4L ||
      !identical(args[c(1L, 3L)], c("--scope", "--reason")) ||
      !args[[2L]] %in% c("source", "full") ||
      !nzchar(trimws(args[[4L]]))
  ) {
    stop(
      "Usage: Rscript tools/review-ready.R --scope source|full --reason TEXT",
      call. = FALSE
    )
  }
  list(scope = args[[2L]], reason = args[[4L]])
}

# Returns the stdout from a successful Git query.
review_ready_git_output <- function(repository_root, args) {
  result <- review_ready_run_system(
    "git",
    args,
    directory = repository_root,
    capture = TRUE
  )
  if (result$status != 0L) {
    stop(paste(result$output, collapse = "\n"), call. = FALSE)
  }
  result$output
}

# Pins a clean committed revision in the repository containing the command.
review_ready_identity <- function(
  repository_root,
  git_output = review_ready_git_output
) {
  expected_root <- normalizePath(
    repository_root, winslash = "/", mustWork = TRUE
  )
  actual_root <- normalizePath(
    git_output(repository_root, c("rev-parse", "--show-toplevel"))[[1L]],
    winslash = "/",
    mustWork = TRUE
  )
  if (!identical(actual_root, expected_root)) {
    stop("Run the review-ready check from its own repository.", call. = FALSE)
  }
  status <- git_output(
    repository_root,
    c("status", "--porcelain=v1", "--untracked-files=all")
  )
  if (length(status) > 0L && any(nzchar(status))) {
    stop(
      paste0(
        "The review-ready check requires a clean committed HEAD.\n",
        paste(status[nzchar(status)], collapse = "\n")
      ),
      call. = FALSE
    )
  }
  sha <- git_output(repository_root, c("rev-parse", "HEAD"))[[1L]]
  if (!grepl("^[0-9a-f]{40}$", sha)) {
    stop("git did not return a 40-character commit SHA.", call. = FALSE)
  }
  list(root = expected_root, sha = sha)
}

# Requires the declared local review tools before starting checks.
review_ready_prerequisites <- function(
  description = read.dcf("DESCRIPTION"),
  package_available = function(package) {
    requireNamespace(package, quietly = TRUE)
  },
  find_command = Sys.which,
  r_bin = R.home("bin")
) {
  field <- "Config/Needs/review"
  if (!(field %in% colnames(description))) {
    stop("DESCRIPTION is missing `", field, "`.", call. = FALSE)
  }
  # Defined in tools/dependency-requirements.R; sourced by tools/review-ready.R.
  # nolint next: object_usage_linter.
  packages <- dependency_requirements(description[[1L, field]])$package
  available <- vapply(packages, package_available, logical(1))
  commands <- c(
    jarl = unname(find_command("jarl")),
    R = file.path(r_bin, "R")
  )
  missing <- c(packages[!available], names(commands)[!nzchar(commands)])
  if (length(missing) > 0L) {
    stop(
      "Missing review-ready prerequisites: ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  list(
    r = unname(commands[["R"]]),
    rscript = file.path(r_bin, "Rscript"),
    jarl = unname(commands[["jarl"]])
  )
}

# Requires external binaries needed only by --scope full to be located and
# executable in the child environment before baseline checks start.
review_ready_full_tools <- function(
  directory = ".",
  find_command = Sys.which,
  find_quarto = function() {
    path <- if (requireNamespace("quarto", quietly = TRUE)) {
      tryCatch(quarto::quarto_path(), error = function(cnd) NULL)
    }
    if (
      is.character(path) &&
        length(path) == 1L &&
        !is.na(path) &&
        nzchar(path)
    ) {
      return(unname(path))
    }
    unname(find_command("quarto"))
  },
  probe_command = function(command, runner) {
    tryCatch(
      {
        result <- runner(
          command,
          "--version",
          directory = directory,
          capture = TRUE
        )
        identical(as.integer(result$status), 0L)
      },
      error = function(cnd) FALSE
    )
  },
  runner = review_ready_run_system
) {
  normalize_command <- function(path) {
    if (
      is.character(path) &&
        length(path) == 1L &&
        !is.na(path) &&
        nzchar(path)
    ) {
      unname(path)
    } else {
      ""
    }
  }
  commands <- c(
    quarto = normalize_command(find_quarto()),
    pdflatex = normalize_command(find_command("pdflatex"))
  )
  available <- vapply(
    commands,
    function(path) nzchar(path) && isTRUE(probe_command(path, runner)),
    logical(1)
  )
  unavailable <- names(commands)[!available]
  if (length(unavailable) > 0L) {
    stop(
      "Missing or inaccessible --scope full prerequisites: ",
      paste(unavailable, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  as.list(commands)
}

# Finds test package references missing from dependency declarations.
review_ready_pkg_candidates <- function(
  source_root,
  scanner = function(description, files) {
    helper <- get(".check_packages_used_helper", envir = asNamespace("tools"))
    helper(description, files)
  }
) {
  description <- read.dcf(file.path(source_root, "DESCRIPTION"))[1L, ]
  files <- list.files(
    file.path(source_root, "tests"),
    pattern = "[.](Rin|[rR])$",
    recursive = TRUE,
    full.names = TRUE
  )
  usage <- scanner(description, files)
  unique(as.character(unlist(
    usage[c("others", "imports", "data")],
    use.names = FALSE
  )))
}

# Refuses undeclared test dependencies before the offline package check.
verify_review_ready_test_pkgs <- function(
  source_root,
  candidates = review_ready_pkg_candidates(source_root)
) {
  cat("\n==> Test dependency syntax\n")
  if (length(candidates) > 0L) {
    stop(
      "Tests refer to undeclared package candidates: ",
      paste(candidates, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Preserves spelling, jarl and package-aware lintr, with its measurement of
# every nolint marker, before admission.
review_ready_source_steps <- function(prerequisites) {
  list(
    `Package spelling` = list(
      command = prerequisites$rscript,
      args = c(
        "-e",
        paste0(
          "findings <- spelling::spell_check_package('.', vignettes = TRUE, ",
          "use_wordlist = TRUE); if (nrow(findings)) { print(findings); ",
          "stop('Package spelling found unknown words.', call. = FALSE) }; ",
          "cat('Package spelling passed.\\n')"
        )
      ),
      env = character()
    ),
    `jarl` = list(
      command = prerequisites$jarl,
      args = c("check", "."),
      env = character()
    ),
    `package-aware lintr` = list(
      command = prerequisites$rscript,
      args = file.path("tools", "review-ready-lint.R"),
      env = c(LINTR_ERROR_ON_LINT = "true")
    )
  )
}

# Runs one mandatory check and stops immediately on failure.
run_review_ready_step <- function(
  label,
  specification,
  source_root,
  runner = review_ready_run_system
) {
  cat("\n==> ", label, "\n", sep = "")
  result <- runner(
    specification$command,
    specification$args,
    directory = source_root,
    env = specification$env,
    capture = FALSE
  )
  if (result$status != 0L) {
    stop(label, " failed with status ", result$status, ".", call. = FALSE)
  }
  invisible(TRUE)
}

# Extracts the submitted committed revision, without `investigation/`, into
# `workspace/<directory>`; `paths` narrows it to those literal paths instead.
archive_review_ready_source <- function(
  identity,
  workspace,
  runner = review_ready_run_system,
  directory = "source",
  paths = NULL
) {
  source_root <- file.path(workspace, directory)
  dir.create(source_root, recursive = TRUE)
  archive <- file.path(workspace, paste0(directory, ".tar"))
  # No check reads the dated notes under `investigation/`.
  pathspec <- if (is.null(paths)) {
    c(".", ":(exclude)investigation")
  } else {
    paste0(":(literal)", paths)
  }
  result <- runner(
    "git",
    c(
      "archive", "--format=tar", paste0("--output=", archive),
      identity$sha, "--", pathspec
    ),
    directory = identity$root,
    capture = TRUE
  )
  if (result$status != 0L) {
    stop(
      "git archive could not create the disposable source tree.",
      call. = FALSE
    )
  }
  utils::untar(archive, exdir = source_root)
  unlink(archive)
  source_root
}

# Starts `R CMD build`, which needs no capacity, beside the baseline checks.
# Those checks leave the source as committed or fail, so a tarball that is
# collected holds the committed source.
start_review_ready_build <- function(source_root, workspace, r_command,
                                     environment = character()) {
  child_env <- Sys.getenv()
  child_env[names(environment)] <- environment
  log <- file.path(workspace, "build.log")
  process <- processx::process$new(
    r_command, c("CMD", "build", source_root), wd = workspace,
    env = child_env, stdout = log, stderr = "2>&1",
    cleanup_tree = TRUE, supervise = TRUE
  )
  list(process = process, log = log, workspace = workspace)
}

# Ends a build, and what it started and left running.
stop_review_ready_build <- function(build) {
  review_ready_stop_process(build$process)
  build$process$kill_tree()
  invisible()
}

# Waits for a started build, prints its output and returns the one tarball.
collect_review_ready_tarball <- function(build) {
  cat("\n==> Build source tarball\n")
  build$process$wait()
  stop_review_ready_build(build)
  writeLines(readLines(build$log, warn = FALSE))
  status <- build$process$get_exit_status()
  if (!identical(status, 0L)) {
    stop("R CMD build failed with status ", status, ".", call. = FALSE)
  }
  tarballs <- list.files(
    build$workspace,
    pattern = "[.]tar[.]gz$",
    full.names = TRUE
  )
  if (length(tarballs) != 1L) {
    stop(
      "R CMD build produced ", length(tarballs), " source tarballs.",
      call. = FALSE
    )
  }
  tarballs[[1L]]
}

# Combines terminal process status and check findings using the shared NOTE
# policy.
review_ready_check_outcome <- function(result, cran_status) {
  classifications <- lapply(
    result$notes,
    # Defined in .github/scripts/cran-note-policy.R; sourced by
    # review-ready.R.
    # nolint next: object_usage_linter.
    classify_cran_note,
    cran_status = cran_status
  )
  unexpected <- if (length(classifications) == 0L) {
    logical()
  } else {
    !vapply(
      classifications,
      function(classification) identical(classification$status, "allowed-note"),
      logical(1)
    )
  }
  list(
    passed = identical(as.integer(result$status), 0L) &&
      !isTRUE(result$timeout) &&
      length(result$errors) == 0L &&
      length(result$warnings) == 0L,
    process_status = as.integer(result$status),
    timeout = isTRUE(result$timeout),
    errors = length(result$errors),
    warnings = length(result$warnings),
    notes = length(result$notes),
    unexpected_notes = which(unexpected),
    classifications = classifications
  )
}

# Enforces required Suggests, offline checks, snapshots and ten test workers.
# `R_NSIZE` and `R_VSIZE` start R with a larger heap than its default, so that
# the workers collect garbage less often.
review_ready_rcmdcheck_env <- function(required_suggests) {
  c(
    `_R_CHECK_CRAN_INCOMING_REMOTE_` = "false",
    `_R_CHECK_SYSTEM_CLOCK_` = "false",
    NOT_CRAN = "true",
    TESTTHAT_PARALLEL = "true",
    TESTTHAT_CPUS = "10",
    R_NSIZE = "5000000",
    R_VSIZE = "512M",
    MARGINPLYR_REQUIRED_SUGGESTS = paste(required_suggests, collapse = ",")
  )
}

# The two parts of one `R CMD check --as-cran`, run side by side on one tarball.
# Each part omits only what the other runs. `--as-cran` stays in both, because
# it also sets variables the tests and examples read.
review_ready_check_parts <- list(
  tests = list(
    args = c(
      "--as-cran", "--no-examples", "--no-codoc", "--no-manual",
      "--ignore-vignettes"
    ),
    env = c(
      `_R_CHECK_CRAN_INCOMING_` = "false", `_R_CHECK_USE_CODETOOLS_` = "false"
    )
  ),
  rest = list(args = c("--as-cran", "--no-tests"), env = character())
)

# Starts the part without the tests. `poll` keeps its output pipe drained and
# prints the output in one piece once the part has ended; `finish` waits for it.
start_review_ready_rest <- function(tarball, workspace, env, repos) {
  private <- review_ready_child_env(file.path(workspace, "rest"))
  env[names(private)] <- private
  env[names(review_ready_check_parts$rest$env)] <-
    review_ready_check_parts$rest$env
  process <- rcmdcheck::rcmdcheck_process$new(
    path = tarball, args = review_ready_check_parts$rest$args,
    build_args = NULL, check_dir = file.path(workspace, "check-rest"),
    env = env, repos = repos
  )
  state <- new.env(parent = emptyenv())
  state$children <- list()
  state$output <- character()
  state$finished <- FALSE
  poll <- function() {
    if (state$finished) return(invisible())
    state$children <- review_ready_record_children(process, state$children)
    # Read after the state, so an ended process has no output left behind.
    alive <- process$is_alive()
    repeat {
      lines <- process$read_output_lines()
      if (!length(lines)) break
      state$output <- c(state$output, lines)
    }
    if (!alive) {
      state$finished <- TRUE
      cat("\n==> The same check without its tests has ended\n")
      writeLines(state$output)
      flush.console()
    }
    invisible()
  }
  list(
    poll = poll,
    finish = function() {
      while (!state$finished) {
        process$poll_io(250L)
        poll()
      }
      process$wait()
      process$parse_results()
    },
    stop = function() review_ready_stop_process(process, state$children)
  )
}

# Joins both parts' findings; a finding both report is counted once. The copy
# from the tests may lack lines, because that part runs fewer of R's checks. The
# two can also differ in the check directory, in elapsed times, and in blank
# lines, one of which rcmdcheck adds for each empty read of a running check's
# output.
merge_review_ready_results <- function(tests, rest) {
  result <- tests
  # A killed part has a negative status and may have reported no finding.
  unfinished <- Filter(
    function(status) !identical(as.integer(status), 0L),
    list(rest$status, tests$status)
  )
  result$status <- if (length(unfinished)) as.integer(unfinished[[1L]]) else 0L
  result$timeout <- isTRUE(tests$timeout) || isTRUE(rest$timeout)
  for (kind in c("errors", "warnings", "notes")) {
    lines <- function(part) {
      text <- part[[kind]]
      # Absent where the part was killed before it named its directory.
      if (length(part$checkdir)) {
        text <- gsub(part$checkdir, "", text, fixed = TRUE)
      }
      text <- gsub(" *\\[[0-9]+[sm]/[0-9]+[sm]\\]", "", text)
      lapply(strsplit(text, "\n", fixed = TRUE), function(finding) {
        finding <- trimws(finding)
        finding[nzchar(finding)]
      })
    }
    whole <- lines(rest)
    repeated <- vapply(lines(tests), function(finding) {
      any(vapply(whole, function(of) all(finding %in% of), logical(1)))
    }, logical(1))
    result[[kind]] <- c(rest[[kind]], tests[[kind]][!repeated])
  }
  result$stdout <- paste0(rest$stdout, tests$stdout)
  result
}

# Provides the empty local repository indexes used by the offline check.
review_ready_offline_repos <- function(workspace) {
  root <- file.path(workspace, "offline-repository")
  contribution <- file.path(root, "src", "contrib")
  dir.create(contribution, recursive = TRUE)
  if (!isTRUE(file.create(file.path(contribution, "PACKAGES")))) {
    stop("Could not create the offline repository index.", call. = FALSE)
  }
  path <- normalizePath(root, winslash = "/", mustWork = TRUE)
  prefix <- if (.Platform$OS.type == "windows") "file:///" else "file://"
  repository <- paste0(prefix, utils::URLencode(path, reserved = FALSE))
  stats::setNames(
    rep(repository, 4L),
    c("CRAN", "BioCsoft", "BioCann", "BioCexp")
  )
}

# Prints every NOTE with its existing shared-policy disposition.
report_review_ready_notes <- function(result, outcome) {
  if (outcome$notes == 0L) {
    cat("No NOTEs.\n")
    return(invisible())
  }
  for (index in seq_along(result$notes)) {
    classification <- outcome$classifications[[index]]
    allowed <- identical(classification$status, "allowed-note")
    cat(
      "\nNOTE ", index, ": ",
      if (allowed) "classified by repository policy" else "review required",
      "\n",
      result$notes[[index]],
      "\n",
      sep = ""
    )
    if (allowed) {
      cat("Rationale: ", classification$rationale, "\n", sep = "")
    }
  }
  invisible()
}

# Refuses linked output roots so managed data cannot escape the worktree.
review_ready_runs_root <- function(root) {
  paths <- file.path(root, c(".review-ready", ".review-ready/runs"))
  links <- Sys.readlink(paths)
  if (any(!is.na(links) & nzchar(links))) {
    stop("Review-ready output directories must not be symlinks.", call. = FALSE)
  }
  paths[[2L]]
}

# Removes only owned inactive runs seven consecutive days after recorded UTC
# start. Missing metadata, linked paths and unavailable guards remain
# untouched.
review_ready_prune <- function(root) {
  runs <- review_ready_runs_root(root)
  if (!dir.exists(runs)) return(invisible(NULL))
  now <- Sys.time()
  stamp_pattern <- paste0(
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}T",
    "[0-9]{2}:[0-9]{2}:[0-9]{2}[.][0-9]{6}Z$"
  )
  for (path in list.dirs(runs, recursive = FALSE, full.names = TRUE)) {
    tryCatch(
      {
        owned <- file.path(path, c("invocation.rds", "active.lock"))
        links <- Sys.readlink(c(path, owned))
        if (any(!is.na(links) & nzchar(links)) || !all(file.exists(owned))) {
          cat("Retention skipped safety-undetermined data: ", path, "\n",
              sep = "")
          next
        }
        metadata <- readRDS(owned[[1L]])
        stamp <- metadata$started_utc
        if (
          !identical(metadata$version, 1L) || !is.character(stamp) ||
            length(stamp) != 1L || is.na(stamp) ||
            !grepl(stamp_pattern, stamp)
        ) {
          stop("Unrecognized invocation start metadata.")
        }
        started <- as.POSIXct(
          strptime(stamp, "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
        )
        if (is.na(started)) stop("Invalid invocation start timestamp.")
        age <- as.numeric(difftime(now, started, units = "secs"))
        if (age < 7 * 24 * 60 * 60) {
          next
        }
        guard <- filelock::lock(owned[[2L]], timeout = 0)
        if (is.null(guard)) {
          cat("Retention skipped active run: ", path, "\n", sep = "")
          next
        }
        tryCatch(
          {
            if (unlink(path, recursive = TRUE) != 0L || dir.exists(path)) {
              stop("Could not remove expired run.")
            }
            cat("Removed expired Review-ready run: ", path, "\n", sep = "")
          },
          finally = filelock::unlock(guard)
        )
      },
      error = function(cnd) {
        cat(
          "Retention skipped ", path, ": ", conditionMessage(cnd), "\n",
          sep = ""
        )
      }
    )
  }
  invisible(NULL)
}

# Creates a retained invocation directory outside Git's administrative files.
review_ready_new_run <- function(root, identity, selection) {
  runs <- review_ready_runs_root(root)
  dir.create(runs, recursive = TRUE, showWarnings = FALSE)
  prefix <- paste0(
    format(Sys.time(), "%Y%m%dT%H%M%SZ-", tz = "UTC"),
    Sys.getpid(), "-"
  )
  directory <- tempfile(prefix, tmpdir = runs)
  if (!dir.create(directory, mode = "0700")) {
    stop("Cannot create run directory.")
  }
  directory <- normalizePath(directory, winslash = "/", mustWork = TRUE)
  guard <- filelock::lock(file.path(directory, "active.lock"), timeout = 0)
  if (is.null(guard)) stop("Cannot guard the new run directory.")
  metadata <- c(
    list(
      version = 1L,
      sha = identity$sha,
      started_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC")
    ),
    selection
  )
  saveRDS(metadata, file.path(directory, "invocation.rds"))
  list(directory = directory, guard = guard, metadata = metadata)
}

# Supported child temp/cache settings keep check by-products with the run.
review_ready_child_env <- function(directory) {
  # macOS Quarto uses HOME/Library/Caches and has no cache-directory override.
  paths <- c(
    TMPDIR = "tmp", TMP = "tmp", TEMP = "tmp",
    XDG_CACHE_HOME = "cache", R_USER_CACHE_DIR = "cache",
    R_USER_CONFIG_DIR = "config", R_USER_DATA_DIR = "data",
    DENO_DIR = "cache/deno", HOME = "cache/home",
    XDG_CONFIG_HOME = "config", XDG_DATA_HOME = "data",
    XDG_STATE_HOME = "state", XDG_RUNTIME_DIR = "runtime"
  )
  values <- file.path(directory, paths)
  for (path in unique(values)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
  r_libs <- paste(
    normalizePath(.libPaths(), mustWork = TRUE), collapse = .Platform$path.sep
  )
  c(stats::setNames(values, names(paths)), R_LIBS = r_libs)
}

# Applies private storage only to check children; the runner keeps its account
# home.
review_ready_child_runner <- function(environment) {
  force(environment)
  function(command, args = character(), directory, env = character(),
           capture = FALSE) {
    values <- environment
    values[names(env)] <- env
    review_ready_run_system(
      command, args, directory, env = values, capture = capture
    )
  }
}

# Regenerates only the disposable source and refuses any changed source bytes.
# `source_root` holds exactly what `archive_review_ready_source()` extracted
# for `identity`, so a differing path's committed bytes come from that SHA.
run_review_ready_documentation <- function(source_root, identity,
                                           prerequisites, runner) {
  # Records every filename and content hash in the tree.
  manifest <- function(directory) {
    paths <- list.files(
      directory, all.files = TRUE, recursive = TRUE, no.. = TRUE
    )
    stats::setNames(tools::md5sum(file.path(directory, paths)), paths)
  }
  original <- manifest(source_root)
  run_review_ready_step(
    "Documentation consistency",
    list(
      command = prerequisites$rscript,
      args = c("-e", "roxygen2::roxygenise()"),
      env = character()
    ),
    source_root,
    runner = runner
  )
  generated <- manifest(source_root)
  if (anyNA(original) || anyNA(generated)) {
    stop("Cannot compare regenerated source files.")
  }
  if (!identical(original, generated)) {
    cat("Roxygen regeneration differs from the committed submission:\n")
    paths <- sort(union(names(original), names(generated)))
    same <- mapply(
      identical, original[paths], generated[paths], USE.NAMES = FALSE
    )
    paths <- paths[!same]
    committed <- intersect(paths, names(original))
    status <- ifelse(
      !paths %in% committed,
      "added",
      ifelse(paths %in% names(generated), "changed", "removed")
    )
    cat(paste0("  ", status, ": ", paths, "\n"), sep = "")
    workspace <- dirname(source_root)
    before <- if (length(committed)) {
      archive_review_ready_source(
        identity, workspace, runner = runner,
        directory = "documentation-before", paths = committed
      )
    }
    for (path in paths) {
      old <- if (path %in% committed) file.path(before, path) else "/dev/null"
      new <- if (path %in% names(generated)) {
        file.path(source_root, path)
      } else {
        "/dev/null"
      }
      difference <- runner(
        "git",
        c(
          "diff", "--no-index", "--no-ext-diff",
          "--no-textconv", "--no-renames", "--", old, new
        ),
        directory = workspace
      )
      if (!difference$status %in% c(0L, 1L)) {
        cat("Cannot display the difference for ", path, ".\n", sep = "")
      }
    }
    stop(
      "Documentation consistency failed. Regenerate, inspect all source ",
      "changes, and commit before resubmitting.",
      call. = FALSE
    )
  }
  cat("Documentation consistency passed.\n")
  invisible(TRUE)
}

# Runs the six mandatory source/environment checks without requesting capacity.
# `outcomes` is from `review_ready_new_outcomes()`, or NULL when nothing records
# them; the checks run in the order `review_ready_record_checks` lists.
run_review_ready_source <- function(source_root, identity, prerequisites,
                                    runner = review_ready_run_system,
                                    outcomes = NULL) {
  review_ready_track_check(
    outcomes, 1L, verify_review_ready_test_pkgs(source_root)
  )
  cat("\n==> Required test Suggests\n")
  required <- review_ready_track_check(
    outcomes, 2L,
    # Sourced by review-ready.R from tools/required-test-suggests.R.
    # nolint next: object_usage_linter.
    required_test_suggests(source_root)
  )
  review_ready_track_check(
    outcomes, 3L,
    run_review_ready_documentation(source_root, identity, prerequisites, runner)
  )
  steps <- review_ready_source_steps(prerequisites)
  for (index in seq_along(steps)) {
    review_ready_track_check(
      outcomes, 3L + index,
      run_review_ready_step(
        names(steps)[[index]], steps[[index]], source_root, runner = runner
      )
    )
  }
  required
}

# Checks once in a child whose temporary storage belongs to this run.
run_review_ready_heavy <- function(source_root, workspace, required, tarball) {
  timing <- file.path(workspace, "timing")
  recording <- tryCatch(
    withCallingHandlers(
      {
        source(
          file.path(source_root, "tools", "review-ready-timing.R"), local = TRUE
        )
        # Sourced from tools/review-ready-timing.R on the preceding line.
        # nolint next: object_usage_linter.
        review_ready_timing_prepare(
          source_root, timing, readRDS(file.path(workspace, "invocation.rds"))
        )
      },
      warning = function(cnd) stop(conditionMessage(cnd))
    ),
    error = function(cnd) {
      cat("Review-ready timing disabled: ", conditionMessage(cnd), "\n",
          sep = "")
      FALSE
    }
  )
  env <- review_ready_rcmdcheck_env(required)
  repos <- review_ready_offline_repos(workspace)
  rest <- start_review_ready_rest(tarball, workspace, env, repos)
  on.exit(rest$stop(), add = TRUE)
  env[names(review_ready_check_parts$tests$env)] <-
    review_ready_check_parts$tests$env
  env[["MARGINPLYR_REVIEW_PROGRESS_REPORTER"]] <- file.path(
    source_root, "tools", "review-ready-progress-reporter.R"
  )
  if (recording) {
    env[["MARGINPLYR_REVIEW_TIMING"]] <- timing
    env[["MARGINPLYR_REVIEW_TIMING_HELPER"]] <- file.path(
      source_root, "tools", "review-ready-timing.R"
    )
  }
  cat("\n==> Source-tarball R CMD check --as-cran (one attempt)\n")
  # Defined in tools/review-ready-progress.R; sourced by tools/review-ready.R.
  # nolint next: object_usage_linter.
  result <- review_ready_progress_check(
    tarball, args = review_ready_check_parts$tests$args, build_args = NULL,
    check_dir = file.path(workspace, "check"), error_on = "never", env = env,
    repos = repos, beside = rest$poll
  )
  result <- merge_review_ready_results(result, rest$finish())
  saveRDS(result, file.path(workspace, "check-result.rds"))
  # Defined in .github/scripts/cran-note-policy.R; sourced by review-ready.R.
  # nolint next: object_usage_linter.
  cran_status <- cran_status_from_tarball(tarball)
  outcome <- review_ready_check_outcome(result, cran_status)
  cat(
    "\nR CMD check process status: ", outcome$process_status,
    "; timeout: ", outcome$timeout, ".\nR CMD check: ", outcome$errors,
    " ERROR(s), ", outcome$warnings, " WARNING(s), ",
    outcome$notes, " NOTE(s).\n",
    sep = ""
  )
  report_review_ready_notes(result, outcome)
  if (!outcome$passed) {
    stop("The source-tarball R CMD check did not pass.", call. = FALSE)
  }
  if (length(outcome$unexpected_notes)) {
    cat(
      "Review and explain every unclassified NOTE before publishing this ",
      "commit for review.\n",
      sep = ""
    )
  }
  invisible(outcome)
}

# The same parent holds capacity until its isolated check child has been
# collected.
run_review_ready_full <- function(source_root, run, required, prerequisites,
                                  tarball, runner = review_ready_run_system) {
  # Defined in tools/review-ready-fifo.R; sourced by tools/review-ready.R.
  # nolint start: object_usage_linter.
  lock <- review_ready_heavy_lock()
  on.exit(review_ready_fifo_release(lock), add = TRUE)
  # nolint end
  arguments <- list(
    source_root = source_root, workspace = run$directory,
    required = required, tarball = tarball
  )
  saveRDS(arguments, file.path(run$directory, "worker-arguments.rds"))
  worker <- file.path(run$directory, "worker.R")
  worker_sources <- paste0(
    'for (relative in c(".github/scripts/cran-note-policy.R", ',
    '"tools/review-ready-check-lib.R", "tools/review-ready-progress.R")) ',
    "source(file.path(args$source_root, relative))"
  )
  writeLines(c(
    "args <- readRDS(commandArgs(trailingOnly=TRUE)[[1L]])",
    worker_sources,
    "do.call(run_review_ready_heavy, args)"
  ), worker)
  result <- runner(
    prerequisites$rscript,
    c(worker, file.path(run$directory, "worker-arguments.rds")),
    directory = run$directory
  )
  if (result$status != 0L) {
    stop(
      "Package check failed with status ", result$status, ".",
      call. = FALSE
    )
  }
}

# Finalizes optional timing inside the caller's terminal interrupt boundary.
finish_review_ready_timing <- function(source_root, run) {
  if (
    run$metadata$scope != "full" ||
      !dir.exists(file.path(run$directory, "timing"))
  ) {
    return(invisible(NULL))
  }
  tryCatch(
    {
      source(
        file.path(source_root, "tools", "review-ready-timing.R"), local = TRUE
      )
      # Sourced from review-ready-timing.R above and review-ready-progress.R
      # by tools/review-ready.R.
      # nolint start: object_usage_linter.
      review_ready_timing_finish(
        file.path(run$directory, "timing"),
        readRDS(file.path(run$directory, "result.rds")),
        review_ready_test_transcript(file.path(run$directory, "check"))
      )
      # nolint end
      source(
        file.path(source_root, "tools", "review-ready-priority.R"), local = TRUE
      )
      # Sourced from tools/review-ready-priority.R on the preceding line.
      # nolint next: object_usage_linter.
      review_ready_priority_propose(source_root, run$directory)
    },
    error = function(cnd) {
      cat("Review-ready timing disabled: ", conditionMessage(cnd), "\n",
          sep = "")
    }
  )
}

# The verification record's line labels and the lines it leaves to the agent.
# `design/agents/pr.md`'s *Illustrative verification comment* is their
# authority; `tools/test-review-ready-runner.R` compares this copy to it.
review_ready_record_checks <- c(
  "Test dependency-declaration scan",
  "Required optional test Suggests presence/version",
  "Roxygen regeneration and committed-source consistency",
  "Package spelling",
  "jarl check .",
  "Package-aware lintr after pkgload::load_all()"
)
review_ready_record_contract <- paste0(
  "Repository contract consistency ",
  "(workflow, review dependencies and patch leftovers)"
)
review_ready_record_agent <- c(
  `Comparison baseline/target SHAs and basis` = "<immutable cumulative range>",
  `Consumers/effects and change-specific checks` = "<evidence and results>",
  `Execution handle` = "<retained invocation identity>",
  `NOTE dispositions` = "<each NOTE and its disposition, or none>"
)

# Holds each baseline check's outcome for the invocation's record.
review_ready_new_outcomes <- function() {
  outcomes <- new.env(parent = emptyenv())
  outcomes$checks <- rep("not run", length(review_ready_record_checks))
  outcomes
}

# Marks check `index` failed until `check` returns, so an error or an interrupt
# leaves it failed; `check` is evaluated here, lazily.
review_ready_track_check <- function(outcomes, index, check) {
  if (is.null(outcomes)) return(check)
  outcomes$checks[[index]] <- "failed"
  value <- check
  outcomes$checks[[index]] <- "passed"
  value
}

# Writes `record.md` from the run directory's terminal files: the lines of
# `design/agents/pr.md`'s template the runner owns, filled in, and the agent's
# own left as the template's placeholders. It runs after the last write to
# `result.rds`, so the record states what `result.rds` does.
review_ready_write_record <- function(directory, checks) {
  saveRDS(checks, file.path(directory, "checks.rds"))
  result <- readRDS(file.path(directory, "result.rds"))
  heavy <- if (identical(result$scope, "source")) {
    "package build/check, complete suite and snapshots omitted"
  } else {
    counts <- tryCatch(
      readRDS(file.path(directory, "check-result.rds")),
      error = function(cnd) NULL, warning = function(cnd) NULL
    )
    if (is.null(counts)) {
      "no check result"
    } else {
      paste0(
        "source-tarball check: ", length(counts$errors), " ERROR, ",
        length(counts$warnings), " WARNING, ", length(counts$notes), " NOTE"
      )
    }
  }
  contract <- switch(
    result$repository_contracts,
    passed = "passed",
    failed = "failed",
    "not run"
  )
  terminal <- switch(
    result$status,
    passed = "passed",
    cancelled = "cancelled (130)",
    "failed (exit 1)"
  )
  owned <- c(
    `Submitted SHA` = result$sha, Scope = result$scope, Reason = result$reason,
    stats::setNames(contract, review_ready_record_contract),
    stats::setNames(checks, review_ready_record_checks),
    `Heavy verification` = heavy, `Terminal outcome` = terminal,
    `Artifact directory` = paste0(
      ".review-ready/runs/", basename(directory), "/"
    )
  )
  values <- c(owned, review_ready_record_agent)
  order <- c(
    "Submitted SHA", "Scope", "Reason", names(review_ready_record_agent)[1:2],
    review_ready_record_contract, review_ready_record_checks,
    "Heavy verification", "Terminal outcome",
    names(review_ready_record_agent)[3L], "Artifact directory",
    names(review_ready_record_agent)[4L]
  )
  path <- file.path(directory, "record.md")
  writeLines(c("Review-ready", paste0(order, ": ", values[order])), path)
  path
}

# Records the terminal result; a record that cannot be written leaves the exit
# status as it was.
review_ready_finish_record <- function(run, outcomes) {
  tryCatch(
    {
      path <- review_ready_write_record(run$directory, outcomes$checks)
      cat(
        "Verification record: ",
        file.path(".review-ready", "runs", basename(run$directory),
                  basename(path)),
        "\n",
        sep = ""
      )
    },
    error = function(cnd) {
      cat(
        "Verification record not written: ", conditionMessage(cnd), "\n",
        sep = ""
      )
    }
  )
}

# The command records one result for one committed revision; it never retries.
review_ready_check_cli <- function(args, expected_root) {
  run <- NULL
  console <- NULL
  outcomes <- review_ready_new_outcomes()
  contracts <- "not-run"
  status <- tryCatch(
    {
      selection <- parse_review_ready_args(args)
      identity <- review_ready_identity(expected_root)
      review_ready_prune(expected_root)
      run <- review_ready_new_run(expected_root, identity, selection)
      on.exit(filelock::unlock(run$guard), add = TRUE)
      console <- file(file.path(run$directory, "console.log"), open = "wt")
      sink(console, split = TRUE)
      on.exit(
        {
          sink()
          close(console)
        },
        add = TRUE,
        after = FALSE
      )
      cat(
        "Review-ready commit: ", identity$sha,
        "\nArtifacts: ", run$directory,
        "\nScope: ", selection$scope,
        "\nReason: ", selection$reason, "\n",
        sep = ""
      )
      child_env <- c(
        review_ready_child_env(run$directory),
        MARGINPLYR_REVIEW_TIMING = "",
        MARGINPLYR_REVIEW_TIMING_HELPER = ""
      )
      runner <- review_ready_child_runner(child_env)
      source_root <- archive_review_ready_source(
        identity, run$directory, runner = runner
      )
      source(
        file.path(source_root, "tools", "review-ready-priority.R"), local = TRUE
      )
      cat("\n==> Test priority metadata\n")
      # Sourced from tools/review-ready-priority.R above.
      # nolint next: object_usage_linter.
      review_ready_priority_validate(
        source_root,
        context = paste0("submitted DESCRIPTION (SHA ", identity$sha, ")")
      )
      contracts <- "running"
      contract_expr <- paste0(
        "source('tools/repository-contracts.R'); ",
        "validate_repository_contracts()"
      )
      run_review_ready_step(
        "Repository contract consistency",
        list(
          command = file.path(R.home("bin"), "Rscript"),
          args = c("-e", contract_expr),
          env = character()
        ),
        source_root,
        runner = runner
      )
      contracts <- "passed"
      prerequisites <- review_ready_prerequisites(
        read.dcf(file.path(source_root, "DESCRIPTION"))
      )
      if (selection$scope == "full") {
        review_ready_full_tools(
          directory = source_root,
          runner = runner
        )
        build <- start_review_ready_build(
          source_root, run$directory, prerequisites$r, child_env
        )
        on.exit(stop_review_ready_build(build), add = TRUE, after = FALSE)
      }
      required <- run_review_ready_source(
        source_root, identity, prerequisites,
        runner = runner, outcomes = outcomes
      )
      if (selection$scope == "source") {
        cat(
          "\nSix mandatory checks passed for ", identity$sha, ".\n",
          "Package build/check, the complete suite and snapshots omitted: ",
          selection$reason, "\n",
          sep = ""
        )
      } else {
        if ("duckdb" %in% required) {
          cat("\n==> Prepare DuckDB JSON extension\n")
          # Defined in tools/duckdb-json.R; sourced by tools/review-ready.R.
          # nolint start: object_usage_linter.
          json <- duckdb_json_acquire()
          on.exit(duckdb_json_release(json), add = TRUE)
          # nolint end
          child_env <- c(
            child_env,
            MARGINPLYR_DUCKDB_JSON_EXTENSION = json$path,
            MARGINPLYR_REQUIRED_DUCKDB_JSON = "true"
          )
          runner <- review_ready_child_runner(child_env)
        }
        # Collected here, so that a failed build asks for no capacity.
        tarball <- collect_review_ready_tarball(build)
        run_review_ready_full(
          source_root, run, required, prerequisites,
          tarball = tarball, runner = runner
        )
        cat("\nFull package check passed for ", identity$sha, ".\n", sep = "")
      }
      heavy_state <- if (selection$scope == "source") "omitted" else "passed"
      result_payload <- c(
        run$metadata,
        list(
          repository_contracts = contracts,
          status = "passed",
          heavy_check = heavy_state
        )
      )
      saveRDS(result_payload, file.path(run$directory, "result.rds"))
      finish_review_ready_timing(source_root, run)
      0L
    },
    interrupt = function(cnd) {
      cat("Review-ready cancelled.\n")
      130L
    },
    error = function(cnd) {
      cat("Review-ready failed: ", conditionMessage(cnd), "\n", sep = "")
      1L
    }
  )
  if (!is.null(run) && status != 0L) {
    contract_state <- if (contracts == "running") "failed" else contracts
    run_state <- if (status == 130L) "cancelled" else "failed"
    fail_payload <- c(
      run$metadata,
      list(repository_contracts = contract_state, status = run_state)
    )
    saveRDS(fail_payload, file.path(run$directory, "result.rds"))
    if (dir.exists(file.path(run$directory, "timing"))) {
      finish_review_ready_timing(source_root, run)
    }
  }
  if (!is.null(run)) review_ready_finish_record(run, outcomes)
  as.integer(status)
}
