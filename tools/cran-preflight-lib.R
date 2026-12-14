# Implementation of the non-mutating, tarball-based CRAN preflight command.
# `cran-preflight.R` is the public command; functions live here so deterministic
# policy and subprocess fixtures can exercise them without running a full check.

# Maps the accumulated candidate, tool, and interruption state to the public
# exit-code contract.
preflight_exit_code <- function(
  candidate_failed,
  tool_failed,
  interrupted = FALSE
) {
  if (isTRUE(interrupted)) {
    return(130L)
  }
  if (isTRUE(tool_failed)) {
    return(2L)
  }
  if (isTRUE(candidate_failed)) {
    return(1L)
  }
  0L
}

# Answers whether two available git status records are byte-identical.
worktree_is_unchanged <- function(before, after) {
  !is.na(before) && !is.na(after) && identical(before, after)
}

# Points to the release authority for every stage outside the local command.
preflight_pending_stages <- function() {
  c(release = "Continue with `tools/cran-release.md`.")
}

# Allocates the mutable record every preflight step appends to.
new_preflight_state <- function(evidence_path) {
  state <- new.env(parent = emptyenv())
  state$started <- Sys.time()
  state$evidence_path <- normalizePath(evidence_path, mustWork = TRUE)
  state$steps <- data.frame(
    step = character(),
    status = character(),
    elapsed_seconds = numeric(),
    evidence = character(),
    detail = character(),
    stringsAsFactors = FALSE
  )
  state$candidate_failed <- FALSE
  state$tool_failed <- FALSE
  state$interrupted <- FALSE
  state$candidate_sha <- NA_character_
  state$package <- NA_character_
  state$version <- NA_character_
  state$cran_status <- NA_character_
  state$tarball <- NA_character_
  state$tarball_sha256 <- NA_character_
  state$counts <- c(
    errors = NA_integer_,
    warnings = NA_integer_,
    notes = NA_integer_
  )
  state$note_classifications <- list()
  state$tool_versions <- character()
  state$worktree_before <- NA_character_
  state$worktree_after <- NA_character_
  state
}

# Appends one completed step whose status belongs to the summary vocabulary.
record_preflight_step <- function(
  state,
  step,
  status,
  elapsed,
  evidence,
  detail = ""
) {
  permitted <- c("passed", "failed", "allowed-note", "unavailable", "skipped")
  if (!(status %in% permitted)) {
    stop("Unknown preflight step status: ", status, call. = FALSE)
  }
  state$steps <- rbind(
    state$steps,
    data.frame(
      step = step,
      status = status,
      elapsed_seconds = round(as.numeric(elapsed), 3L),
      evidence = as.character(evidence),
      detail = as.character(detail),
      stringsAsFactors = FALSE
    )
  )
  invisible(status)
}

# Collapses one optional value for safe storage in a DCF field or table cell.
single_line <- function(value) {
  value <- if (length(value) == 0L || is.na(value[[1L]])) "" else value[[1L]]
  gsub("[\r\n\t]+", " ", as.character(value))
}

# Renders an optional value, substituting the caller's explicit absence label.
display_or <- function(value, missing) {
  rendered <- single_line(value)
  if (nzchar(rendered)) rendered else missing
}

# Renders a recorded git status without making an empty clean state invisible.
printable_worktree_status <- function(status) {
  if (is.na(status)) {
    return("<unavailable>")
  }
  if (!nzchar(status)) {
    return("<clean>")
  }
  gsub("\n", "; ", status, fixed = TRUE)
}

# Writes the human and machine summaries from a completed state record.
write_preflight_evidence <- function(state, exit_code) {
  evidence_path <- state$evidence_path
  pending_stages <- preflight_pending_stages()
  utils::write.table(
    state$steps,
    file.path(evidence_path, "steps.tsv"),
    sep = "\t",
    row.names = FALSE,
    quote = TRUE,
    na = ""
  )

  tool_versions <- if (length(state$tool_versions) == 0L) {
    ""
  } else {
    paste(
      names(state$tool_versions),
      state$tool_versions,
      sep = "=",
      collapse = "; "
    )
  }
  machine <- data.frame(
    `Exit-Code` = as.character(exit_code),
    `Candidate-SHA` = single_line(state$candidate_sha),
    Package = single_line(state$package),
    Version = single_line(state$version),
    `CRAN-Status` = single_line(state$cran_status),
    Tarball = single_line(state$tarball),
    `Tarball-SHA256` = single_line(state$tarball_sha256),
    Errors = single_line(state$counts[["errors"]]),
    Warnings = single_line(state$counts[["warnings"]]),
    Notes = single_line(state$counts[["notes"]]),
    `Tool-Versions` = single_line(tool_versions),
    `Pending-Stages` = paste(
      names(pending_stages),
      pending_stages,
      sep = "=",
      collapse = "; "
    ),
    `Worktree-Before` = single_line(printable_worktree_status(
      state$worktree_before
    )),
    `Worktree-After` = single_line(printable_worktree_status(
      state$worktree_after
    )),
    `Evidence-Path` = evidence_path,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  write.dcf(machine, file.path(evidence_path, "results.dcf"))

  notes <- if (length(state$note_classifications) == 0L) {
    "- None recorded."
  } else {
    unlist(lapply(seq_along(state$note_classifications), function(index) {
      note <- state$note_classifications[[index]]
      c(
        sprintf("- NOTE %d: `%s`", index, note$status),
        sprintf("  - Policy: %s", single_line(note$policy)),
        sprintf("  - Rationale: %s", single_line(note$rationale)),
        "",
        "  ```text",
        paste0("  ", strsplit(note$normalized, "\n", fixed = TRUE)[[1L]]),
        "  ```"
      )
    }))
  }

  steps <- if (nrow(state$steps) == 0L) {
    c(
      "| Step | Status | Seconds | Evidence | Detail |",
      "|---|---:|---:|---|---|",
      "| _No steps recorded._ |  |  |  |  |"
    )
  } else {
    c(
      "| Step | Status | Seconds | Evidence | Detail |",
      "|---|---:|---:|---|---|",
      apply(state$steps, 1L, function(row) {
        sprintf(
          "| %s | %s | %s | `%s` | %s |",
          row[["step"]], row[["status"]], row[["elapsed_seconds"]],
          row[["evidence"]],
          gsub("|", "\\\\|", single_line(row[["detail"]]), fixed = TRUE)
        )
      })
    )
  }

  summary <- c(
    "# marginplyr CRAN preflight",
    "",
    sprintf("**Exit code: %d**", exit_code),
    "",
    sprintf("- Candidate SHA: `%s`", single_line(state$candidate_sha)),
    sprintf(
      "- Package: `%s` `%s` (`%s`)",
      single_line(state$package), single_line(state$version),
      single_line(state$cran_status)
    ),
    sprintf("- Tarball: `%s`", display_or(state$tarball, "not produced")),
    sprintf(
      "- SHA-256: `%s`",
      display_or(state$tarball_sha256, "not calculated")
    ),
    sprintf(
      "- Check counts: %s ERROR(s), %s WARNING(s), %s NOTE(s)",
      display_or(state$counts[["errors"]], "not run"),
      display_or(state$counts[["warnings"]], "not run"),
      display_or(state$counts[["notes"]], "not run")
    ),
    sprintf("- Tool versions: %s", single_line(tool_versions)),
    sprintf(
      "- Worktree before: `%s`",
      single_line(printable_worktree_status(state$worktree_before))
    ),
    sprintf(
      "- Worktree after: `%s`",
      single_line(printable_worktree_status(state$worktree_after))
    ),
    sprintf("- Evidence: `%s`", evidence_path),
    "",
    "## Steps",
    "",
    steps,
    "",
    "## NOTE classifications",
    "",
    notes,
    "",
    "## Pending release stages",
    "",
    paste0("- ", unname(pending_stages))
  )
  writeLines(summary, file.path(evidence_path, "summary.md"))
  invisible(summary)
}

# Reads exactly one DESCRIPTION record from the path supplied by its caller.
read_description <- function(path) {
  description <- read.dcf(path)
  if (nrow(description) != 1L) {
    stop("DESCRIPTION must contain exactly one DCF record.", call. = FALSE)
  }
  description
}

# Reads one trimmed DESCRIPTION field, optionally admitting its absence.
description_value <- function(description, field, required = TRUE) {
  if (!(field %in% colnames(description))) {
    if (required) {
      stop("DESCRIPTION is missing `", field, "`.", call. = FALSE)
    }
    return(NA_character_)
  }
  trimws(description[[1L, field]])
}

# Answers whether one installed version satisfies its declared comparison.
version_satisfies <- function(installed, operator, required) {
  if (!nzchar(operator)) {
    return(TRUE)
  }
  installed <- package_version(installed)
  required <- package_version(required)
  switch(
    operator,
    `>=` = installed >= required,
    `<=` = installed <= required,
    `==` = installed == required,
    `>` = installed > required,
    `<` = installed < required,
    FALSE
  )
}

# Reports installation and version status for every parsed requirement.
check_package_requirements <- function(requirements) {
  if (nrow(requirements) == 0L) {
    return(data.frame(
      package = character(), required = character(), installed = character(),
      available = logical(), stringsAsFactors = FALSE
    ))
  }
  rows <- lapply(seq_len(nrow(requirements)), function(index) {
    package <- requirements$package[[index]]
    available <- requireNamespace(package, quietly = TRUE)
    installed <- if (available) {
      as.character(utils::packageVersion(package))
    } else {
      ""
    }
    required <- paste(
      requirements$operator[[index]],
      requirements$version[[index]]
    )
    required <- trimws(required)
    satisfies <- available && version_satisfies(
      installed,
      requirements$operator[[index]],
      requirements$version[[index]]
    )
    data.frame(
      package = package,
      required = required,
      installed = installed,
      available = satisfies,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# Calculates the candidate hash with the SHA-256 implementation supplied by R.
sha256_file <- function(path) {
  sha256sum <- get0("sha256sum", envir = asNamespace("tools"), inherits = FALSE)
  if (is.null(sha256sum)) {
    stop("This R installation cannot calculate SHA-256.", call. = FALSE)
  }
  unname(as.character(sha256sum(path)))
}

# Verifies tarball naming and DESCRIPTION identity, then returns its unpacked
# path and SHA-256.
verify_candidate_tarball <- function(
  tarball,
  expected_package,
  expected_version,
  unpack_dir
) {
  contents <- utils::untar(tarball, list = TRUE)
  descriptions <- contents[grepl("^[^/]+/DESCRIPTION$", contents)]
  if (length(descriptions) != 1L) {
    stop(
      "The source tarball must contain exactly one package DESCRIPTION.",
      call. = FALSE
    )
  }
  top <- sub("/DESCRIPTION$", "", descriptions[[1L]])
  expected_top <- expected_package
  if (!identical(top, expected_top)) {
    stop(
      "The source tarball directory is `", top,
      "`, expected `", expected_top, "`.",
      call. = FALSE
    )
  }
  dir.create(unpack_dir, recursive = TRUE, showWarnings = FALSE)
  utils::untar(tarball, exdir = unpack_dir)
  package_path <- file.path(unpack_dir, top)
  description <- read_description(file.path(package_path, "DESCRIPTION"))
  package <- description_value(description, "Package")
  version <- description_value(description, "Version")
  identity_matches <- identical(package, expected_package) &&
    identical(version, expected_version)
  if (!identity_matches) {
    stop(
      "The tarball DESCRIPTION does not match the candidate identity.",
      call. = FALSE
    )
  }
  expected_name <- paste0(expected_package, "_", expected_version, ".tar.gz")
  if (!identical(basename(tarball), expected_name)) {
    stop(
      "The source tarball name does not match its DESCRIPTION.",
      call. = FALSE
    )
  }
  list(
    package = package,
    version = version,
    package_path = normalizePath(package_path, mustWork = TRUE),
    sha256 = sha256_file(tarball)
  )
}

# Reports every mismatch between check results, allowed NOTE markers, and the
# release comments the caller supplied.
cran_comments_problems <- function(path, counts, allowed_notes) {
  if (!file.exists(path)) {
    return("cran-comments.md does not exist.")
  }
  lines <- readLines(path, warn = FALSE)
  count_pattern <- paste0(
    "^([0-9]+) errors? \\| ([0-9]+) warnings? \\| ([0-9]+) notes?$"
  )
  positions <- grep(count_pattern, lines, ignore.case = TRUE)
  problems <- character()
  if (length(positions) != 1L) {
    problems <- c(
      problems,
      "cran-comments.md must contain exactly one leading check-count line."
    )
  } else {
    matched <- regmatches(lines[[positions]], regexec(
      count_pattern,
      lines[[positions]],
      ignore.case = TRUE
    ))[[1L]]
    recorded <- as.integer(matched[2L:4L])
    names(recorded) <- c("errors", "warnings", "notes")
    if (!identical(unname(recorded), as.integer(counts))) {
      problems <- c(
        problems,
        sprintf(
          paste0(
            "cran-comments.md records %d/%d/%d ERROR/WARNING/NOTE, ",
            "but the check produced %d/%d/%d."
          ),
          recorded[[1L]], recorded[[2L]], recorded[[3L]],
          counts[["errors"]], counts[["warnings"]], counts[["notes"]]
        )
      )
    }
  }

  for (note in allowed_notes) {
    marker <- note$marker
    if (is.na(marker) || !nzchar(marker)) {
      next
    }
    if (!any(grepl(marker, lines, fixed = TRUE))) {
      problems <- c(
        problems,
        paste0(
          "cran-comments.md does not explain allowed NOTE marker `",
          marker,
          "`."
        )
      )
    }
  }
  problems
}

# Resolves symlinks through the nearest existing ancestor of a prospective path.
resolve_prospective_path <- function(path) {
  ancestor <- path.expand(path)
  suffix <- character()
  while (!file.exists(ancestor) && !dir.exists(ancestor)) {
    parent <- dirname(ancestor)
    if (identical(parent, ancestor)) {
      break
    }
    suffix <- c(basename(ancestor), suffix)
    ancestor <- parent
  }
  resolved <- normalizePath(ancestor, winslash = "/", mustWork = TRUE)
  if (length(suffix) == 0L) {
    return(resolved)
  }
  do.call(file.path, c(list(resolved), as.list(suffix)))
}

# Answers whether a prospective path resolves at or below the repository root.
path_is_inside <- function(path, directory) {
  path <- resolve_prospective_path(path)
  directory <- normalizePath(directory, winslash = "/", mustWork = TRUE)
  identical(path, directory) || startsWith(path, paste0(directory, "/"))
}

# Parses the sole diagnostic option without changing the gate's pass criteria.
parse_preflight_args <- function(args) {
  output <- NULL
  while (length(args) > 0L) {
    argument <- args[[1L]]
    args <- args[-1L]
    if (identical(argument, "--output")) {
      if (length(args) == 0L) {
        stop("`--output` requires a directory path.", call. = FALSE)
      }
      output <- args[[1L]]
      args <- args[-1L]
    } else if (startsWith(argument, "--output=")) {
      output <- sub("^--output=", "", argument)
    } else {
      stop("Unknown argument: ", argument, call. = FALSE)
    }
  }
  if (!is.null(output) && !nzchar(output)) {
    stop("`--output` requires a non-empty directory path.", call. = FALSE)
  }
  output_path <- if (is.null(output)) NULL else resolve_prospective_path(output)
  if (
    !is.null(output) && (
      grepl(.Platform$path.sep, output, fixed = TRUE) ||
        grepl(.Platform$path.sep, output_path, fixed = TRUE)
    )
  ) {
    stop(
      "`--output` must not contain the library path separator `",
      .Platform$path.sep,
      "`.",
      call. = FALSE
    )
  }
  list(output = output)
}

# Runs one subprocess, returning its normalized exit status and captured output.
run_system <- function(
  command,
  args = character(),
  stdout = TRUE,
  env = character()
) {
  quoted <- vapply(args, shQuote, character(1))
  status <- suppressWarnings(system2(
    command,
    quoted,
    stdout = stdout,
    stderr = stdout,
    env = env
  ))
  if (is.character(status)) {
    code <- attr(status, "status")
    if (is.null(code)) {
      code <- 0L
    }
    return(list(status = as.integer(code), output = status))
  }
  list(status = as.integer(status), output = character())
}

# Runs a read-only git query and returns its output or refuses its failure.
git_output <- function(args) {
  result <- run_system("git", args)
  if (result$status != 0L) {
    stop(paste(result$output, collapse = "\n"), call. = FALSE)
  }
  result$output
}

# Captures tracked, index, and untracked non-ignored status as one exact record.
git_status_record <- function() {
  paste(
    git_output(c("status", "--porcelain=v1", "--untracked-files=all")),
    collapse = "\n"
  )
}

# Selects a persistent user-cache location for a uniquely named evidence bundle.
default_evidence_path <- function() {
  root <- file.path(tools::R_user_dir("marginplyr", "cache"), "cran-preflight")
  stamp <- format(Sys.time(), "%Y%m%dT%H%M%S")
  file.path(root, paste0(stamp, "-", Sys.getpid()))
}

# Creates one new evidence directory after proving it is outside the repository.
create_evidence_path <- function(requested, repository_root) {
  path <- if (is.null(requested)) default_evidence_path() else requested
  path <- path.expand(path)
  if (path_is_inside(path, repository_root)) {
    stop(
      "The evidence directory must be outside the repository.",
      call. = FALSE
    )
  }
  if (file.exists(path) || dir.exists(path)) {
    stop("The evidence path already exists: ", path, call. = FALSE)
  }
  if (!dir.create(path, recursive = TRUE, showWarnings = FALSE)) {
    stop("Cannot create the evidence directory: ", path, call. = FALSE)
  }
  normalizePath(path, mustWork = TRUE)
}

# Writes a possibly empty multi-line status record without substituting prose.
write_text_record <- function(value, path) {
  if (is.na(value) || !nzchar(value)) {
    writeLines(character(), path)
  } else {
    writeLines(strsplit(value, "\n", fixed = TRUE)[[1L]], path)
  }
}

# Returns installed versions for the checker packages named by its caller.
checker_versions <- function(packages) {
  versions <- vapply(packages, function(package) {
    if (requireNamespace(package, quietly = TRUE)) {
      as.character(utils::packageVersion(package))
    } else {
      "MISSING"
    }
  }, character(1))
  c(
    R = R.version.string,
    platform = R.version$platform,
    versions
  )
}

# Checks full-Suggests, preflight-tool, package, Quarto, bundled Pandoc, and TeX
# availability without installing any of them.
preflight_prerequisites <- function(description, package, version) {
  # `dependency_requirements()` is sourced by the caller before this file.
  # nolint start: object_usage_linter.
  suggests <- dependency_requirements(description_value(
    description,
    "Suggests",
    required = FALSE
  ))
  preflight <- dependency_requirements(description_value(
    description,
    "Config/Needs/preflight",
    required = FALSE
  ))
  # nolint end
  if (nrow(preflight) == 0L) {
    stop(
      "DESCRIPTION declares no `Config/Needs/preflight` packages.",
      call. = FALSE
    )
  }
  requirements <- rbind(suggests, preflight)
  requirements <- requirements[
    !duplicated(requirements$package),
    ,
    drop = FALSE
  ]
  package_requirements <- check_package_requirements(requirements)

  self_available <- requireNamespace(package, quietly = TRUE)
  self_version <- if (self_available) {
    as.character(utils::packageVersion(package))
  } else {
    ""
  }
  self_ok <- self_available && identical(self_version, version)

  executables <- Sys.which(c("quarto", "pdflatex", "makeindex"))
  quarto <- if (nzchar(executables[["quarto"]])) {
    run_system(executables[["quarto"]], "--version")
  } else {
    list(status = 1L, output = character())
  }
  pandoc <- if (nzchar(executables[["quarto"]])) {
    run_system(executables[["quarto"]], c("pandoc", "--version"))
  } else {
    list(status = 1L, output = character())
  }

  missing <- package_requirements$package[!package_requirements$available]
  problems <- character()
  if (length(missing) > 0L) {
    problems <- c(
      problems,
      paste0(
        "Missing or too-old R packages: ",
        paste(missing, collapse = ", "),
        "."
      )
    )
  }
  if (!self_ok) {
    problems <- c(
      problems,
      paste0(
        "Installed `", package, "` must be version ", version,
        " so Quarto can build this candidate's vignettes."
      )
    )
  }
  missing_executables <- names(executables)[!nzchar(executables)]
  if (length(missing_executables) > 0L) {
    problems <- c(
      problems,
      paste0(
        "Missing command-line prerequisites: ",
        paste(missing_executables, collapse = ", "),
        "."
      )
    )
  }
  if (quarto$status != 0L || pandoc$status != 0L) {
    problems <- c(
      problems,
      "Quarto or its bundled Pandoc could not report a version."
    )
  }

  quarto_version <- if (length(quarto$output) > 0L) quarto$output[[1L]] else ""
  pandoc_version <- if (length(pandoc$output) > 0L) pandoc$output[[1L]] else ""

  list(
    problems = problems,
    package_requirements = package_requirements,
    self_version = if (self_available) self_version else "MISSING",
    quarto_version = quarto_version,
    pandoc_version = pandoc_version,
    preflight_packages = preflight$package,
    suggest_packages = suggests$package
  )
}

# Archives the repository's clean HEAD and builds exactly one source tarball in
# the external evidence workspace.
build_candidate_tarball <- function(
  repository_root,
  evidence_path,
  package,
  version
) {
  workspace <- file.path(evidence_path, "build-workspace")
  source <- file.path(workspace, "source")
  dir.create(source, recursive = TRUE)
  archive <- file.path(workspace, "candidate.tar")
  archive_log <- file.path(evidence_path, "git-archive.log")
  original_directory <- setwd(repository_root)
  on.exit(setwd(original_directory), add = TRUE)
  archive_result <- run_system(
    "git",
    c("archive", "--format=tar", paste0("--output=", archive), "HEAD"),
    stdout = archive_log
  )
  if (archive_result$status != 0L) {
    stop(
      "git archive could not create the disposable source tree.",
      call. = FALSE
    )
  }
  setwd(original_directory)
  utils::untar(archive, exdir = source)

  build_log <- file.path(evidence_path, "build.log")
  setwd(workspace)
  build_result <- run_system(
    file.path(R.home("bin"), "R"),
    c("CMD", "build", source),
    stdout = build_log
  )
  if (build_result$status != 0L) {
    stop("R CMD build failed; see build.log.", call. = FALSE)
  }
  tarballs <- list.files(
    workspace,
    pattern = "[.]tar[.]gz$",
    full.names = TRUE
  )
  if (length(tarballs) != 1L) {
    stop(
      sprintf(
        "R CMD build produced %d source tarballs; expected exactly one.",
        length(tarballs)
      ),
      call. = FALSE
    )
  }
  expected <- paste0(package, "_", version, ".tar.gz")
  destination <- file.path(evidence_path, expected)
  if (!file.rename(tarballs[[1L]], destination)) {
    stop(
      "Cannot retain the candidate tarball in the evidence bundle.",
      call. = FALSE
    )
  }
  destination
}

# Evaluates one expression while sending its output and messages to one log.
capture_console <- function(path, code) {
  connection <- file(path, open = "wt")
  sink(connection, type = "output")
  sink(connection, type = "message")
  on.exit({
    sink(type = "message")
    sink(type = "output")
    close(connection)
  }, add = TRUE)
  force(code)
}

# Prints only detected spelling findings, so an agent can repair the source
# without creating a second evidence artifact beside the canonical tarball.
report_spelling_findings <- function(findings) {
  if (nrow(findings) > 0L) {
    print(findings)
  }
  invisible(findings)
}

# Runs shipped spelling policy against the unpacked candidate.
run_spelling_check <- function(
  package_path,
  checker = spelling::spell_check_package
) {
  findings <- checker(
    package_path,
    vignettes = TRUE,
    use_wordlist = TRUE
  )
  findings
}

# Records one spelling result as a candidate defect or an unavailable tool.
run_preflight_spelling_step <- function(
  state,
  package_path,
  checker = run_spelling_check
) {
  started <- proc.time()[["elapsed"]]
  findings <- tryCatch(checker(package_path), error = function(cnd) cnd)
  if (inherits(findings, "condition")) {
    record_preflight_step(
      state,
      "spelling",
      "unavailable",
      proc.time()[["elapsed"]] - started,
      "",
      conditionMessage(findings)
    )
    record_problem(state, "tool")
    return(invisible(NULL))
  }

  report_spelling_findings(findings)
  spelling_failed <- nrow(findings) > 0L
  record_preflight_step(
    state,
    "spelling",
    if (spelling_failed) "failed" else "passed",
    proc.time()[["elapsed"]] - started,
    "",
    if (spelling_failed) {
      "Unrecognized words were found."
    } else {
      "No unrecognized words."
    }
  )
  if (spelling_failed) {
    record_problem(state, "candidate")
  }
  invisible(NULL)
}

# Runs package-aware lint policy in the candidate's default load environment.
# Quarto generates executable vignette scripts under inst/doc while building the
# tarball, so lint their maintained .qmd sources rather than those by-products.
# The caller holds `linter_file`, the absolute path of the candidate's
# `.lintr.R`. `.Rbuildignore` keeps that file out of the tarball, so lintr
# cannot find it beside the unpacked candidate.
run_lintr_check <- function(package_path, linter_file) {
  if (!file.exists(linter_file)) {
    stop(
      "The candidate's lint configuration does not exist: ", linter_file,
      call. = FALSE
    )
  }
  pkgload::load_all(package_path, quiet = TRUE)
  # lintr reads an absolute `lintr.linter_file` before it looks for a
  # configuration beside the linted package.
  old <- options(lintr.linter_file = linter_file)
  on.exit(options(old), add = TRUE)
  lintr::lint_package(
    package_path,
    cache = FALSE,
    exclusions = list("R/RcppExports.R", "inst/doc"),
    show_progress = FALSE
  )
}

# Writes one stable, relative location and diagnostic for every lint finding.
report_lint_findings <- function(lints, package_path) {
  package_path <- normalizePath(
    package_path,
    winslash = "/",
    mustWork = TRUE
  )
  package_prefix <- paste0(package_path, "/")
  for (lint in lints) {
    filename <- gsub("\\\\", "/", lint$filename)
    if (startsWith(filename, package_prefix)) {
      filename <- substring(filename, nchar(package_prefix) + 1L)
    }
    cat(
      filename, ":", lint$line_number, ":", lint$column_number,
      ": [", single_line(lint$linter), "] ", single_line(lint$message),
      "\n",
      sep = ""
    )
  }
  invisible(lints)
}

# Records candidate findings separately from loading or linting tool failures.
run_preflight_lintr_step <- function(
  state,
  package_path,
  linter_file,
  checker = run_lintr_check
) {
  started <- proc.time()[["elapsed"]]
  lints <- tryCatch(
    checker(package_path, linter_file),
    error = function(cnd) cnd
  )
  if (inherits(lints, "condition")) {
    record_preflight_step(
      state,
      "lintr",
      "unavailable",
      proc.time()[["elapsed"]] - started,
      "",
      conditionMessage(lints)
    )
    record_problem(state, "tool")
    return(invisible(NULL))
  }

  report_lint_findings(lints, package_path)
  lint_failed <- length(lints) > 0L
  record_preflight_step(
    state,
    "lintr",
    if (lint_failed) "failed" else "passed",
    proc.time()[["elapsed"]] - started,
    "",
    if (lint_failed) "Lint findings were found." else "No lint findings."
  )
  if (lint_failed) {
    record_problem(state, "candidate")
  }
  invisible(NULL)
}

# Runs the repository's shared checktor wrapper against the candidate tarball.
run_checktor <- function(repository_root, tarball, evidence_path) {
  report <- file.path(evidence_path, "checktor-report.md")
  log <- file.path(evidence_path, "checktor.log")
  old <- setwd(repository_root)
  on.exit(setwd(old), add = TRUE)
  result <- run_system(
    file.path(R.home("bin"), "Rscript"),
    c(
      file.path(".github", "scripts", "check-cran-readiness.R"),
      tarball,
      report
    ),
    stdout = log
  )
  report_text <- if (file.exists(report)) {
    paste(readLines(report, warn = FALSE), collapse = "\n")
  } else {
    ""
  }
  list(
    status = result$status,
    tooling_failure = grepl(
      "checktor could not complete:",
      report_text,
      fixed = TRUE
    ) ||
      !file.exists(report),
    report = report,
    log = log
  )
}

# Holds a read-only JSON lease and restores the caller's environment on release.
# `duckdb_json_*` helpers are sourced by the caller before this file.
# nolint start: object_usage_linter.
preflight_json_context <- function(acquire = duckdb_json_acquire,
                                   release = duckdb_json_release) {
  # nolint end
  lease <- acquire(install = FALSE)
  variables <- c(
    "MARGINPLYR_DUCKDB_JSON_EXTENSION",
    "MARGINPLYR_REQUIRED_DUCKDB_JSON"
  )
  old <- Sys.getenv(variables, unset = NA_character_)
  restore <- function() {
    for (name in variables) {
      if (is.na(old[[name]])) {
        Sys.unsetenv(name)
      } else {
        do.call(Sys.setenv, stats::setNames(list(old[[name]]), name))
      }
    }
    release(lease)
  }
  transferred <- FALSE
  on.exit(if (!transferred) restore(), add = TRUE)
  Sys.setenv(MARGINPLYR_DUCKDB_JSON_EXTENSION = lease$path,
             MARGINPLYR_REQUIRED_DUCKDB_JSON = "true")
  transferred <- TRUE
  restore
}

# Prepares JSON once and retains its lease until the formal child has exited.
# `duckdb_json_*` helpers are sourced by the caller before this file.
# nolint start: object_usage_linter.
run_local_cran_preflight <- function(args, repository_root,
                                     acquire = duckdb_json_acquire,
                                     release = duckdb_json_release,
                                     runner = processx::run) {
  # nolint end
  parse_preflight_args(args)
  root <- normalizePath(repository_root, mustWork = TRUE)
  current <- normalizePath(getwd(), mustWork = TRUE)
  actual <- normalizePath(git_output(c("rev-parse", "--show-toplevel"))[[1L]],
                          mustWork = TRUE)
  if (!identical(root, current) || !identical(root, actual)) {
    stop("Run local-cran-preflight.R from the repository root.", call. = FALSE)
  }
  if (nzchar(git_status_record())) {
    stop(
      "The preflight candidate must be clean before JSON preparation.",
      call. = FALSE
    )
  }
  cat("Preparing DuckDB JSON before formal preflight.\n")
  lease <- acquire()
  on.exit(release(lease), add = TRUE)
  env <- Sys.getenv()
  env[["MARGINPLYR_DUCKDB_JSON_EXTENSION"]] <- lease$path
  env[["MARGINPLYR_REQUIRED_DUCKDB_JSON"]] <- "true"
  result <- runner(
    file.path(R.home("bin"), "Rscript"),
    c(file.path(root, "tools", "cran-preflight.R"), args),
    wd = root, env = env, echo = TRUE, error_on_status = FALSE,
    cleanup_tree = TRUE
  )
  as.integer(result$status)
}

# Answers whether a path can appear unescaped in a URI. R CMD check validates
# the package HTML page, where `tools::pkg2HTML()` embeds the installed logo by
# its absolute file path, so a space there becomes an HTML Tidy NOTE.
uri_safe_path <- function(path) {
  grepl("^[A-Za-z0-9/._~:-]+$", path)
}

# Creates the check directory R CMD check runs in, away from the evidence
# bundle, whose standard macOS location contains a space.
create_rcmdcheck_staging <- function(tmpdir = tempdir()) {
  root <- normalizePath(
    tempfile("marginplyr-check-", tmpdir = tmpdir),
    winslash = "/",
    mustWork = FALSE
  )
  if (!uri_safe_path(root)) {
    stop(
      "R CMD check needs a temporary directory whose path has no ",
      "characters a URI must escape; got '", root, "'.",
      call. = FALSE
    )
  }
  if (!dir.create(root)) {
    stop("Cannot create the R CMD check staging directory.", call. = FALSE)
  }
  check_dir <- file.path(root, "check")
  dir.create(check_dir)
  list(root = root, check_dir = check_dir)
}

# Copies the staged check directory into the bundle as `check/` and removes
# the staging directory. It runs on every exit, so an interrupted or failed
# check still leaves its partial directory in the bundle.
retain_rcmdcheck_staging <- function(staging, evidence_path) {
  on.exit(unlink(staging$root, recursive = TRUE), add = TRUE)
  if (!all(file.copy(staging$check_dir, evidence_path, recursive = TRUE))) {
    stop(
      "Cannot retain the R CMD check directory in the evidence bundle.",
      call. = FALSE
    )
  }
  invisible(file.path(evidence_path, "check"))
}

# Runs the sole full R CMD check against an already-built candidate tarball.
# The last three settings make its tests the run CRAN performs whatever the
# caller's environment holds: the CRAN tier, in one process (ADR 0045).
# The check runs in a URI-safe staging directory, then moves into the bundle,
# so its result does not depend on where the bundle lives.
run_rcmdcheck <- function(
  tarball,
  evidence_path,
  checker = rcmdcheck::rcmdcheck,
  tmpdir = tempdir()
) {
  staging <- create_rcmdcheck_staging(tmpdir)
  check_dir <- file.path(evidence_path, "check")
  console <- file.path(evidence_path, "rcmdcheck-console.log")
  retained <- FALSE
  on.exit(if (!retained) {
    try(retain_rcmdcheck_staging(staging, evidence_path), silent = TRUE)
  }, add = TRUE)
  result <- capture_console(
    console,
    checker(
      tarball,
      args = "--as-cran",
      build_args = NULL,
      check_dir = staging$check_dir,
      error_on = "never",
      env = c(
        `_R_CHECK_CRAN_INCOMING_REMOTE_` = "true",
        `_R_CHECK_FORCE_SUGGESTS_` = "true",
        `_R_CHECK_DEPENDS_ONLY_` = "false",
        NOT_CRAN = "false",
        MARGINPLYR_COMPLETE_SUITE = "false",
        TESTTHAT_PARALLEL = "false"
      )
    )
  )
  retained <- TRUE
  retain_rcmdcheck_staging(staging, evidence_path)
  list(result = result, check_dir = check_dir, console = console)
}

# Returns R source that writes a fresh base-only child's two package resolutions
# as one DCF record.
candidate_lib_identity_source <- function() {
  paste(
    "resolved_path <- function(expression) {",
    "  tryCatch(",
    "    normalizePath(expression(), winslash = '/', mustWork = TRUE),",
    "    error = function(cnd) ''",
    "  )",
    "}",
    "identity <- data.frame(",
    paste0(
      "  `Find-Package` = resolved_path(",
      "function() find.package(\"marginplyr\")),"
    ),
    paste0(
      "  `Namespace-Path` = resolved_path(function() ",
      "getNamespaceInfo(loadNamespace(\"marginplyr\"), \"path\")),"
    ),
    "  check.names = FALSE",
    ")",
    "write.dcf(identity, '')",
    sep = "\n"
  )
}

# Classifies a candidate-library record; either missing or divergent resolution
# means the check's package-name-based child could not be verified.
classify_candidate_lib <- function(
  expected_path,
  find_package_path,
  namespace_path
) {
  paths <- vapply(
    list(expected_path, find_package_path, namespace_path),
    single_line,
    character(1)
  )
  matches <- all(nzchar(paths)) &&
    identical(paths[[1L]], paths[[2L]]) &&
    identical(paths[[1L]], paths[[3L]])
  list(
    status = if (matches) "passed" else "unavailable",
    problem = if (matches) NULL else "tool",
    matches = matches,
    expected_path = paths[[1L]],
    find_package_path = paths[[2L]],
    namespace_path = paths[[3L]],
    detail = if (matches) {
      "A fresh base-only child resolved both package paths to the candidate."
    } else {
      paste0(
        "A fresh base-only child did not resolve both package paths to the ",
        "candidate check library."
      )
    }
  )
}

# Verifies installed marginplyr through the check-library-first R_LIBS ordering
# that R CMD check gives package-name-based child processes.
verify_candidate_lib_identity <- function(
  check_dir,
  evidence_path,
  runner = run_system
) {
  package <- "marginplyr"
  check_library <- file.path(check_dir, paste0(package, ".Rcheck"))
  expected_path <- normalizePath(
    file.path(check_library, package),
    winslash = "/",
    mustWork = FALSE
  )
  path_and_lib_path <- getFromNamespace("path_and_libPath", "tools")
  check_libraries <- path_and_lib_path(check_library, Sys.getenv("R_LIBS"))
  r_libs <- if (identical(.Platform$OS.type, "windows")) {
    check_libraries
  } else {
    shQuote(check_libraries)
  }
  child <- tryCatch(
    runner(
      file.path(R.home("bin"), "R"),
      c(
        "--vanilla",
        "--slave",
        "-e",
        candidate_lib_identity_source()
      ),
      stdout = TRUE,
      env = c(
        "R_DEFAULT_PACKAGES=NULL",
        paste0("R_LIBS=", r_libs)
      )
    ),
    error = function(cnd) cnd
  )
  child_record <- if (inherits(child, "condition") || child$status != 0L) {
    NULL
  } else {
    tryCatch(
      read.dcf(textConnection(child$output)),
      error = function(cnd) NULL
    )
  }
  find_package_path <- if (
    !is.null(child_record) && "Find-Package" %in% colnames(child_record)
  ) {
    child_record[[1L, "Find-Package"]]
  } else {
    ""
  }
  namespace_path <- if (
    !is.null(child_record) && "Namespace-Path" %in% colnames(child_record)
  ) {
    child_record[[1L, "Namespace-Path"]]
  } else {
    ""
  }
  identity <- classify_candidate_lib(
    expected_path,
    find_package_path,
    namespace_path
  )
  write.dcf(
    data.frame(
      `Expected-Path` = identity$expected_path,
      `Find-Package` = identity$find_package_path,
      `Namespace-Path` = identity$namespace_path,
      Match = tolower(as.character(identity$matches)),
      check.names = FALSE
    ),
    evidence_path,
    keep.white = c("Expected-Path", "Find-Package", "Namespace-Path")
  )
  identity$evidence <- evidence_path
  identity
}

# Answers whether R CMD check could not read a configured repository index.
# Such a remote outage says nothing about the candidate and keeps the command's
# infrastructure-failure exit contract.
rcmdcheck_repository_outage <- function(result) {
  conditions <- c(result$errors, result$warnings, result$notes)
  if (length(conditions) == 0L) {
    return(FALSE)
  }
  # The policy verifier and R CMD check both use R's current standard-repository
  # table, so outage classification must read that same internal authority.
  standard_repositories <- getFromNamespace(
    ".get_standard_repository_URLs",
    "tools"
  )
  standard_urls <- unname(standard_repositories())
  standard_hosts <- sub(
    "^https?://([^/:?#]+).*$",
    "\\1",
    standard_urls,
    ignore.case = TRUE
  )
  condition_is_outage <- function(condition) {
    lines <- strsplit(condition, "\n", fixed = TRUE)[[1L]]
    if (!grepl(
      "^[*]?[[:space:]]*checking CRAN incoming feasibility[[:space:]]+[.]{3}",
      lines[[1L]],
      ignore.case = TRUE,
      perl = TRUE
    )) {
      return(FALSE)
    }
    index_pattern <- paste0(
      ".*unable to access index for repository[[:space:]]+",
      "(https?://[^[:space:]]+):$"
    )
    index_lines <- lines[grepl(
      index_pattern,
      lines,
      ignore.case = TRUE,
      perl = TRUE
    )]
    if (length(index_lines) == 0L) {
      return(FALSE)
    }
    urls <- sub(
      index_pattern,
      "\\1",
      index_lines,
      ignore.case = TRUE,
      perl = TRUE
    )
    hosts <- sub("^https?://([^/:?#]+).*$", "\\1", urls, ignore.case = TRUE)
    any(tolower(hosts) %in% tolower(standard_hosts))
  }
  any(vapply(conditions, condition_is_outage, logical(1)))
}

# Classifies structured R CMD check output before any conditional follow-up.
# `test_budget_problem` is `cran_test_budget_problem()`'s answer for the same
# check; it counts only against a check that completed without an ERROR,
# because a failing test script never records the time the budget reads.
classify_rcmdcheck_result <- function(
  result,
  cran_status,
  test_budget_problem = NULL
) {
  process_status <- suppressWarnings(as.integer(result$status))
  if (length(process_status) != 1L || is.na(process_status)) {
    process_status <- NA_integer_
  }
  timeout <- isTRUE(result$timeout)
  counts <- c(
    errors = length(result$errors),
    warnings = length(result$warnings),
    notes = length(result$notes)
  )
  classifications <- lapply(
    result$notes,
    # `classify_cran_note()` is sourced by the caller before this file.
    classify_cran_note, # nolint: object_usage_linter.
    cran_status = cran_status
  )
  unknown_notes <- vapply(
    classifications,
    function(note) identical(note$status, "unknown-note"),
    logical(1)
  )
  completed <- identical(process_status, 0L) && !timeout
  over_budget <- completed && counts[["errors"]] == 0L &&
    !is.null(test_budget_problem)
  has_failures <- counts[["errors"]] > 0L ||
    counts[["warnings"]] > 0L || any(unknown_notes) || over_budget
  status_text <- if (is.na(process_status)) "unavailable" else process_status

  if (rcmdcheck_repository_outage(result)) {
    return(list(
      status = "unavailable",
      problem = "tool",
      counts = counts,
      classifications = classifications,
      detail = "R CMD check could not read a configured repository index."
    ))
  }

  if (!completed && !has_failures) {
    return(list(
      status = "unavailable",
      problem = "tool",
      counts = counts,
      classifications = classifications,
      detail = sprintf(
        paste0(
          "R CMD check was incomplete (process status %s; timeout %s) and ",
          "reported no candidate diagnostic."
        ),
        status_text,
        timeout
      )
    ))
  }

  has_allowed <- length(classifications) > 0L && !any(unknown_notes)
  list(
    status = if (has_failures) {
      "failed"
    } else if (has_allowed) {
      "allowed-note"
    } else {
      "passed"
    },
    problem = if (has_failures) "candidate" else NULL,
    counts = counts,
    classifications = classifications,
    detail = if (over_budget) test_budget_problem else NULL
  )
}

# Answers whether R CMD check could have installed the candidate library whose
# resolution the preflight must retain, including completed tool failures.
check_needs_candidate_identity <- function(result, outcome) {
  process_status <- suppressWarnings(as.integer(result$status))
  completed <- identical(process_status, 0L) && !isTRUE(result$timeout)
  completed || !identical(outcome$status, "unavailable")
}

# Answers whether any structured check condition reports a URL problem.
check_reports_url_problem <- function(result) {
  conditions <- c(result$errors, result$warnings, result$notes)
  if (length(conditions) == 0L) {
    return(FALSE)
  }
  patterns <- c(
    "checking URLs",
    "invalid URL",
    "URL.*(?:unavailable|redirect|status|timeout|resolve)",
    "Found the following.*URL"
  )
  any(vapply(patterns, function(pattern) {
    any(grepl(pattern, conditions, ignore.case = TRUE, perl = TRUE))
  }, logical(1)))
}

# Converts urlchecker's list columns into cells safe for a retained TSV.
character_url_results <- function(results) {
  data <- as.data.frame(results)
  data[] <- lapply(data, function(column) {
    if (is.list(column)) {
      vapply(column, paste, character(1), collapse = "; ")
    } else {
      as.character(column)
    }
  })
  data
}

# Classifies each failed URL observation as actionable or unavailable.
classify_url_results <- function(results) {
  data <- character_url_results(results)
  if (nrow(data) == 0L) {
    return(character())
  }
  vapply(seq_len(nrow(data)), function(index) {
    value <- function(name) {
      if (name %in% names(data)) data[[name]][[index]] else ""
    }
    status <- suppressWarnings(as.integer(value("Status")))
    text <- paste(value("Status"), value("Message"), value("New"))
    if (nzchar(value("New")) || identical(status, 301L)) {
      return("failed")
    }
    if (
      !is.na(status) && status >= 400L && status < 500L &&
        !(status %in% c(408L, 429L))
    ) {
      return("failed")
    }
    if (grepl(
      "malformed|invalid|contains spaces|not in canonical form",
      text,
      ignore.case = TRUE
    )) {
      return("failed")
    }
    service_status <- !is.na(status) &&
      (status >= 500L || status %in% c(408L, 429L))
    unavailable_message <- grepl(
      "timeout|timed out|rate.?limit|could not resolve|name resolution|DNS",
      text,
      ignore.case = TRUE
    )
    if (service_status || unavailable_message) {
      return("unavailable")
    }
    "unavailable"
  }, character(1))
}

# Performs the one bounded, read-only URL retry and retains its observations.
run_url_diagnostic <- function(package_path, evidence_path, delay = 5) {
  Sys.sleep(delay)
  log <- file.path(evidence_path, "url-diagnostic.log")
  results <- capture_console(log, {
    setTimeLimit(elapsed = 120, transient = TRUE)
    on.exit(
      setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE),
      add = TRUE
    )
    urlchecker::url_check(
      package_path,
      parallel = TRUE,
      progress = FALSE,
      fail = FALSE
    )
  })
  table <- character_url_results(results)
  table_path <- file.path(evidence_path, "url-diagnostic.tsv")
  utils::write.table(
    table,
    table_path,
    sep = "\t",
    row.names = FALSE,
    quote = TRUE,
    na = ""
  )
  list(
    classifications = classify_url_results(results),
    evidence = table_path,
    log = log
  )
}

# Writes every NOTE disposition and its complete normalized signature to TSV.
write_note_results <- function(classifications, evidence_path) {
  data <- if (length(classifications) == 0L) {
    data.frame(
      status = character(), policy = character(), rationale = character(),
      marker = character(), normalized = character(), stringsAsFactors = FALSE
    )
  } else {
    do.call(rbind, lapply(classifications, function(note) {
      data.frame(
        status = note$status,
        policy = single_line(note$policy),
        rationale = single_line(note$rationale),
        marker = single_line(note$marker),
        normalized = single_line(note$normalized),
        stringsAsFactors = FALSE
      )
    }))
  }
  path <- file.path(evidence_path, "notes.tsv")
  utils::write.table(
    data,
    path,
    sep = "\t",
    row.names = FALSE,
    quote = TRUE,
    na = ""
  )
  path
}

# Marks the state with one candidate or tooling failure.
record_problem <- function(state, kind) {
  if (identical(kind, "candidate")) {
    state$candidate_failed <- TRUE
  } else {
    state$tool_failed <- TRUE
  }
  invisible(kind)
}

# Executes every required check in release order after preconditions hold.
run_preflight_pipeline <- function(state, repository_root, description) {
  evidence <- state$evidence_path
  transient_directories <- file.path(
    evidence,
    c("build-workspace", "candidate-source")
  )
  on.exit(unlink(transient_directories, recursive = TRUE), add = TRUE)

  started <- proc.time()[["elapsed"]]
  prerequisites <- preflight_prerequisites(
    description,
    state$package,
    state$version
  )
  versions <- checker_versions(unique(c(
    prerequisites$preflight_packages,
    "spelling"
  )))
  state$tool_versions <- c(
    versions,
    Quarto = prerequisites$quarto_version,
    Pandoc = prerequisites$pandoc_version,
    TeX = unname(Sys.which("pdflatex"))
  )
  prerequisite_table <- file.path(evidence, "prerequisites.tsv")
  utils::write.table(
    prerequisites$package_requirements,
    prerequisite_table,
    sep = "\t",
    row.names = FALSE,
    quote = TRUE,
    na = ""
  )
  if (length(prerequisites$problems) > 0L) {
    record_preflight_step(
      state,
      "prerequisites",
      "unavailable",
      proc.time()[["elapsed"]] - started,
      prerequisite_table,
      paste(prerequisites$problems, collapse = " ")
    )
    cat(paste(prerequisites$problems, collapse = "\n"), "\n", file = stderr())
    cat(
      "Preflight-tool hint: install Config/Needs/preflight packages: ",
      paste(prerequisites$preflight_packages, collapse = ", "), ".\n",
      file = stderr(),
      sep = ""
    )
    cat(
      "Full-Suggests hint: install every declared Suggest at its recorded ",
      "minimum version. Preflight installs nothing.\n",
      file = stderr(),
      sep = ""
    )
    record_problem(state, "tool")
    return(invisible(NULL))
  }
  json_release <- tryCatch(preflight_json_context(), error = function(cnd) cnd)
  if (inherits(json_release, "condition")) {
    record_preflight_step(
      state, "prerequisites", "unavailable",
      proc.time()[["elapsed"]] - started, prerequisite_table,
      paste("DuckDB JSON prerequisite:", conditionMessage(json_release))
    )
    cat("DuckDB JSON prerequisite: ", conditionMessage(json_release), "\n",
        file = stderr(), sep = "")
    record_problem(state, "tool")
    return(invisible(NULL))
  }
  on.exit(json_release(), add = TRUE)
  record_preflight_step(
    state,
    "prerequisites",
    "passed",
    proc.time()[["elapsed"]] - started,
    prerequisite_table,
    paste0(
      "All declared tools, Suggests, DuckDB JSON, Quarto, Pandoc, and TeX ",
      "are available."
    )
  )

  started <- proc.time()[["elapsed"]]
  tarball <- tryCatch(
    build_candidate_tarball(
      repository_root,
      evidence,
      state$package,
      state$version
    ),
    error = function(cnd) cnd
  )
  if (inherits(tarball, "condition")) {
    record_preflight_step(
      state,
      "build",
      "failed",
      proc.time()[["elapsed"]] - started,
      file.path(evidence, "build.log"),
      conditionMessage(tarball)
    )
    record_problem(state, "candidate")
    return(invisible(NULL))
  }
  record_preflight_step(
    state,
    "build",
    "passed",
    proc.time()[["elapsed"]] - started,
    tarball,
    "Built exactly one source tarball from git archive HEAD."
  )

  started <- proc.time()[["elapsed"]]
  unpacked <- file.path(evidence, "candidate-source")
  identity <- tryCatch(
    verify_candidate_tarball(
      tarball,
      state$package,
      state$version,
      unpacked
    ),
    error = function(cnd) cnd
  )
  if (inherits(identity, "condition")) {
    record_preflight_step(
      state,
      "tarball-identity",
      "failed",
      proc.time()[["elapsed"]] - started,
      tarball,
      conditionMessage(identity)
    )
    record_problem(state, "tool")
    return(invisible(NULL))
  }
  state$tarball <- basename(tarball)
  state$tarball_sha256 <- identity$sha256
  manifest <- file.path(evidence, "SHA256SUMS")
  writeLines(paste(identity$sha256, basename(tarball)), manifest)
  record_preflight_step(
    state,
    "tarball-identity",
    "passed",
    proc.time()[["elapsed"]] - started,
    manifest,
    "Tarball name, directory, DESCRIPTION, and SHA-256 agree."
  )

  # The pipeline runs only after worktree-before found the repository root
  # clean at the candidate SHA, so its `.lintr.R` is the candidate's.
  run_preflight_lintr_step(
    state,
    identity$package_path,
    file.path(repository_root, ".lintr.R")
  )
  run_preflight_spelling_step(state, identity$package_path)

  started <- proc.time()[["elapsed"]]
  checktor <- tryCatch(
    run_checktor(repository_root, tarball, evidence),
    error = function(cnd) cnd
  )
  if (inherits(checktor, "condition")) {
    record_preflight_step(
      state,
      "checktor",
      "unavailable",
      proc.time()[["elapsed"]] - started,
      file.path(evidence, "checktor.log"),
      conditionMessage(checktor)
    )
    record_problem(state, "tool")
  } else if (checktor$status != 0L) {
    kind <- if (checktor$tooling_failure) "tool" else "candidate"
    record_preflight_step(
      state,
      "checktor",
      if (identical(kind, "tool")) "unavailable" else "failed",
      proc.time()[["elapsed"]] - started,
      checktor$report,
      "The shared checktor gate did not pass."
    )
    record_problem(state, kind)
  } else {
    record_preflight_step(
      state,
      "checktor",
      "passed",
      proc.time()[["elapsed"]] - started,
      checktor$report,
      "The reviewed checktor baseline matched exactly."
    )
  }

  started <- proc.time()[["elapsed"]]
  check <- tryCatch(
    run_rcmdcheck(tarball, evidence),
    error = function(cnd) cnd
  )
  if (inherits(check, "condition")) {
    record_preflight_step(
      state,
      "R-CMD-check",
      "unavailable",
      proc.time()[["elapsed"]] - started,
      file.path(evidence, "rcmdcheck-console.log"),
      conditionMessage(check)
    )
    record_problem(state, "tool")
    return(invisible(NULL))
  }

  result <- check$result
  outcome <- classify_rcmdcheck_result(
    result,
    state$cran_status,
    # `cran_test_budget_problem()` is sourced by the caller before this file.
    # nolint next: object_usage_linter.
    test_budget_problem = cran_test_budget_problem(
      Sys.glob(file.path(check$check_dir, "*.Rcheck"))
    )
  )
  state$counts <- outcome$counts
  classifications <- outcome$classifications
  state$note_classifications <- classifications
  note_path <- write_note_results(classifications, evidence)

  rcmdcheck_unavailable <- identical(outcome$status, "unavailable")
  if (rcmdcheck_unavailable) {
    record_preflight_step(
      state,
      "R-CMD-check",
      "unavailable",
      proc.time()[["elapsed"]] - started,
      check$console,
      outcome$detail
    )
    record_problem(state, outcome$problem)
  } else {
    record_preflight_step(
      state,
      "R-CMD-check",
      outcome$status,
      proc.time()[["elapsed"]] - started,
      check$check_dir,
      paste(c(
        sprintf(
          "%d ERROR(s), %d WARNING(s), %d NOTE(s); classifications: %s.",
          state$counts[["errors"]], state$counts[["warnings"]],
          state$counts[["notes"]], note_path
        ),
        outcome$detail
      ), collapse = " ")
    )
    if (!is.null(outcome$problem)) {
      record_problem(state, outcome$problem)
    }
  }

  if (check_needs_candidate_identity(result, outcome)) {
    identity_started <- proc.time()[["elapsed"]]
    candidate_identity <- verify_candidate_lib_identity(
      check$check_dir,
      file.path(evidence, "candidate-library-identity.dcf")
    )
    record_preflight_step(
      state,
      "candidate-library-identity",
      candidate_identity$status,
      proc.time()[["elapsed"]] - identity_started,
      candidate_identity$evidence,
      candidate_identity$detail
    )
    if (!candidate_identity$matches) {
      record_problem(state, candidate_identity$problem)
      return(invisible(NULL))
    }
  }
  if (rcmdcheck_unavailable) {
    return(invisible(NULL))
  }

  started <- proc.time()[["elapsed"]]
  if (check_reports_url_problem(result)) {
    diagnostic <- tryCatch(
      run_url_diagnostic(identity$package_path, evidence),
      error = function(cnd) cnd
    )
    if (inherits(diagnostic, "condition")) {
      record_preflight_step(
        state,
        "URL-diagnostic",
        "unavailable",
        proc.time()[["elapsed"]] - started,
        file.path(evidence, "url-diagnostic.log"),
        conditionMessage(diagnostic)
      )
      record_problem(state, "tool")
    } else {
      statuses <- diagnostic$classifications
      status <- if (any(statuses == "unavailable")) {
        "unavailable"
      } else if (any(statuses == "failed")) {
        "failed"
      } else {
        "passed"
      }
      record_preflight_step(
        state,
        "URL-diagnostic",
        status,
        proc.time()[["elapsed"]] - started,
        diagnostic$evidence,
        "One bounded read-only retry followed the check's URL finding."
      )
      if (identical(status, "unavailable")) {
        record_problem(state, "tool")
      } else if (identical(status, "failed")) {
        record_problem(state, "candidate")
      }
    }
  } else {
    record_preflight_step(
      state,
      "URL-diagnostic",
      "skipped",
      proc.time()[["elapsed"]] - started,
      "",
      "R CMD check reported no URL problem."
    )
  }

  started <- proc.time()[["elapsed"]]
  allowed_notes <- Filter(
    function(note) identical(note$status, "allowed-note"),
    classifications
  )
  comments_problems <- cran_comments_problems(
    file.path(repository_root, "cran-comments.md"),
    state$counts,
    allowed_notes
  )
  comments_evidence <- file.path(evidence, "cran-comments-result.txt")
  writeLines(
    if (length(comments_problems) == 0L) "Passed." else comments_problems,
    comments_evidence
  )
  record_preflight_step(
    state,
    "cran-comments",
    if (length(comments_problems) == 0L) "passed" else "failed",
    proc.time()[["elapsed"]] - started,
    comments_evidence,
    if (length(comments_problems) == 0L) {
      "Counts and allowed-NOTE explanations match."
    } else {
      paste(comments_problems, collapse = " ")
    }
  )
  if (length(comments_problems) > 0L) {
    record_problem(state, "candidate")
  }
  invisible(NULL)
}

# Owns invocation validation, worktree bracketing, final evidence, and the
# public exit code.
cran_preflight_cli <- function(
  args,
  expected_root,
  pipeline = run_preflight_pipeline
) {
  parsed <- tryCatch(parse_preflight_args(args), error = function(cnd) cnd)
  if (inherits(parsed, "condition")) {
    cat(conditionMessage(parsed), "\n", file = stderr())
    return(2L)
  }

  expected_root <- normalizePath(expected_root, mustWork = TRUE)
  actual_root <- tryCatch(
    normalizePath(
      git_output(c("rev-parse", "--show-toplevel"))[[1L]],
      mustWork = TRUE
    ),
    error = function(cnd) cnd
  )
  current_root <- normalizePath(getwd(), mustWork = TRUE)
  root_matches <- !inherits(actual_root, "condition") &&
    identical(actual_root, expected_root) &&
    identical(current_root, expected_root)
  if (!root_matches) {
    cat(
      paste0(
        "Run `Rscript tools/cran-preflight.R` from the marginplyr ",
        "repository root.\n"
      ),
      file = stderr()
    )
    return(2L)
  }

  description <- tryCatch(
    read_description(file.path(expected_root, "DESCRIPTION")),
    error = function(cnd) cnd
  )
  is_marginplyr <- !inherits(description, "condition") &&
    identical(description_value(description, "Package"), "marginplyr")
  if (!is_marginplyr) {
    cat(
      "The current directory is not the marginplyr repository root.\n",
      file = stderr()
    )
    return(2L)
  }

  evidence <- tryCatch(
    create_evidence_path(parsed$output, expected_root),
    error = function(cnd) cnd
  )
  if (inherits(evidence, "condition")) {
    cat(conditionMessage(evidence), "\n", file = stderr())
    return(2L)
  }
  state <- new_preflight_state(evidence)
  state$package <- description_value(description, "Package")
  state$version <- description_value(description, "Version")
  state$cran_status <- description_value(
    description,
    "Config/marginplyr/cran-status"
  )
  state$candidate_sha <- tryCatch(
    git_output(c("rev-parse", "HEAD"))[[1L]],
    error = function(cnd) NA_character_
  )
  state$worktree_before <- tryCatch(
    git_status_record(),
    error = function(cnd) NA_character_
  )
  write_text_record(
    state$worktree_before,
    file.path(evidence, "worktree-before.txt")
  )

  if (is.na(state$worktree_before)) {
    record_preflight_step(
      state, "worktree-before", "unavailable", 0,
      file.path(evidence, "worktree-before.txt"),
      "git status could not be recorded."
    )
    state$tool_failed <- TRUE
  } else if (nzchar(state$worktree_before)) {
    record_preflight_step(
      state, "worktree-before", "failed", 0,
      file.path(evidence, "worktree-before.txt"),
      paste0(
        "The release candidate has tracked, index, or untracked non-ignored ",
        "changes."
      )
    )
    state$candidate_failed <- TRUE
  } else {
    record_preflight_step(
      state, "worktree-before", "passed", 0,
      file.path(evidence, "worktree-before.txt"),
      "The candidate is clean."
    )
  }

  if (!state$candidate_failed && !state$tool_failed) {
    tryCatch(
      pipeline(state, expected_root, description),
      interrupt = function(cnd) {
        state$interrupted <- TRUE
        record_preflight_step(
          state,
          "interruption",
          "unavailable",
          difftime(Sys.time(), state$started, units = "secs"),
          evidence,
          "The preflight was interrupted."
        )
      },
      error = function(cnd) {
        state$tool_failed <- TRUE
        record_preflight_step(
          state,
          "preflight",
          "unavailable",
          difftime(Sys.time(), state$started, units = "secs"),
          evidence,
          conditionMessage(cnd)
        )
      }
    )
  }

  after_started <- proc.time()[["elapsed"]]
  state$worktree_after <- tryCatch(
    git_status_record(),
    error = function(cnd) NA_character_
  )
  write_text_record(
    state$worktree_after,
    file.path(evidence, "worktree-after.txt")
  )
  unchanged <- worktree_is_unchanged(
    state$worktree_before,
    state$worktree_after
  )
  record_preflight_step(
    state,
    "worktree-after",
    if (unchanged) "passed" else "failed",
    proc.time()[["elapsed"]] - after_started,
    file.path(evidence, "worktree-after.txt"),
    if (unchanged) {
      "The byte-for-byte git status record is unchanged."
    } else {
      paste0(
        "The repository status changed while preflight ran; this is a tool ",
        "failure."
      )
    }
  )
  if (!unchanged) {
    state$tool_failed <- TRUE
  }

  exit_code <- preflight_exit_code(
    state$candidate_failed,
    state$tool_failed,
    state$interrupted
  )
  evidence_result <- tryCatch(
    write_preflight_evidence(state, exit_code),
    error = function(cnd) cnd
  )
  if (inherits(evidence_result, "condition")) {
    cat(
      "Could not finish the evidence bundle: ",
      conditionMessage(evidence_result),
      "\n",
      file = stderr(),
      sep = ""
    )
    exit_code <- if (state$interrupted) 130L else 2L
  }
  cat("CRAN preflight evidence: ", evidence, "\n", sep = "")
  exit_code
}
