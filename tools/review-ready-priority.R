# Proposes tracked order from one local full invocation (ADR 0040).
# Generation writes only invocation artifacts; native testthat owns dispatch.

# Parses literal stems and identifies repeated registrations without changing
# source.
review_ready_priority_parse <- function(description, context) {
  field <- "Config/testthat/start-first"
  connection <- textConnection(description)
  on.exit(close(connection), add = TRUE)
  value <- read.dcf(connection)
  if (!field %in% colnames(value)) {
    return(list(priority = character(), duplicates = character()))
  }
  text <- value[[1L, field]]
  priority <- trimws(strsplit(text, ",", fixed = TRUE)[[1L]])
  if (
    !length(priority) || grepl(",[[:space:]]*$", text) ||
      !all(nzchar(priority)) ||
      !all(grepl("^[A-Za-z0-9_.-]+$", priority))
  ) {
    stop(
      context,
      ": priority must contain unique literal test filename stems; ",
      "invalid or empty entry",
      call. = FALSE
    )
  }
  duplicates <- vapply(
    unique(priority[duplicated(priority)]),
    function(stem) {
      positions <- paste(which(priority == stem), collapse = ", ")
      paste0(stem, " (positions ", positions, ")")
    },
    character(1),
    USE.NAMES = FALSE
  )
  list(priority = priority, duplicates = duplicates)
}

# Reads current metadata strictly; duplicate repair belongs to an explicit Git
# edit.
review_ready_priority_read <- function(description,
                                       context = "current DESCRIPTION") {
  parsed <- review_ready_priority_parse(description, context)
  if (length(parsed$duplicates)) {
    stop(
      context,
      ": priority must contain unique literal test filename stems; ",
      "duplicates: ",
      paste(parsed$duplicates, collapse = "; "),
      call. = FALSE
    )
  }
  parsed$priority
}

# Requires complete literal membership and exact native dispatch for one
# checkout.
review_ready_priority_validate <- function(root,
                                           context = "current DESCRIPTION") {
  priority <- review_ready_priority_read(
    readLines(file.path(root, "DESCRIPTION")), context
  )
  directory <- file.path(root, "tests", "testthat")
  files <- testthat::find_test_scripts(directory, full.names = FALSE)
  stems <- sub("[.][rR]$", "", sub("^test[-_.]?", "", files))
  if (anyDuplicated(stems)) {
    stop(
      context, ": test filenames do not have unique priority stems",
      call. = FALSE
    )
  }
  missing <- setdiff(stems, priority)
  obsolete <- setdiff(priority, stems)
  problems <- c(
    if (length(missing)) {
      paste0("missing registrations: ", paste(missing, collapse = ", "))
    },
    if (length(obsolete)) {
      paste0("obsolete registrations: ", paste(obsolete, collapse = ", "))
    }
  )
  if (length(problems)) {
    stop(context, ": ", paste(problems, collapse = "; "), call. = FALSE)
  }
  dispatched <- testthat::find_test_scripts(
    directory, full.names = FALSE, start_first = priority
  )
  if (!identical(dispatched, files[match(priority, stems)])) {
    stop(
      context,
      ": native dispatch must select every registered file exactly once in ",
      "priority order",
      call. = FALSE
    )
  }
  priority
}

# Archived literal duplicates follow native first-occurrence dispatch semantics.
review_ready_priority_history <- function(description, context) {
  parsed <- review_ready_priority_parse(description, context)
  if (length(parsed$duplicates)) {
    cat(
      "Review-ready ", context, " normalized: ",
      paste(parsed$duplicates, collapse = "; "), "\n",
      sep = ""
    )
  }
  list(priority = unique(parsed$priority), duplicates = parsed$duplicates)
}

# Replaces just the DCF priority field, preserving every other source line.
review_ready_priority_desc <- function(description, priority) {
  start <- grep("^Config/testthat/start-first:", description)
  if (length(start)) {
    following <- which(
      seq_along(description) > start & grepl("^[^[:space:]]", description)
    )
    end <- if (length(following)) following[[1L]] - 1L else length(description)
    before <- head(description, start - 1L)
    after <- if (end < length(description)) {
      description[seq.int(end + 1L, length(description))]
    } else {
      character()
    }
  } else {
    before <- description
    after <- character()
  }
  replacement <- if (length(priority)) {
    c(
      "Config/testthat/start-first:",
      paste0("    ", priority, c(rep(",", length(priority) - 1L), ""))
    )
  } else {
    character()
  }
  c(before, replacement, after)
}

# Greedy list scheduling uses all observed intervals, including skipped work.
review_ready_priority_model <- function(order, durations) {
  workers <- rep(0, 8L)
  for (file in order) {
    worker <- which.min(workers)
    workers[[worker]] <- workers[[worker]] + durations[[file]]
  }
  max(workers)
}

# Builds conservative stable insertion from complete, validated registration.
review_ready_priority_calc <- function(priority, files, measured_priority) {
  stems <- sub("[.][rR]$", "", sub("^test[-_.]?", "", files$file))
  if (anyDuplicated(stems)) {
    stop("test filenames do not have unique priority stems")
  }
  duration <- stats::setNames(files$duration, stems)
  eligible <- stats::setNames(files$eligible, stems)
  native <- c(
    intersect(measured_priority, stems),
    setdiff(stems, measured_priority)
  )
  candidate <- priority
  for (i in seq_along(candidate)) {
    position <- i
    while (position > 1L) {
      later <- candidate[[position]]
      earlier <- candidate[[position - 1L]]
      if (
        !eligible[[earlier]] || !eligible[[later]] ||
          duration[[later]] <= 1.5 * duration[[earlier]] ||
          duration[[later]] - duration[[earlier]] <= 10
      ) {
        break
      }
      candidate[c(position - 1L, position)] <- c(later, earlier)
      position <- position - 1L
    }
  }
  schedule <- function(order) {
    review_ready_priority_model(c(order, setdiff(stems, order)), duration)
  }
  models <- c(
    native = schedule(native),
    current = schedule(priority),
    candidate = schedule(candidate)
  )
  adopt <- models[["current"]] - models[["candidate"]] >= 10
  selected <- if (adopt) candidate else priority
  models <- c(models, selected = schedule(selected))
  list(
    eligible = TRUE, before = priority, current = priority,
    native = native, candidate = candidate, selected = selected,
    adopt_reordering = adopt, models = models, files = files
  )
}

# Revalidates retained raw evidence, unchanged test inputs and dependency
# environment.
review_ready_priority_evidence <- function(root, run) {
  metadata <- readRDS(file.path(run, "invocation.rds"))
  terminal <- readRDS(file.path(run, "result.rds"))
  directory <- file.path(run, "timing")
  manifest <- readRDS(file.path(directory, "manifest.rds"))
  evidence <- readRDS(file.path(directory, "evidence.rds"))
  started <- as.POSIXct(
    strptime(metadata$started_utc, "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
  )
  age <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  if (length(age) != 1L || is.na(age) || age < 0 || age >= 7 * 24 * 60 * 60) {
    stop(
      "invocation evidence expired or has an invalid start time; ",
      "defer to the next ordinary full check"
    )
  }
  expected_terminal <- c(
    metadata,
    list(
      repository_contracts = "passed",
      status = "passed",
      heavy_check = "passed"
    )
  )
  if (
    !identical(metadata$version, 1L) || !identical(metadata$scope, "full") ||
      !is.character(metadata$sha) || length(metadata$sha) != 1L ||
      is.na(metadata$sha) || !grepl("^[0-9a-f]{40}$", metadata$sha) ||
      !identical(terminal, expected_terminal) ||
      !identical(manifest$version, 1L) ||
      !identical(manifest$sha, metadata$sha) ||
      !identical(manifest$started_utc, metadata$started_utc) ||
      !identical(evidence$version, 1L) || !isTRUE(evidence$eligible)
  ) {
    stop("one successful eligible local full result is required")
  }
  hashes <- vapply(
    manifest$contents, digest::digest, character(1),
    algo = "md5", serialize = FALSE
  )
  if (!identical(hashes, manifest$md5)) {
    stop("archived input identities changed")
  }
  # Defined in tools/review-ready-timing.R and sourced by the caller.
  # nolint next: object_usage_linter.
  verified <- review_ready_timing_evidence(
    directory, terminal, "Starting 8 test processes."
  )
  if (!identical(verified, evidence)) {
    stop("available timing evidence changed or is incomplete")
  }
  discovered <- testthat::find_test_scripts(
    file.path(root, "tests", "testthat"), full.names = FALSE
  )
  if (!identical(discovered, manifest$discovered)) {
    stop("test membership changed; defer to the next ordinary full check")
  }
  inputs <- paste0(
    "tests/",
    list.files(file.path(root, "tests"), recursive = TRUE, all.files = TRUE)
  )
  expected <- setdiff(names(manifest$contents), "DESCRIPTION")
  if (!identical(inputs, expected)) {
    stop(
      "test/helper membership changed; defer to the next ordinary full check"
    )
  }
  for (input in inputs) {
    path <- file.path(root, input)
    bytes <- readBin(path, "raw", n = file.info(path)$size)
    if (!identical(bytes, manifest$contents[[input]])) {
      stop("test/helper content changed: ", input)
    }
  }
  description <- readLines(file.path(root, "DESCRIPTION"))
  old_description <- strsplit(
    rawToChar(manifest$contents[["DESCRIPTION"]]), "\n", fixed = TRUE
  )[[1L]]
  if (
    !identical(
      review_ready_priority_desc(description, character()),
      review_ready_priority_desc(old_description, character())
    )
  ) {
    stop(
      "DESCRIPTION changed beyond priority; ",
      "defer to the next ordinary full check"
    )
  }
  cols <- c("Package", "Version", "Built")
  dependencies <- utils::installed.packages()[, cols, drop = FALSE]
  session <- utils::sessionInfo()
  environment_fields <- c(
    "R.version", "platform", "running", "locale", "time.zone",
    "matprod", "BLAS", "LAPACK"
  )
  if (
    !identical(dependencies, manifest$dependencies) ||
      !identical(
        session[environment_fields], manifest$session[environment_fields]
      )
  ) {
    stop(
      "dependency environment changed; defer to the next ordinary full check"
    )
  }
  workers <- lapply(unique(evidence$observations$pid), function(pid) {
    readRDS(file.path(directory, paste0(pid, ".worker.rds")))
  })
  # Locale and time zone are held only to the other workers; why is in
  # tools/review-ready-runner.md, "File timing evidence".
  parent_fields <- setdiff(environment_fields, c("locale", "time.zone"))
  for (worker in workers) {
    for (field in environment_fields) {
      if (!identical(worker$session[[field]], workers[[1L]]$session[[field]])) {
        stop("workers disagree on their environment: ", field)
      }
    }
  }
  for (worker in workers) {
    for (field in parent_fields) {
      if (!identical(worker$session[[field]], manifest$session[[field]])) {
        stop(
          "worker environment differs from the measured environment: ", field
        )
      }
    }
    own_package <- read.dcf(file.path(root, "DESCRIPTION"))[[1L, "Package"]]
    packages <- c(worker$session$otherPkgs, worker$session$loadedOnly)
    for (package in setdiff(names(packages), own_package)) {
      matches <- manifest$dependencies[, "Package"] == package
      versions <- manifest$dependencies[matches, "Version"]
      if (!packages[[package]]$Version %in% versions) {
        stop("worker dependency differs: ", package)
      }
    }
  }
  if (any(!is.finite(evidence$files$duration) | evidence$files$duration < 0)) {
    stop("invalid model durations")
  }
  historical <- review_ready_priority_history(
    old_description,
    paste0("archived DESCRIPTION (SHA ", manifest$sha, ")")
  )
  list(
    manifest = manifest, evidence = evidence, description = description,
    measured_priority = historical$priority,
    historical_duplicates = historical$duplicates
  )
}

# Writes a deterministic patch and explanation under the identified invocation.
# Any optimization/output failure leaves the ordinary check result
# authoritative.
review_ready_priority_propose <- function(root, run) {
  output <- NULL
  tryCatch(
    withCallingHandlers(
      {
        input <- review_ready_priority_evidence(root, run)
        proposal <- review_ready_priority_calc(
          review_ready_priority_validate(root),
          input$evidence$files,
          input$measured_priority
        )
        proposal$sha <- input$manifest$sha
        proposal$historical_duplicates <- input$historical_duplicates
        proposal$identities <- input$manifest$md5
        proposal$movements <- data.frame(
          file = proposal$selected,
          from = match(proposal$selected, proposal$before),
          to = seq_along(proposal$selected)
        )
        output <- tempfile("priority-", tmpdir = run)
        if (!dir.create(output)) {
          stop("cannot create invocation-owned proposal directory")
        }
        after <- review_ready_priority_desc(
          input$description, proposal$selected
        )
        review_ready_priority_read(after, context = "proposed DESCRIPTION")
        changed <- !identical(proposal$before, proposal$selected)
        # Diff two artifact copies; neither the checked source nor installed
        # metadata is edited.
        writeLines(input$description, file.path(output, "before"))
        writeLines(after, file.path(output, "after"))
        patch <- if (changed) {
          processx::run(
            "git",
            c(
              "diff", "--no-index", "--no-ext-diff", "--no-color",
              "--src-prefix=a/", "--dst-prefix=b/", "before", "after"
            ),
            wd = output,
            error_on_status = FALSE
          )
        } else {
          NULL
        }
        if (changed && patch$status != 1L) {
          stop("could not calculate DESCRIPTION patch")
        }
        current_gain <- proposal$models[["current"]] -
          proposal$models[["selected"]]
        native_gain <- proposal$models[["native"]] -
          proposal$models[["selected"]]
        report <- c(
          "# Local test priority proposal",
          paste("Measured SHA:", proposal$sha),
          paste(
            "Archived duplicate normalization:",
            paste(proposal$historical_duplicates, collapse = "; ")
          ),
          paste0(
            "Eligibility: one successful complete local full result; ",
            "eight native workers."
          ),
          "Registration: complete; this proposal changes order only.",
          paste("Optional reordering adopted:", proposal$adopt_reordering),
          paste0(
            "Greedy eight-worker schedule models ",
            "(seconds; not observed speedups or statistical guarantees):"
          ),
          paste(
            names(proposal$models),
            sprintf("%.6f", proposal$models),
            sep = ": "
          ),
          paste(
            "Modeled gain over current order:",
            sprintf("%.6f", current_gain)
          ),
          paste(
            "Modeled gain over native registered-first/append-last dispatch:",
            sprintf("%.6f", native_gain)
          ),
          "",
          "Selected priority:",
          proposal$selected,
          "",
          "File eligibility and measured durations:",
          utils::capture.output(print(proposal$files, row.names = FALSE)),
          "",
          "Archived input identities (MD5):",
          paste(names(proposal$identities), proposal$identities),
          "",
          "Current / optional candidate orders:",
          paste("Current:", paste(proposal$current, collapse = ", ")),
          paste("Candidate:", paste(proposal$candidate, collapse = ", ")),
          "",
          "Proposed positions:",
          utils::capture.output(print(proposal$movements, row.names = FALSE)),
          "",
          paste0(
            "Recalculate against current priority immediately before ",
            "explicit Git application."
          ),
          paste0(
            "Changed tests/helpers, DESCRIPTION beyond priority, ",
            "dependency environment or expired/unavailable evidence defer ",
            "adoption."
          ),
          paste0(
            "Follow tools/review-ready-runner.md",
            "#priority-proposals-and-explicit-adoption ",
            "for inspection and adoption."
          ),
          paste0(
            "The adopted commit needs its own applicable verification; ",
            "never automatically apply a subsequent proposal."
          )
        )
        writeLines(report, file.path(output, "explanation.md"))
        saveRDS(proposal, file.path(output, "proposal.rds"))
        if (changed) {
          patch_text <- strsplit(patch$stdout, "\n", fixed = TRUE)[[1L]]
          patch_text <- sub(
            "a/before", "a/DESCRIPTION", patch_text, fixed = TRUE
          )
          patch_text <- sub(
            "b/after", "b/DESCRIPTION", patch_text, fixed = TRUE
          )
          writeLines(patch_text, file.path(output, "priority.patch"))
        }
        unlink(file.path(output, c("before", "after")))
        suffix <- if (changed) {
          " (reviewable patch; source unchanged)\n"
        } else {
          " (unchanged priority; no patch)\n"
        }
        cat("Review-ready priority proposal: ", output, suffix, sep = "")
        proposal$directory <- output
        proposal
      },
      warning = function(cnd) stop(conditionMessage(cnd))
    ),
    error = function(cnd) {
      if (!is.null(output)) unlink(file.path(output, "priority.patch"))
      reason <- conditionMessage(cnd)
      cat("Review-ready priority proposal disabled: ", reason, "\n", sep = "")
      list(eligible = FALSE, reason = reason)
    }
  )
}
