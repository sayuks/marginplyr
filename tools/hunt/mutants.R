#!/usr/bin/env Rscript
# Do the tests fail when a behaviour is broken? Runs the test files matching
# FILTER, as `testthat::test_local()` reads it, on a copy of SOURCE, then once
# per mutant on a new copy with that mutant's edit applied.
#
#   Rscript tools/hunt/mutants.R MUTANTS FILTER [SOURCE]
#
# SOURCE is a package directory, by default the working directory. MUTANTS is
# an R file that leaves `mutants`, a named list of edits, each
# `c(file = "<path>", from = "<text>", to = "<text>")`, whose `from` occurs
# exactly once in that file.
#
# The unedited copy runs first, and unless an expectation succeeds there and
# none fails, no mutant's result would mean anything and the script stops. A
# mutant is `killed` when an expectation fails or a test errors, `SURVIVES`
# when neither happens, and `NO RESULT` when its run ends without test results,
# as when the edit leaves a file that does not parse. The exit status is 0 only
# when every mutant is killed.
args <- commandArgs(trailingOnly = TRUE)

test_worker <- function(copy, filter, out) {
  reporter <- testthat::SilentReporter$new()
  tryCatch(
    testthat::test_local(
      copy, filter = filter, reporter = reporter, stop_on_failure = FALSE,
      load_package = "source"
    ),
    error = function(cnd) stop(conditionMessage(cnd), call. = FALSE)
  )
  seen <- reporter$expectations()
  is_a <- function(class) vapply(seen, inherits, NA, class)
  saveRDS(data.frame(
    test = vapply(seen, `[[`, "", "test"),
    passed = is_a("expectation_success"),
    broken = is_a(c("expectation_failure", "expectation_error"))
  ), out)
}

script <- sub("^--file=", "", grep(
  "^--file=", commandArgs(trailingOnly = FALSE), value = TRUE
))

copy_package <- function(source) {
  copy <- tempfile("mutants-")
  dir.create(copy)
  copied <- file.copy(list.files(source, full.names = TRUE), copy,
                      recursive = TRUE)
  if (!all(copied) || !file.exists(file.path(copy, "DESCRIPTION"))) {
    stop("Could not copy a package from ", source, ".", call. = FALSE)
  }
  copy
}

run_tests <- function(pristine, filter, edit = function(copy) NULL) {
  # A run can leave files behind, such as rewritten snapshots.
  copy <- copy_package(pristine)
  on.exit(unlink(copy, recursive = TRUE), add = TRUE)
  edit(copy)
  out <- tempfile(fileext = ".rds")
  log <- tempfile(fileext = ".log")
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    shQuote(c(script, "--worker", copy, filter, out)),
    stdout = log, stderr = log,
    env = c("NOT_CRAN=true", "TESTTHAT_PARALLEL=false")
  )
  if (status == 0L && file.exists(out)) {
    return(readRDS(out))
  }
  writeLines(paste0("  ", utils::tail(readLines(log, warn = FALSE), 10L)))
  NULL
}

broken <- function(results) unique(results$test[results$broken])

read_text <- function(file) {
  readChar(file, file.size(file), useBytes = TRUE)
}
write_text <- function(text, file) {
  writeChar(text, file, eos = NULL, useBytes = TRUE)
}

edited_text <- function(name, mutant, pristine) {
  if (!setequal(names(mutant), c("file", "from", "to"))) {
    stop("Mutant `", name, "` needs `file`, `from` and `to`.", call. = FALSE)
  }
  text <- read_text(file.path(pristine, mutant[["file"]]))
  # `gregexpr()` would count two overlapping occurrences as one.
  count <- 0L
  at <- grepRaw(mutant[["from"]], text, fixed = TRUE)
  while (length(at) > 0L) {
    count <- count + 1L
    at <- grepRaw(mutant[["from"]], text, offset = at + 1L, fixed = TRUE)
  }
  if (count != 1L) {
    stop("The `from` of mutant `", name, "` occurs ", count, " times in ",
         mutant[["file"]], ".", call. = FALSE)
  }
  if (identical(mutant[["from"]], mutant[["to"]])) {
    stop("Mutant `", name, "` changes nothing.", call. = FALSE)
  }
  sub(mutant[["from"]], mutant[["to"]], text, fixed = TRUE, useBytes = TRUE)
}

run <- function(mutants_file, filter, source = ".") {
  env <- new.env(parent = globalenv())
  sys.source(mutants_file, envir = env)
  mutants <- env$mutants
  if (length(mutants) == 0L || is.null(names(mutants)) ||
        !all(nzchar(names(mutants))) || anyDuplicated(names(mutants))) {
    stop("MUTANTS leaves no `mutants` list with a name of its own per entry.",
         call. = FALSE)
  }
  pristine <- copy_package(source)
  on.exit(unlink(pristine, recursive = TRUE), add = TRUE)
  texts <- Map(edited_text, names(mutants), mutants, pristine)

  control <- run_tests(pristine, filter)
  if (is.null(control)) {
    stop("The unedited copy gave no test results.", call. = FALSE)
  }
  if (length(broken(control)) > 0L) {
    stop("The unedited copy fails: ", toString(broken(control)), ".",
         call. = FALSE)
  }
  if (sum(control$passed) == 0L) {
    stop("The unedited copy ran no expectation.", call. = FALSE)
  }
  cat("unedited: ", sum(control$passed), " expectations pass\n", sep = "")

  killed <- vapply(names(mutants), function(name) {
    results <- run_tests(pristine, filter, function(copy) {
      write_text(texts[[name]], file.path(copy, mutants[[name]][["file"]]))
    })
    failing <- broken(results)
    cat(name, ": ", if (is.null(results)) {
      "NO RESULT"
    } else if (length(failing) > 0L) {
      paste0("killed by ", paste0("\"", failing, "\"", collapse = ", "))
    } else {
      "SURVIVES"
    }, "\n", sep = "")
    length(failing) > 0L
  }, NA)
  cat(length(killed), " mutants, ", sum(killed), " killed\n", sep = "")
  all(killed)
}

if (length(args) == 4L && identical(args[[1L]], "--worker")) {
  test_worker(args[[2L]], args[[3L]], args[[4L]])
} else if (length(args) %in% 2:3) {
  if (!do.call(run, as.list(args))) quit(save = "no", status = 1L)
} else {
  stop("Usage: mutants.R MUTANTS FILTER [SOURCE]", call. = FALSE)
}
