#!/usr/bin/env Rscript
# Do the tests fail when a behaviour is broken? Runs the test files matching
# FILTER, as `testthat::test_local()` reads it, on a copy of SOURCE, then once
# per mutant with that mutant's edit applied to the copy.
#
#   Rscript tools/hunt/mutants.R MUTANTS FILTER [SOURCE]
#
# SOURCE is a package directory, by default the working directory, and is
# copied as it is on disk without its dotfiles. MUTANTS is an R file that
# leaves `mutants`, a named list of edits, each
# `c(file = "R/x.R", from = "<text>", to = "<text>")`, whose `from` occurs
# exactly once in that file.
#
# The unedited copy runs first, and unless it runs a test and passes, no
# mutant's result would mean anything and the script stops. A mutant is
# `killed` when an expectation fails or a test errors, `SURVIVES` when neither
# happens, and `NO RESULT` when its run ends without test results, as when the
# edit leaves a file that does not parse. The exit status is 0 only when every
# mutant is killed.
args <- commandArgs(trailingOnly = TRUE)

test_worker <- function(copy, filter, out) {
  results <- tryCatch(
    testthat::test_local(
      copy, filter = filter, reporter = "silent", stop_on_failure = FALSE,
      load_package = "source"
    ),
    error = function(cnd) stop(conditionMessage(cnd), call. = FALSE)
  )
  results <- as.data.frame(results)
  saveRDS(results[c("test", "nb", "failed", "error")], out)
}

script <- sub("^--file=", "", grep(
  "^--file=", commandArgs(trailingOnly = FALSE), value = TRUE
))

# The test results of `copy` as it stands, or `NULL` where its run left none,
# after printing the end of what that run printed.
run_tests <- function(copy, filter) {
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

broken <- function(results) results$test[results$failed > 0L | results$error]

read_text <- function(file) {
  readChar(file, file.size(file), useBytes = TRUE)
}
write_text <- function(text, file) {
  writeChar(text, file, eos = NULL, useBytes = TRUE)
}

# The text of `mutant`'s file with its edit applied.
edited_text <- function(name, mutant, copy) {
  if (!setequal(names(mutant), c("file", "from", "to"))) {
    stop("Mutant `", name, "` needs `file`, `from` and `to`.", call. = FALSE)
  }
  text <- read_text(file.path(copy, mutant[["file"]]))
  at <- gregexpr(mutant[["from"]], text, fixed = TRUE, useBytes = TRUE)[[1L]]
  count <- sum(at > 0L)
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
  copy <- tempfile("mutants-")
  dir.create(copy)
  on.exit(unlink(copy, recursive = TRUE), add = TRUE)
  copied <- file.copy(list.files(source, full.names = TRUE), copy,
                      recursive = TRUE)
  if (!all(copied) || !file.exists(file.path(copy, "DESCRIPTION"))) {
    stop("Could not copy a package from ", source, ".", call. = FALSE)
  }
  texts <- Map(edited_text, names(mutants), mutants, copy)

  control <- run_tests(copy, filter)
  if (is.null(control)) {
    stop("The unedited copy gave no test results.", call. = FALSE)
  }
  if (length(broken(control)) > 0L) {
    stop("The unedited copy fails: ", toString(broken(control)), ".",
         call. = FALSE)
  }
  if (sum(control$nb) == 0L) {
    stop("The unedited copy ran no expectation.", call. = FALSE)
  }
  cat("unedited: ", sum(control$nb), " expectations pass\n", sep = "")

  killed <- vapply(names(mutants), function(name) {
    file <- file.path(copy, mutants[[name]][["file"]])
    original <- read_text(file)
    on.exit(write_text(original, file))
    write_text(texts[[name]], file)
    results <- run_tests(copy, filter)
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
