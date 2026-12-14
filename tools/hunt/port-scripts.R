#!/usr/bin/env Rscript
# Moves a hunt's candidate scripts into `investigation/` and checks the
# directory they land in. Step 9 of `design/agents/bug-hunt.md` says when to
# run each command; run both from the repository root.
#
#   Rscript tools/hunt/port-scripts.R port SRC DST SHA "SHOWS" [PACKAGE,...]
#   Rscript tools/hunt/port-scripts.R check DIRECTORY
#
# `port` writes DESTINATION.R from SOURCE.R: the header every script of
# `investigation/2026-12-04-seventh-workflow/` has, the guard for the listed
# packages, and SOURCE.R's one `# hunt-load` line replaced by a load of the
# checkout. SOURCE.R is the file `tools/hunt/brief-finder.md` asks a finder
# to write.
#
# `check` runs every `*.R` of DIRECTORY in a fresh `Rscript` with no
# PostgreSQL connection set, so it establishes what a reader without the
# cluster gets. It is for the hunt being recorded: the directories of earlier
# hunts are not held to it, and no workflow runs it on `investigation/`.
args <- commandArgs(trailingOnly = TRUE)

fail <- function(...) {
  cat(..., "\n", sep = "", file = stderr())
  quit(status = 1L)
}

# The line a script marks as the one that loads marginplyr.
load_marker <- "# hunt-load"
load_call <- 'suppressMessages(pkgload::load_all(".", quiet = TRUE))'

# The lines `port` writes before SOURCE.R's own, from the arguments of `port`.
port_header <- function(sha, shows, packages) {
  header <- c(
    paste("# Investigated SHA:", sha),
    paste(
      "# Run from the repository root: Rscript <this file>.",
      "Prints observed behaviour."
    ),
    paste("#", strwrap(shows, width = 76))
  )
  if (length(packages)) {
    quoted <- paste0('"', packages, '"', collapse = ", ")
    guard_template <- paste0(
      "if (!all(nzchar(vapply(c(%s), function(p) ",
      'system.file(package = p), "")))) { cat("%s not installed; ',
      'nothing run.\\n"); quit(status = 0L) }'
    )
    header <- c(
      header,
      sprintf(guard_template, quoted, paste(packages, collapse = ", "))
    )
  }
  c(header, 'Sys.setenv(LANGUAGE = "en")')
}

port <- function(source, destination, sha, shows, packages = character()) {
  lines <- readLines(source, warn = FALSE)
  loads <- grep(paste0(load_marker, "\\s*$"), lines)
  if (length(loads) != 1L) {
    fail(
      source, " has ", length(loads), " lines ending in `", load_marker,
      "`; it needs exactly one."
    )
  }
  indent <- sub("^(\\s*).*$", "\\1", lines[loads])
  lines[loads] <- paste0(indent, load_call)
  writeLines(c(port_header(sha, shows, packages), lines), destination)
}

# What `check` refuses on one line: a path or marker only the session that
# wrote the script has, and a comment that names the hunt's own bookkeeping.
check_line <- function(line) {
  found <- character()
  if (grepl("/Users/|/home/|/tmp/|/private/", line)) {
    found <- c(found, "holds a path of the session that wrote it")
  }
  if (grepl(load_marker, line, fixed = TRUE)) {
    found <- c(found, paste0("holds `", load_marker, "`"))
  }
  if (grepl("^\\s*#", line) &&
        grepl("\\bCandidate [0-9]+\\b|\\blane [A-Za-z0-9]+\\b", line,
              perl = TRUE)) {
    found <- c(found, "names a candidate or a lane in a comment")
  }
  found
}

check <- function(directory) {
  if (!dir.exists(directory)) fail(directory, " is not a directory.")
  scripts <- sort(list.files(directory, pattern = "\\.R$", full.names = TRUE))
  if (!length(scripts)) fail(directory, " holds no `*.R` script.")
  Sys.unsetenv(c("PGHOST", "PGPORT", "PGUSER", "PGDATABASE"))
  rscript <- file.path(R.home("bin"), "Rscript")
  problems <- character()
  for (script in scripts) {
    lines <- readLines(script, warn = FALSE)
    for (i in seq_along(lines)) {
      for (what in check_line(lines[[i]])) {
        problems <- c(problems, sprintf("%s:%d: %s", script, i, what))
      }
    }
    if (any(grepl("RPostgres", lines, fixed = TRUE)) &&
          !any(grepl('Sys.getenv("PGHOST")', lines, fixed = TRUE))) {
      problems <- c(
        problems,
        sprintf(
          '%s:%d: holds `RPostgres` and not `Sys.getenv("PGHOST")`',
          script, grep("RPostgres", lines, fixed = TRUE)[[1L]]
        )
      )
    }
    output <- suppressWarnings(
      system2(rscript, shQuote(script), stdout = TRUE, stderr = TRUE)
    )
    status <- attr(output, "status")
    if (!is.null(status) && status != 0L) {
      problems <- c(
        problems,
        sprintf(
          "%s: exits %d\n%s", script, status,
          paste("  ", utils::tail(output, 5L), collapse = "\n")
        )
      )
    }
  }
  if (length(problems)) {
    fail(paste(problems, collapse = "\n"))
  }
  cat(length(scripts), "scripts passed.\n")
}

command <- if (length(args)) args[[1L]] else ""
rest <- args[-1L]
if (identical(command, "port") && length(rest) %in% 4:5) {
  packages <- if (length(rest) == 5L) {
    strsplit(rest[[5L]], ",")[[1L]]
  } else {
    character()
  }
  port(rest[[1L]], rest[[2L]], rest[[3L]], rest[[4L]], trimws(packages))
} else if (identical(command, "check") && length(rest) == 1L) {
  check(rest[[1L]])
} else {
  fail(
    "Usage: Rscript tools/hunt/port-scripts.R port SOURCE.R DESTINATION.R ",
    'SHA "WHAT IT SHOWS" [PACKAGE,...]\n',
    "       Rscript tools/hunt/port-scripts.R check DIRECTORY"
  )
}
