# Exercise tools/hunt/port-scripts.R on scratch files: `port` writes the
# header, the load of the checkout and the guard, and refuses a source without
# exactly one `# hunt-load` line; `check` passes a clean directory and names
# the file each of its conditions fails.
port_scripts <- normalizePath("tools/hunt/port-scripts.R")
rscript <- file.path(R.home("bin"), "Rscript")
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)

workspace <- tempfile("port-scripts-")
dir.create(workspace)
path <- function(...) file.path(workspace, ...)

run <- function(...) {
  output <- suppressWarnings(
    system2(
      rscript, c(shQuote(port_scripts), ...), stdout = TRUE, stderr = TRUE
    )
  )
  status <- attr(output, "status")
  list(
    status = if (is.null(status)) 0L else status,
    output = paste(output, collapse = "\n")
  )
}
succeeds <- function(result) expect(result$status == 0L, result$output)
refused <- function(result, message) {
  expect(
    result$status != 0L && grepl(message, result$output, fixed = TRUE),
    result$output
  )
}

# `port` on a source with one `# hunt-load` line.
load_line <- paste0(
  '.libPaths(c("scratch/lib", .libPaths())); ',
  "library(marginplyr) # hunt-load"
)
source_file <- path("source.R")
writeLines(c("cat('before\\n')", load_line, "cat('after\\n')"), source_file)
shows <- paste(
  "A call returns a value the native control does not return,",
  "and the comment that says so runs past the width of one line."
)
destination <- path("ported.R")
succeeds(run(
  "port", source_file, destination, "0123abc", shQuote(shows), "arrow,dbplyr"
))
ported <- readLines(destination)
wrapped <- paste("#", strwrap(shows, width = 76))
expect(length(wrapped) > 1L, "The fixture's description does not wrap")
expected <- c(
  "# Investigated SHA: 0123abc",
  paste(
    "# Run from the repository root: Rscript <this file>.",
    "Prints observed behaviour."
  ),
  wrapped,
  paste0(
    'if (!all(nzchar(vapply(c("arrow", "dbplyr"), function(p) ',
    'system.file(package = p), "")))) { cat("arrow, dbplyr not installed; ',
    'nothing run.\\n"); quit(status = 0L) }'
  ),
  'Sys.setenv(LANGUAGE = "en")',
  "cat('before\\n')",
  'suppressMessages(pkgload::load_all(".", quiet = TRUE))',
  "cat('after\\n')"
)
expect(identical(ported, expected), paste(ported, collapse = "\n"))

# Without packages the guard is left out.
succeeds(run("port", source_file, destination, "0123abc", shQuote("Shows.")))
unguarded <- readLines(destination)
expect(
  !any(grepl("system.file", unguarded, fixed = TRUE)) &&
    identical(unguarded[3:4], c("# Shows.", 'Sys.setenv(LANGUAGE = "en")')),
  paste(unguarded, collapse = "\n")
)

# Zero and two `# hunt-load` lines are refused, and nothing is written.
unlink(destination)
none <- path("none.R")
writeLines("cat('no load line\\n')", none)
refused(
  run("port", none, destination, "0123abc", shQuote("Shows.")),
  "has 0 lines ending in `# hunt-load`"
)
twice <- path("twice.R")
writeLines(c(load_line, load_line), twice)
refused(
  run("port", twice, destination, "0123abc", shQuote("Shows.")),
  "has 2 lines ending in `# hunt-load`"
)
expect(!file.exists(destination), "A refused port wrote its destination")

# `check` passes a clean directory, which includes a ported script and one
# whose PostgreSQL arm skips where PGHOST is empty, run from this directory.
clean <- path("clean")
dir.create(clean)
writeLines(c("# Describes the call.", "cat('ok\\n')"), file.path(clean, "a.R"))
writeLines(
  c(
    'if (nzchar(Sys.getenv("PGHOST"))) stop("PostgreSQL arm ran")',
    "# RPostgres reads PGHOST",
    'x <- "RPostgres"'
  ),
  file.path(clean, "b.R")
)
succeeds(run("check", clean))
Sys.setenv(PGHOST = "fixture-host")
succeeds(run("check", clean))
Sys.unsetenv("PGHOST")

# Each condition fails with the file named; a clean file is not.
fails <- function(name, lines, message) {
  directory <- path(paste0("fails-", name))
  dir.create(directory)
  writeLines(lines, file.path(directory, "bad.R"))
  writeLines("cat('ok\\n')", file.path(directory, "good.R"))
  result <- run("check", directory)
  refused(result, file.path(directory, "bad.R"))
  expect(grepl(message, result$output, fixed = TRUE), result$output)
  expect(!grepl("good.R", result$output, fixed = TRUE), result$output)
}
fails("exit", "quit(status = 3L)", "exits 3")
for (location in c("/Users/x", "/home/x", "/tmp/x", "/private/x")) {
  fails(
    gsub("/", "", location),
    c("cat('ok\\n')", sprintf('path <- "%s/file"', location)),
    "bad.R:2:"
  )
}
fails(
  "load", c("cat('ok\\n')", "invisible(1) # hunt-load"),
  "holds `# hunt-load`"
)
fails(
  "candidate", c("cat('ok\\n')", "# Candidate 12 shows it"),
  "bad.R:2: names a candidate or a lane"
)
fails(
  "lane", c("cat('ok\\n')", "  # from lane b2"),
  "bad.R:2: names a candidate or a lane"
)
fails(
  "postgres", c("cat('ok\\n')", "# RPostgres arm", "x <- 'RPostgres'"),
  'bad.R:2: holds `RPostgres` and not `Sys.getenv("PGHOST")`'
)

# The two names are matched case-sensitively and only in comments.
lenient <- path("lenient")
dir.create(lenient)
writeLines(
  c("# candidate 1 and a Lane x", 'label <- "Candidate 1 lane x"',
    "cat('ok\\n')"),
  file.path(lenient, "a.R")
)
succeeds(run("check", lenient))

# An empty directory, and a command that is not one, are refused.
empty <- path("empty")
dir.create(empty)
refused(run("check", empty), "holds no `*.R` script")
refused(run("check", path("missing")), "is not a directory")
refused(run("unknown"), "Usage:")
cat("Port-scripts command fixtures passed.\n")
