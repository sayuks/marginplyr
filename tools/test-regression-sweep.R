# Exercise tools/hunt/regression-sweep.R on a stand-in marginplyr kept in a
# scratch git repository: a revision installs once per content, so one that
# changes only entries outside `package_paths` shares the install and the
# result of the one before it; a result is reused until the probe file, the
# script, the `MARGINPLYR_*` or `PG*` environment or an installed package
# changes, or the entry cannot be read.
sweep <- normalizePath("tools/hunt/regression-sweep.R")
rscript <- file.path(R.home("bin"), "Rscript")
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)

workspace <- tempfile("regression-sweep-")
dir.create(workspace)
repo <- file.path(workspace, "repo")
cache <- file.path(workspace, "cache")
extra <- file.path(workspace, "extra")
dir.create(extra)

git <- function(...) {
  out <- suppressWarnings(system2("git", c("-C", repo, ...), stdout = TRUE,
    stderr = TRUE))
  expect(is.null(attr(out, "status")), paste(out, collapse = "\n"))
  out
}

# Commits a stand-in marginplyr whose `twice()` multiplies by `factor`.
commit_package <- function(factor) {
  dir.create(file.path(repo, "R"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c("Package: marginplyr", "Version: 0.0.1",
    "Title: Stand-in", "Description: Stand-in for the sweep fixture.",
    "License: MIT", "Author: A", "Maintainer: A <a@b.c>",
    "Encoding: UTF-8"), file.path(repo, "DESCRIPTION"))
  writeLines("export(twice)", file.path(repo, "NAMESPACE"))
  writeLines(sprintf("twice <- function(x) %d * x", factor),
    file.path(repo, "R", "twice.R"))
  git("add", "-A")
  git("-c", "user.name=fixture", "-c", "user.email=fixture@example.invalid",
    "commit", "-q", "-m", paste0("factor-", factor))
  git("rev-parse", "HEAD")
}

# Runs the sweep, or the copy `script`, from the scratch repository with the
# fixture's cache and an extra library on the path.
run <- function(..., script = sweep, env = character()) {
  output <- suppressWarnings(system2(rscript, c(shQuote(script), ...),
    stdout = TRUE,
    stderr = TRUE, env = c(paste0("R_USER_CACHE_DIR=", cache),
      paste0("R_LIBS=", extra), env)))
  status <- attr(output, "status")
  list(status = if (is.null(status)) 0L else status,
    output = paste(output, collapse = "\n"))
}
in_repo <- function(..., script = sweep, env = character()) {
  previous <- setwd(repo)
  on.exit(setwd(previous), add = TRUE)
  run(..., script = script, env = env)
}
fresh <- function(result) {
  expect(result$status == 0L && !grepl("(cached)", result$output,
    fixed = TRUE), result$output)
}
installing <- "* installing *source* package"
r_cmd_install <- function(library, source) {
  expect(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "-l",
    library, source), stdout = FALSE, stderr = FALSE) == 0L,
    paste("Installing", source, "failed"))
}
path <- function(name) file.path(workspace, name)
succeeds <- function(result) expect(result$status == 0L, result$output)
refused <- function(result, message) {
  expect(result$status != 0L && grepl(message, result$output, fixed = TRUE),
    result$output)
}

dir.create(repo)
invisible(git("init", "-q"))
first <- commit_package(2L)
probes <- path("probes.R")
writeLines(c("probes <- list(",
  "  a = function() twice(1), b = function() stop(\"boom\"),",
  "  c = function() twice(3), d = function() twice(4),",
  "  e = function() twice(5)", ")"), probes)

# A revision installs and runs, then a repeat comes from the cache.
installed_run <- in_repo("run", first, probes, path("whole.rds"))
succeeds(installed_run)
expect(grepl(installing, installed_run$output, fixed = TRUE),
  installed_run$output)
again <- in_repo("run", first, probes, path("again.rds"))
expect(again$status == 0L && grepl("(cached)", again$output, fixed = TRUE),
  again$output)
whole <- readRDS(path("whole.rds"))
expect(identical(whole, readRDS(path("again.rds"))), "The cached run differs")
expect(identical(whole$a, 2) && inherits(whole$b, "sweep_error"),
  "The run did not record values and errors")

installed <- file.path(cache, "R", "marginplyr", "regression-sweep", "lib")
results <- file.path(cache, "R", "marginplyr", "regression-sweep", "results")
cache_counts <- function() {
  c(lib = length(list.files(installed)), results = length(list.files(results)))
}
# Commits `path` in the scratch repository holding `text`.
commit_file <- function(path, text) {
  dir.create(dirname(file.path(repo, path)), recursive = TRUE,
    showWarnings = FALSE)
  writeLines(text, file.path(repo, path))
  git("add", "-A")
  git("-c", "user.name=fixture", "-c", "user.email=fixture@example.invalid",
    "commit", "-q", "-m", path)
  git("rev-parse", "HEAD")
}

# A revision that changes only an entry outside `package_paths` shares the
# install and the kept result.
before <- cache_counts()
outside <- commit_file("NEWS.md", "outside")
shared <- in_repo("run", outside, probes, path("outside.rds"))
expect(shared$status == 0L && grepl("(cached)", shared$output, fixed = TRUE) &&
  !grepl(installing, shared$output, fixed = TRUE), shared$output)
expect(identical(readRDS(path("outside.rds")), whole),
  "The shared result differs")
expect(identical(cache_counts(), before),
  "A revision outside the content added an entry")

# One that changes an entry in `package_paths` installs and runs again.
inside <- commit_file("inst/note.txt", "inside")
own <- in_repo("run", inside, probes, path("inside.rds"))
fresh(own)
expect(grepl(installing, own$output, fixed = TRUE), own$output)
expect(identical(cache_counts(), before + 1L),
  "A revision inside the content did not keep entries of its own")
expect(!any(file.exists(file.path(list.files(installed, full.names = TRUE),
  "marginplyr", "NEWS.md"))),
  "An install read an entry outside `package_paths`")

# A changed probe file or script, a package installed or reinstalled since,
# a `MARGINPLYR_*` variable, or an unreadable entry runs again.
edited <- path("edited.R")
writeLines(c(readLines(probes), "# edited"), edited)
fresh(in_repo("run", first, edited, path("edited.rds")))
spaced <- path("with space/regression-sweep.R")
dir.create(dirname(spaced))
expect(file.copy(sweep, spaced), "Copying the script failed")
succeeds(in_repo("run", first, probes, path("spaced.rds"), script = spaced))
cat("# edited\n", file = spaced, append = TRUE)
fresh(in_repo("run", first, probes, path("spaced.rds"), script = spaced))
toy <- path("toy")
dir.create(toy)
writeLines(c("Package: sweeptoy", "Version: 0.0.1", "Title: Toy",
  "Description: Toy.", "License: MIT",
  "Author: A", "Maintainer: A <a@b.c>"),
  file.path(toy, "DESCRIPTION"))
writeLines("", file.path(toy, "NAMESPACE"))
r_cmd_install(extra, toy)
fresh(in_repo("run", first, probes, path("after-install.rds")))
# The build stamp has one-second resolution.
Sys.sleep(1.1)
r_cmd_install(extra, toy)
fresh(in_repo("run", first, probes, path("after-reinstall.rds")))
Sys.setenv(MARGINPLYR_SWEEP_FIXTURE = "1")
fresh(in_repo("run", first, probes, path("with-env.rds")))
Sys.unsetenv("MARGINPLYR_SWEEP_FIXTURE")
# A probe reaches PostgreSQL through libpq's `PG*` variables, so one of them
# belongs in the key too: a result kept without a server is not the result
# with one (#2040).
fresh(in_repo("run", first, probes, path("with-pghost.rds"),
  env = c("PGHOST=127.0.0.1")))
fresh(in_repo("run", first, probes, path("without-pghost.rds"),
  env = c("PGHOST=")))
fresh(in_repo("run", first, probes, path("with-pgpassword.rds"),
  env = c("PGHOST=127.0.0.1", "PGPASSWORD=fixture-secret")))
for (entry in list.files(results, full.names = TRUE)) writeLines("not rds", entry)
fresh(in_repo("run", first, probes, path("unreadable.rds")))

# A library BUILD gives the revision's values.
library <- path("lib")
dir.create(library)
r_cmd_install(library, repo)
succeeds(in_repo("run", library, probes, path("library.rds")))
expect(identical(readRDS(path("library.rds")), whole),
  "The library run differs")

second <- commit_package(3L)

# compare counts each changed value as a miss.
succeeds(in_repo("run", second, probes, path("second.rds")))
compared <- in_repo("compare", path("whole.rds"), path("second.rds"))
expect(compared$status == 0L && grepl("5 probes, 4 misses, 0 repairs",
  compared$output, fixed = TRUE), compared$output)

# A repeated name is refused, and so is an argument after OUT, before the
# revision is installed.
duplicated_names <- path("duplicated.R")
writeLines("probes <- list(a = function() 1, a = function() 2)",
  duplicated_names)
refused(in_repo("run", first, duplicated_names, path("bad.rds")),
  "Every probe needs a name of its own.")
third <- commit_package(4L)
installs <- cache_counts()[["lib"]]
refused(in_repo("run", third, probes, path("bad.rds"), "extra"),
  "`run` takes BUILD, PROBES and OUT, and nothing else.")
expect(cache_counts()[["lib"]] == installs, "A refused run installed its revision")
cat("Regression sweep command fixtures passed.\n")
