# Exercise tools/hunt/regression-sweep.R on a stand-in marginplyr kept in a
# scratch git repository: a revision installs once per content, so one that
# changes only entries outside `package_paths` shares the install and the
# result of the one before it; a result is reused until the probe file, the
# script, the `MARGINPLYR_*` environment, the probe file's `context` or an
# installed package changes, or the entry cannot be read; a probe file edit
# that leaves its parsed code as it was, a comment or its layout, does not
# count as a change.
sweep <- normalizePath("tools/hunt/regression-sweep.R")
rscript <- file.path(R.home("bin"), "Rscript")
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)

workspace <- tempfile("regression-sweep-")
dir.create(workspace)
repo <- file.path(workspace, "repo")
cache <- file.path(workspace, "cache")
extra <- file.path(workspace, "extra")
dir.create(extra)
gitconfig <- file.path(workspace, "gitconfig")
invisible(file.create(gitconfig))
git_env <- c(paste0("GIT_CONFIG_GLOBAL=", gitconfig), "GIT_CONFIG_NOSYSTEM=1")

git <- function(...) {
  # Isolate the scratch repository from user and system git config (hooks,
  # signing, templates) so the fixture does not depend on host setup.
  out <- suppressWarnings(system2("git", c("-C", repo, ...), env = git_env,
    stdout = TRUE, stderr = TRUE))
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
run <- function(..., script = sweep) {
  output <- suppressWarnings(system2(rscript, c(shQuote(script), ...),
    stdout = TRUE,
    stderr = TRUE, env = c(paste0("R_USER_CACHE_DIR=", cache),
      paste0("R_LIBS=", extra))))
  status <- attr(output, "status")
  list(status = if (is.null(status)) 0L else status,
    output = paste(output, collapse = "\n"))
}
in_repo <- function(...) {
  previous <- setwd(repo)
  on.exit(setwd(previous), add = TRUE)
  run(...)
}
fresh <- function(result) {
  expect(result$status == 0L && !grepl("(cached)", result$output,
    fixed = TRUE), result$output)
}
cached <- function(result) {
  expect(result$status == 0L && grepl("(cached)", result$output, fixed = TRUE),
    result$output)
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

# A probe file edit that leaves its parsed code as it was, a comment or its
# layout, reuses the result.
commented <- path("commented.R")
writeLines(c("# A header comment", readLines(probes), "# edited"), commented)
cached(in_repo("run", first, commented, path("commented.rds")))
reformatted <- path("reformatted.R")
writeLines(c("probes   <-   list(", "",
  "      a = function() twice(1),   # trailing comment",
  "  b = function() stop(\"boom\"),", "  c = function() twice(3),",
  "      d = function() twice(4),", "  e = function() twice(5)", "",
  ")  "), reformatted)
cached(in_repo("run", first, reformatted, path("reformatted.rds")))
expect(identical(readRDS(path("reformatted.rds")), whole),
  "The reused result differs")

# A changed expression, literal, name or string does not: `1` and `1L` differ,
# and so do two strings whose only difference follows a `#`.
semantic <- function(name, old, new) {
  changed <- path(paste0(name, ".R"))
  lines <- readLines(probes)
  expect(any(grepl(old, lines, fixed = TRUE)), "The probe edit found no match")
  writeLines(sub(old, new, lines, fixed = TRUE), changed)
  fresh(in_repo("run", first, changed, path(paste0(name, ".rds"))))
}
semantic("changed-expression", "twice(3)", "twice(3) + 0")
semantic("changed-literal", "twice(5)", "twice(6)")
semantic("changed-integer", "twice(4)", "twice(4L)")
semantic("renamed", "a = function", "z = function")
semantic("string-one", "\"boom\"", "\"boom # one\"")
semantic("string-two", "\"boom\"", "\"boom # two\"")

# A changed script, a package installed or reinstalled since, a
# `MARGINPLYR_*` variable, or an unreadable entry runs again.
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
for (entry in list.files(results, full.names = TRUE)) writeLines("not rds", entry)
fresh(in_repo("run", first, probes, path("unreadable.rds")))

# A probe file's `context` is part of the key: a result kept under one value is
# not reused under another and is reused when the value returns, whether or not
# any server answers. The stand-in's `context` reads a variable the fixture sets,
# which is not a `MARGINPLYR_*` one, so only `context` can separate the runs.
context_probes <- path("context-probes.R")
writeLines(c("context <- c(server = Sys.getenv(\"SWEEP_FIXTURE_CONTEXT\"))",
  "probes <- list(a = function() twice(1), b = function() stop(\"boom\"))"),
  context_probes)
with_context <- function(value) {
  Sys.setenv(SWEEP_FIXTURE_CONTEXT = value)
  on.exit(Sys.unsetenv("SWEEP_FIXTURE_CONTEXT"), add = TRUE)
  in_repo("run", first, context_probes, path("context.rds"))
}
fresh(with_context("up"))
fresh(with_context("down"))
cached(with_context("up"))
cached(with_context("down"))
cached(in_repo("run", first, probes, path("no-context.rds")))
# A file that gives something other than an atomic vector as `context` is
# refused.
bad_context <- path("bad-context.R")
writeLines(c("context <- list(1)", "probes <- list(a = function() 1)"),
  bad_context)
refused(in_repo("run", first, bad_context, path("bad.rds")),
  "`context` must be an atomic vector.")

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

# A build that reaches `grouping_backend()` has each probe's kinds recorded, and
# `compare` counts the probes per kind, names the kinds none reached, and counts
# the probes that reached no kind. The stand-in holds only the two functions the
# sweep reads: `grouping_backend()`, and the `enabled` table in
# `backend_capabilities()` that names the kinds it can return.
backend_source <- c(
  "grouping_backend <- function(.data) {",
  "  list(kind = if (is.data.frame(.data)) \"local\" else \"duckdb\")",
  "}",
  "backend_capabilities <- function(kind) {",
  "  enabled <- list(local = \"a\", dtplyr = \"b\", duckdb = \"c\",",
  "                  sql = character())",
  "  enabled[[kind]]",
  "}"
)
with_backend <- commit_file("R/backend.R", backend_source)
kind_probes <- path("kind-probes.R")
writeLines(c("probes <- list(",
  "  a = function() marginplyr:::grouping_backend(data.frame())$kind,",
  "  b = function() marginplyr:::grouping_backend(data.frame())$kind,",
  "  c = function() marginplyr:::grouping_backend(1)$kind,",
  "  d = function() twice(1),",
  "  e = function() stop(\"boom\")", ")"), kind_probes)
succeeds(in_repo("run", with_backend, kind_probes, path("kinds-a.rds")))
succeeds(in_repo("run", with_backend, kind_probes, path("kinds-b.rds")))
recorded <- in_repo("compare", path("kinds-a.rds"), path("kinds-b.rds"))
expect(recorded$status == 0L &&
  grepl("local: 2 probes", recorded$output, fixed = TRUE) &&
  grepl("duckdb: 1 probe", recorded$output, fixed = TRUE) &&
  grepl("reached by none: dtplyr, sql", recorded$output, fixed = TRUE) &&
  grepl("reached no kind: 2 probes", recorded$output, fixed = TRUE) &&
  grepl("5 probes, 0 misses, 0 repairs", recorded$output, fixed = TRUE),
  recorded$output)

# An output from a build without `grouping_backend()` says the kinds were not
# recorded; so does one side of a pair.
succeeds(in_repo("run", first, kind_probes, path("kinds-none.rds")))
unrecorded <- in_repo("compare", path("kinds-none.rds"),
  path("kinds-none.rds"))
expect(unrecorded$status == 0L &&
  grepl("backend kinds: not recorded", unrecorded$output, fixed = TRUE) &&
  grepl("5 probes, 0 misses, 0 repairs", unrecorded$output, fixed = TRUE),
  unrecorded$output)
half <- in_repo("compare", path("kinds-none.rds"), path("kinds-a.rds"))
expect(half$status == 0L &&
  grepl("backend kinds: not recorded", half$output, fixed = TRUE) &&
  grepl("repair", half$output, fixed = TRUE), half$output)
expect(grepl("backend kinds: not recorded", compared$output, fixed = TRUE),
  compared$output)
cat("Regression sweep command fixtures passed.\n")
