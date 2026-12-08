# Exercise tools/hunt/regression-sweep.R on a stand-in marginplyr kept in a
# scratch git repository: a revision installs once and its result is reused
# until the probe file or an installed package changes, shards merge into the
# unsharded result, and `merge`, `run` and `compare` refuse what is not one
# sweep.
sweep <- normalizePath("tools/hunt/regression-sweep.R")
rscript <- file.path(R.home("bin"), "Rscript")
expect <- function(ok, detail) if (!isTRUE(ok)) stop(detail, call. = FALSE)

workspace <- tempfile("regression-sweep-")
dir.create(workspace)
on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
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

# Runs the sweep from the scratch repository with the fixture's cache and an
# extra library on the path.
run <- function(...) {
  output <- suppressWarnings(system2(rscript, c(sweep, ...), stdout = TRUE,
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
succeeds(in_repo("run", first, probes, path("whole.rds")))
again <- in_repo("run", first, probes, path("again.rds"))
expect(again$status == 0L && grepl("(cached)", again$output, fixed = TRUE),
  again$output)
whole <- readRDS(path("whole.rds"))
expect(identical(whole, readRDS(path("again.rds"))), "The cached run differs")
expect(identical(whole$a, 2) && inherits(whole$b, "sweep_error"),
  "The run did not record values and errors")

# Two shards merge into the unsharded run.
succeeds(in_repo("run", first, probes, path("s1.rds"), "--shard=1/2"))
succeeds(in_repo("run", first, probes, path("s2.rds"), "--shard=2/2"))
succeeds(in_repo("merge", path("merged.rds"), path("s2.rds"), path("s1.rds")))
expect(identical(readRDS(path("merged.rds")), whole),
  "Merged shards differ from the unsharded run")

# A changed probe file, or a package installed since, runs again.
edited <- path("edited.R")
writeLines(c(readLines(probes), "# edited"), edited)
fresh <- in_repo("run", first, edited, path("edited.rds"))
expect(fresh$status == 0L && !grepl("(cached)", fresh$output, fixed = TRUE),
  fresh$output)
toy <- path("toy")
dir.create(toy)
writeLines(c("Package: sweeptoy", "Version: 0.0.1", "Title: Toy",
  "Description: Toy.", "License: MIT",
  "Author: A", "Maintainer: A <a@b.c>"),
  file.path(toy, "DESCRIPTION"))
writeLines("", file.path(toy, "NAMESPACE"))
expect(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "-l", extra,
  toy), stdout = FALSE, stderr = FALSE) == 0L, "Installing the toy failed")
fresh <- in_repo("run", first, probes, path("after-install.rds"))
expect(fresh$status == 0L && !grepl("(cached)", fresh$output, fixed = TRUE),
  fresh$output)

# A library BUILD gives the revision's values.
library <- path("lib")
dir.create(library)
expect(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "-l",
  library, repo), stdout = FALSE, stderr = FALSE) == 0L,
  "Installing the library failed")
succeeds(in_repo("run", library, probes, path("library.rds")))
expect(identical(unclass(readRDS(path("library.rds")))[names(whole)],
  unclass(whole)[names(whole)]), "The library run differs")

# Shards of two revisions, or of two probe files, are not one sweep.
second <- commit_package(3L)
succeeds(in_repo("run", second, probes, path("other-s2.rds"), "--shard=2/2"))
refused(in_repo("merge", path("bad.rds"), path("s1.rds"),
  path("other-s2.rds")), "shards of one build's run of one probe file")
succeeds(in_repo("run", first, edited, path("edited-s2.rds"), "--shard=2/2"))
refused(in_repo("merge", path("bad.rds"), path("s1.rds"),
  path("edited-s2.rds")), "shards of one build's run of one probe file")
refused(in_repo("merge", path("bad.rds"), path("s1.rds")),
  "shards of one build's run of one probe file")

# compare reads whole sweeps and counts each changed value as a miss.
refused(in_repo("compare", path("s1.rds"), path("whole.rds")),
  "`merge` the shards first")
succeeds(in_repo("run", second, probes, path("second.rds")))
compared <- in_repo("compare", path("whole.rds"), path("second.rds"))
expect(compared$status == 0L && grepl("5 probes, 4 misses, 0 repairs",
  compared$output, fixed = TRUE), compared$output)

# A repeated name, and a shard out of range, are refused; the second before
# the revision is installed.
duplicated_names <- path("duplicated.R")
writeLines("probes <- list(a = function() 1, a = function() 2)",
  duplicated_names)
refused(in_repo("run", first, duplicated_names, path("bad.rds")),
  "Every probe needs a name of its own.")
third <- commit_package(4L)
refused(in_repo("run", third, probes, path("bad.rds"), "--shard=3/2"),
  "needs 1 <= I <= N")
installed <- file.path(cache, "R", "marginplyr", "regression-sweep", "lib")
expect(!dir.exists(file.path(installed, third)),
  "A refused shard installed its revision")
cat("Regression sweep command fixtures passed.\n")
