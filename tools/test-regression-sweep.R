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
  out <- suppressWarnings(
    system2("git", c("-C", repo, ...), env = git_env,
            stdout = TRUE, stderr = TRUE)
  )
  expect(is.null(attr(out, "status")), paste(out, collapse = "\n"))
  out
}

# Commits a stand-in marginplyr whose `twice()` multiplies by `factor`.
commit_package <- function(factor) {
  dir.create(file.path(repo, "R"), recursive = TRUE, showWarnings = FALSE)
  writeLines(
    c("Package: marginplyr", "Version: 0.0.1",
      "Title: Stand-in", "Description: Stand-in for the sweep fixture.",
      "License: MIT", "Author: A", "Maintainer: A <a@b.c>",
      "Encoding: UTF-8"),
    file.path(repo, "DESCRIPTION")
  )
  writeLines("export(twice)", file.path(repo, "NAMESPACE"))
  writeLines(
    sprintf("twice <- function(x) %d * x", factor),
    file.path(repo, "R", "twice.R")
  )
  git("add", "-A")
  git(
    "-c", "user.name=fixture", "-c", "user.email=fixture@example.invalid",
    "commit", "-q", "-m", paste0("factor-", factor)
  )
  git("rev-parse", "HEAD")
}

# Runs the sweep, or the copy `script`, from the scratch repository with the
# fixture's cache and an extra library on the path.
run <- function(..., script = sweep) {
  output <- suppressWarnings(
    system2(
      rscript, c(shQuote(script), ...),
      stdout = TRUE, stderr = TRUE,
      env = c(paste0("R_USER_CACHE_DIR=", cache), paste0("R_LIBS=", extra))
    )
  )
  status <- attr(output, "status")
  list(
    status = if (is.null(status)) 0L else status,
    output = paste(output, collapse = "\n")
  )
}
in_repo <- function(...) {
  previous <- setwd(repo)
  on.exit(setwd(previous), add = TRUE)
  run(...)
}
fresh <- function(result) {
  expect(
    result$status == 0L && !grepl("(cached)", result$output, fixed = TRUE),
    result$output
  )
}
cached <- function(result) {
  expect(
    result$status == 0L && grepl("(cached)", result$output, fixed = TRUE),
    result$output
  )
}
installing <- "* installing *source* package"
r_cmd_install <- function(library, source) {
  status <- system2(
    file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", "-l", library, source),
    stdout = FALSE, stderr = FALSE
  )
  expect(status == 0L, paste("Installing", source, "failed"))
}
path <- function(name) file.path(workspace, name)
succeeds <- function(result) expect(result$status == 0L, result$output)
refused <- function(result, message) {
  expect(
    result$status != 0L && grepl(message, result$output, fixed = TRUE),
    result$output
  )
}

dir.create(repo)
invisible(git("init", "-q"))
first <- commit_package(2L)
probes <- path("probes.R")
probes_file <- probes
writeLines(
  c("probes <- list(",
    "  a = function() twice(1), b = function() stop(\"boom\"),",
    "  c = function() twice(3), d = function() twice(4),",
    "  e = function() twice(5)", ")"),
  probes
)

# A revision installs and runs, then a repeat comes from the cache.
installed_run <- in_repo("run", first, probes, path("whole.rds"))
succeeds(installed_run)
expect(
  grepl(installing, installed_run$output, fixed = TRUE),
  installed_run$output
)
again <- in_repo("run", first, probes, path("again.rds"))
expect(
  again$status == 0L && grepl("(cached)", again$output, fixed = TRUE),
  again$output
)
whole <- readRDS(path("whole.rds"))
expect(identical(whole, readRDS(path("again.rds"))), "The cached run differs")
expect(
  identical(whole$a, 2) && inherits(whole$b, "sweep_error"),
  "The run did not record values and errors"
)

installed <- file.path(cache, "R", "marginplyr", "regression-sweep", "lib")
results <- file.path(cache, "R", "marginplyr", "regression-sweep", "results")
cache_counts <- function() {
  c(lib = length(list.files(installed)), results = length(list.files(results)))
}
# Commits `path` in the scratch repository holding `text`.
commit_file <- function(path, text) {
  dir.create(
    dirname(file.path(repo, path)), recursive = TRUE, showWarnings = FALSE
  )
  writeLines(text, file.path(repo, path))
  git("add", "-A")
  git(
    "-c", "user.name=fixture", "-c", "user.email=fixture@example.invalid",
    "commit", "-q", "-m", path
  )
  git("rev-parse", "HEAD")
}

# A revision that changes only an entry outside `package_paths` shares the
# install and the kept result.
before <- cache_counts()
outside <- commit_file("NEWS.md", "outside")
shared <- in_repo("run", outside, probes, path("outside.rds"))
expect(
  shared$status == 0L &&
    grepl("(cached)", shared$output, fixed = TRUE) &&
    !grepl(installing, shared$output, fixed = TRUE),
  shared$output
)
expect(
  identical(readRDS(path("outside.rds")), whole),
  "The shared result differs"
)
expect(
  identical(cache_counts(), before),
  "A revision outside the content added an entry"
)

# One that changes an entry in `package_paths` installs and runs again.
inside <- commit_file("inst/note.txt", "inside")
own <- in_repo("run", inside, probes, path("inside.rds"))
fresh(own)
expect(grepl(installing, own$output, fixed = TRUE), own$output)
expect(
  identical(cache_counts(), before + 1L),
  "A revision inside the content did not keep entries of its own"
)
expect(
  !any(file.exists(file.path(
    list.files(installed, full.names = TRUE), "marginplyr", "NEWS.md"
  ))),
  "An install read an entry outside `package_paths`"
)

# A probe file edit that leaves its parsed code as it was, a comment or its
# layout, reuses the result.
commented <- path("commented.R")
writeLines(c("# A header comment", readLines(probes), "# edited"), commented)
cached(in_repo("run", first, commented, path("commented.rds")))
reformatted <- path("reformatted.R")
writeLines(
  c("probes   <-   list(", "",
    "      a = function() twice(1),   # trailing comment",
    "  b = function() stop(\"boom\"),", "  c = function() twice(3),",
    "      d = function() twice(4),", "  e = function() twice(5)", "",
    ")  "),
  reformatted
)
cached(in_repo("run", first, reformatted, path("reformatted.rds")))
expect(
  identical(readRDS(path("reformatted.rds")), whole),
  "The reused result differs"
)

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
writeLines(
  c("Package: sweeptoy", "Version: 0.0.1", "Title: Toy",
    "Description: Toy.", "License: MIT",
    "Author: A", "Maintainer: A <a@b.c>"),
  file.path(toy, "DESCRIPTION")
)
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
for (entry in list.files(results, full.names = TRUE)) {
  writeLines("not rds", entry)
}
fresh(in_repo("run", first, probes, path("unreadable.rds")))

# A probe file's `context` is part of the key: a result kept under one value is
# not reused under another and is reused when the value returns, whether or not
# any server answers. The stand-in's `context` reads a variable the fixture
# sets, which is not a `MARGINPLYR_*` one, so only `context` separates runs.
context_probes <- path("context-probes.R")
writeLines(
  c("context <- c(server = Sys.getenv(\"SWEEP_FIXTURE_CONTEXT\"))",
    "probes <- list(a = function() twice(1), b = function() stop(\"boom\"))"),
  context_probes
)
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
writeLines(
  c("context <- list(1)", "probes <- list(a = function() 1)"),
  bad_context
)
refused(
  in_repo("run", first, bad_context, path("bad.rds")),
  "`context` must be an atomic vector."
)

# A library BUILD gives the revision's values.
library <- path("lib")
dir.create(library)
r_cmd_install(library, repo)
succeeds(in_repo("run", library, probes, path("library.rds")))
expect(
  identical(readRDS(path("library.rds")), whole),
  "The library run differs"
)

second <- commit_package(3L)

# compare counts each changed value as a miss.
succeeds(in_repo("run", second, probes, path("second.rds")))
compared <- in_repo("compare", path("whole.rds"), path("second.rds"))
expect(
  compared$status == 0L &&
    grepl("5 probes, 4 misses, 0 repairs", compared$output, fixed = TRUE),
  compared$output
)

# library prints the path alone on standard output, installing or not.
library_of <- function(build) {
  previous <- setwd(repo)
  on.exit(setwd(previous), add = TRUE)
  system2(rscript, c(shQuote(sweep), "library", build), stdout = TRUE,
          stderr = FALSE, env = paste0("R_USER_CACHE_DIR=", path("libraries")))
}
installed <- library_of(second)
expect(
  length(installed) == 1L && dir.exists(file.path(installed, "marginplyr")),
  installed
)
expect(identical(library_of(library), library), "library moved a library")

# compare lists the probes both builds fail with other error classes, grouped by
# the change, counts them as neither misses nor repairs, and leaves out an error
# whose message alone changed. `a` and `b` differ by a temporary name, `c` keeps
# its first class, and `d` has a message of two elements. `f` is a repair, and
# `g` and `h` are the two kinds of miss.
failure <- function(message, ...) {
  structure(
    list(class = c("simpleError", ..., "error"), message = message),
    class = "sweep_error"
  )
}
saveRDS(
  list(a = failure("no t_679c11da46ff"), b = failure("no t_679c22eb57"),
       c = failure("old", "p"), d = failure(c("x", "y")),
       e = failure("one"), f = failure("bad"), g = 1, h = 1, i = 1),
  path("failures-base.rds")
)
saveRDS(
  list(a = failure("new", "p"), b = failure("new", "p"),
       c = failure("old", "q"), d = failure("new", "p"),
       e = failure("two"), f = 1, g = failure("worse"), h = 2, i = 1),
  path("failures-head.rds")
)
reclassed <- in_repo(
  "compare", path("failures-base.rds"), path("failures-head.rds")
)
padded <- function(name) formatC(name, width = -70)
expect(
  reclassed$status == 0L &&
    startsWith(reclassed$output, paste(
      paste(padded("f"), "| repair: base failed with bad"),
      paste(padded("g"), "| head fails: worse | MISS"),
      paste(padded("h"), "| values differ | MISS"),
      paste("error class differs in 2 probes, such as a:",
            "simpleError/error: no t_* -> simpleError/p/error: new"),
      paste("error class differs in 1 probe, such as c:",
            "simpleError/p/error: old -> simpleError/q/error: old"),
      paste("error class differs in 1 probe, such as d:",
            "simpleError/error: x y -> simpleError/p/error: new"),
      "9 probes, 2 misses, 1 repairs", sep = "\n"
    )),
  reclassed$output
)

# A repeated name is refused, and so is an argument after OUT, before the
# revision is installed.
duplicated_names <- path("duplicated.R")
writeLines(
  "probes <- list(a = function() 1, a = function() 2)",
  duplicated_names
)
refused(
  in_repo("run", first, duplicated_names, path("bad.rds")),
  "Every probe needs a name of its own."
)
third <- commit_package(4L)
installs <- cache_counts()[["lib"]]
refused(
  in_repo("run", third, probes, path("bad.rds"), "extra"),
  "`run` takes BUILD, PROBES and OUT, and nothing else."
)
expect(
  cache_counts()[["lib"]] == installs,
  "A refused run installed its revision"
)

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
writeLines(
  c("probes <- list(",
    "  a = function() marginplyr:::grouping_backend(data.frame())$kind,",
    "  b = function() marginplyr:::grouping_backend(data.frame())$kind,",
    "  c = function() marginplyr:::grouping_backend(1)$kind,",
    "  d = function() twice(1),",
    "  e = function() stop(\"boom\")", ")"),
  kind_probes
)
succeeds(in_repo("run", with_backend, kind_probes, path("kinds-a.rds")))
succeeds(in_repo("run", with_backend, kind_probes, path("kinds-b.rds")))
recorded <- in_repo("compare", path("kinds-a.rds"), path("kinds-b.rds"))
expect(
  recorded$status == 0L &&
    grepl("local: 2 probes", recorded$output, fixed = TRUE) &&
    grepl("duckdb: 1 probe", recorded$output, fixed = TRUE) &&
    grepl("reached by none: dtplyr, sql", recorded$output, fixed = TRUE) &&
    grepl("reached no kind: 2 probes", recorded$output, fixed = TRUE) &&
    grepl("5 probes, 0 misses, 0 repairs", recorded$output, fixed = TRUE),
  recorded$output
)

# An output from a build without `grouping_backend()` says the kinds were not
# recorded; so does one side of a pair.
succeeds(in_repo("run", first, kind_probes, path("kinds-none.rds")))
unrecorded <- in_repo(
  "compare", path("kinds-none.rds"), path("kinds-none.rds")
)
expect(
  unrecorded$status == 0L &&
    grepl("backend kinds: not recorded", unrecorded$output, fixed = TRUE) &&
    grepl("5 probes, 0 misses, 0 repairs", unrecorded$output, fixed = TRUE),
  unrecorded$output
)
half <- in_repo("compare", path("kinds-none.rds"), path("kinds-a.rds"))
expect(
  half$status == 0L &&
    grepl("backend kinds: not recorded", half$output, fixed = TRUE) &&
    grepl("repair", half$output, fixed = TRUE),
  half$output
)
expect(
  grepl("backend kinds: not recorded", compared$output, fixed = TRUE),
  compared$output
)

# `run` executes the probes in worker processes when the worker count says so,
# and a worker count changes nothing the result holds. Each run below takes a
# library BUILD, so the cache cannot answer for one. The stand-in at `HEAD`
# holds `grouping_backend()`, so the `backend_kinds` attribute is compared too.
parallel_library <- path("lib-parallel")
dir.create(parallel_library)
r_cmd_install(parallel_library, repo)
with_workers <- function(value, ...) {
  if (is.na(value)) {
    Sys.unsetenv("MARGINPLYR_SWEEP_WORKERS")
  } else {
    Sys.setenv(MARGINPLYR_SWEEP_WORKERS = value)
  }
  on.exit(Sys.unsetenv("MARGINPLYR_SWEEP_WORKERS"), add = TRUE)
  in_repo(...)
}
ran_in_workers <- function(result) grepl("workers", result$output, fixed = TRUE)
serial_kinds <- with_workers(
  "1", "run", parallel_library, kind_probes, path("serial-kinds.rds")
)
succeeds(serial_kinds)
expect(!ran_in_workers(serial_kinds), serial_kinds$output)
parallel_kinds <- with_workers(
  "2", "run", parallel_library, kind_probes, path("parallel-kinds.rds")
)
succeeds(parallel_kinds)
expect(
  grepl("(2 workers)", parallel_kinds$output, fixed = TRUE),
  parallel_kinds$output
)
serial_result <- readRDS(path("serial-kinds.rds"))
expect(
  !is.null(attr(serial_result, "backend_kinds")) &&
    inherits(serial_result$e, "sweep_error"),
  "The serial run did not record kinds and errors"
)
expect(
  identical(serial_result, readRDS(path("parallel-kinds.rds"))),
  "The parallel run differs from the serial one"
)

# More workers than probes are capped at the probe count, and a single probe
# runs in the parent.
many <- with_workers(
  "64", "run", parallel_library, kind_probes, path("many-kinds.rds")
)
expect(
  many$status == 0L && grepl("(5 workers)", many$output, fixed = TRUE),
  many$output
)
expect(
  identical(serial_result, readRDS(path("many-kinds.rds"))),
  "The capped parallel run differs from the serial one"
)
one_probe <- path("one-probe.R")
writeLines("probes <- list(a = function() twice(1))", one_probe)
single <- with_workers(
  "4", "run", parallel_library, one_probe, path("single.rds")
)
expect(single$status == 0L && !ran_in_workers(single), single$output)

# The setting is a positive integer, refused before anything runs.
for (invalid in c("0", "-1", "two", "1.5", "")) {
  refused(
    with_workers(
      invalid, "run", parallel_library, probes, path("invalid-workers.rds")
    ),
    "`MARGINPLYR_SWEEP_WORKERS` must be a positive integer."
  )
}

# A probe file that leaves `parallel <- FALSE` runs in one process whatever the
# setting says; any other `parallel` is refused.
serial_only <- path("serial-only.R")
writeLines(c("parallel <- FALSE", readLines(kind_probes)), serial_only)
forced <- with_workers(
  "2", "run", parallel_library, serial_only, path("serial-only.rds")
)
expect(forced$status == 0L && !ran_in_workers(forced), forced$output)
expect(
  identical(serial_result, readRDS(path("serial-only.rds"))),
  "The serial-only run differs"
)
bad_parallel <- path("bad-parallel.R")
writeLines(c("parallel <- \"no\"", readLines(kind_probes)), bad_parallel)
refused(
  with_workers(
    "2", "run", parallel_library, bad_parallel, path("bad-parallel.rds")
  ),
  "`parallel` must be TRUE or FALSE."
)

# Without the setting, a probe file under 100 probes runs in the parent; from
# 100, in one worker per core. The probe file, sourced before the count is
# planned, fixes what `parallel::detectCores()` answers, `cores` giving the
# physical count then the logical one, NA standing for a sandbox that denies
# `sysctl`; `getconf`, which the count falls back to, is a stand-in placed
# first on PATH.
sized <- function(n, cores = NULL) {
  file <- path(paste0("sized-", n, "-", paste(cores, collapse = "-"), ".R"))
  counted <- if (!is.null(cores)) {
    c("ns <- asNamespace(\"parallel\")",
      "unlockBinding(\"detectCores\", ns)",
      sprintf(
        paste0("assign(\"detectCores\", function(all.tests = FALSE, ",
               "logical = TRUE) if (logical) %s else %s, envir = ns)"),
        deparse(cores[[2L]]), deparse(cores[[1L]])
      ),
      "lockBinding(\"detectCores\", ns)")
  }
  writeLines(
    c(counted,
      sprintf("probes <- lapply(seq_len(%d), function(i) {", n),
      "  force(i); function() twice(i)", "})",
      "names(probes) <- paste0(\"p\", seq_along(probes))"),
    file
  )
  file
}
stand_in_getconf <- function(name, body) {
  dir <- path(name)
  dir.create(dir)
  writeLines(c("#!/usr/bin/env Rscript", body), file.path(dir, "getconf"))
  Sys.chmod(file.path(dir, "getconf"), "0755")
  dir
}
with_path_first <- function(dir, ...) {
  previous <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(dir, previous, sep = .Platform$path.sep))
  on.exit(Sys.setenv(PATH = previous), add = TRUE)
  with_workers(NA_character_, ...)
}
small <- with_workers(
  NA_character_, "run", parallel_library, sized(99L), path("sized-99.rds")
)
expect(small$status == 0L && !ran_in_workers(small), small$output)
physical <- with_workers(
  NA_character_, "run", parallel_library, sized(100L, c(3L, 6L)),
  path("sized-physical.rds")
)
expect(
  physical$status == 0L &&
    grepl("100 probes, 0 errors (3 workers)", physical$output, fixed = TRUE),
  physical$output
)
logical_only <- with_workers(
  NA_character_, "run", parallel_library, sized(100L, c(NA, 2L)),
  path("sized-logical.rds")
)
expect(
  logical_only$status == 0L &&
    grepl("(2 workers)", logical_only$output, fixed = TRUE),
  logical_only$output
)
four_cpus <- stand_in_getconf("getconf-four", "cat(\"4\\n\")")
uncounted <- with_path_first(
  four_cpus, "run", parallel_library, sized(100L, c(NA, NA)),
  path("sized-getconf.rds")
)
expect(
  uncounted$status == 0L &&
    grepl("(4 workers)", uncounted$output, fixed = TRUE),
  uncounted$output
)
expect(
  identical(readRDS(path("sized-getconf.rds")),
            readRDS(path("sized-physical.rds"))),
  "The run on the online CPU count differs"
)
# Where nothing counts the cores, the run stops and names the setting rather
# than running every probe in the parent.
failing_getconf <- stand_in_getconf("getconf-failing", "quit(status = 1L)")
refused(
  with_path_first(
    failing_getconf, "run", parallel_library, sized(100L, c(NA, NA)),
    path("sized-none.rds")
  ),
  "Set `MARGINPLYR_SWEEP_WORKERS`"
)
expect(
  !file.exists(path("sized-none.rds")),
  "A run that could not count the cores wrote a result"
)

# A probe returning a lazy value is refused whichever way it ran, naming every
# such probe in the probe file's order.
lazy_probes <- path("lazy-probes.R")
writeLines(
  c("probes <- list(",
    "  a = function() 1,",
    "  b = function() structure(list(), class = \"tbl_lazy\"),",
    "  c = function() 3,",
    "  d = function() structure(list(), class = \"dtplyr_step\"),",
    "  e = function() 5", ")"),
  lazy_probes
)
for (workers in c("1", "2", "3")) {
  refused(
    with_workers(workers, "run", parallel_library, lazy_probes,
                 path("lazy.rds")),
    "These probes return a lazy value; collect it in the probe: b, d"
  )
}

# Workers that read a different `context` from the parent are refused, since
# the result would depend on something the key does not hold.
diverging <- path("diverging-context.R")
writeLines(
  c("context <- c(pid = Sys.getpid())",
    "probes <- list(a = function() 1, b = function() 2)"),
  diverging
)
succeeds(
  with_workers(
    "1", "run", parallel_library, diverging, path("diverging-serial.rds")
  )
)
refused(
  with_workers("2", "run", parallel_library, diverging, path("diverging.rds")),
  "differs between worker processes"
)

# The setting is not part of the cache key: a result kept under one value is
# reused under any other, while another `MARGINPLYR_*` variable still
# separates entries.
cached(with_workers("1", "run", second, probes, path("workers-one.rds")))
cached(with_workers("2", "run", second, probes, path("workers-two.rds")))
cached(
  with_workers(
    NA_character_, "run", second, probes, path("workers-unset.rds")
  )
)
expect(
  identical(readRDS(path("workers-one.rds")),
            readRDS(path("workers-two.rds"))),
  "A worker count changed the kept result"
)
Sys.setenv(MARGINPLYR_SWEEP_FIXTURE = "1")
fresh(with_workers("2", "run", second, probes, path("workers-env.rds")))
Sys.unsetenv("MARGINPLYR_SWEEP_FIXTURE")

# `probe_groups` shares one `setup()` across its `outputs`, inherits the kinds
# `setup()` reached (plus any an output reaches itself), isolates per-output
# errors, propagates a `setup()` failure to every output in the group, frees
# `state` once the group finishes, and shards each group as one unit under
# parallel workers.
group_probes <- path("group-probes.R")
writeLines(c(
  "probes <- list(",
  "  standalone = function() twice(10)",
  ")",
  "setup_calls <- 0L",
  "group_one_freed <- FALSE",
  "probe_groups <- list(",
  "  list(",
  "    setup = function() {",
  "      setup_calls <<- setup_calls + 1L",
  "      kind <- marginplyr:::grouping_backend(data.frame())$kind",
  "      token <- new.env(parent = emptyenv())",
  "      reg.finalizer(token, function(e) group_one_freed <<- TRUE)",
  "      list(base = twice(2), kind = kind, lazy = structure(list(),",
  "           class = \"tbl_lazy\"), token = token)",
  "    },",
  "    outputs = list(",
  "      g1_ok = function(state) state$base + 1L,",
  "      g1_extra_kind = function(state) {",
  "        c(state$kind, marginplyr:::grouping_backend(1)$kind)",
  "      },",
  "      g1_err = function(state) stop(\"output boom\"),",
  "      g1_calls = function(state) setup_calls",
  "    )",
  "  ),",
  "  list(",
  "    setup = function() {",
  "      gc()",
  "      marginplyr:::grouping_backend(data.frame())",
  "      stop(\"setup boom\")",
  "    },",
  "    outputs = list(",
  "      g2_a = function(state) 1L,",
  "      g2_b = function(state) 2L",
  "    )",
  "  ),",
  "  list(",
  "    setup = function() {",
  "      gc()",
  "      list(freed = group_one_freed)",
  "    },",
  "    outputs = list(",
  "      g3_freed = function(state) state$freed,",
  "      g3_null = function(state) NULL",
  "    )",
  "  )",
  ")"
), group_probes)
group_serial <- with_workers(
  "1", "run", parallel_library, group_probes, path("group-serial.rds")
)
succeeds(group_serial)
expect(!ran_in_workers(group_serial), group_serial$output)
gs <- readRDS(path("group-serial.rds"))
expected_group_names <- c(
  "standalone", "g1_ok", "g1_extra_kind", "g1_err",
  "g1_calls", "g2_a", "g2_b", "g3_freed", "g3_null"
)
expect(
  identical(names(gs), expected_group_names),
  "Group probe names or order differ"
)
expect(identical(gs$standalone, 40), "Standalone probe value differs")
expect(identical(gs$g1_ok, 9), "Group output did not see setup state")
expect(
  identical(gs$g1_extra_kind, c("local", "duckdb")),
  "Group output did not combine setup and output kinds"
)
expect(
  inherits(gs$g1_err, "sweep_error") &&
    identical(gs$g1_err$message, "output boom"),
  "Group output error was not isolated"
)
expect(identical(gs$g1_calls, 1L), "Group setup ran more than once")
expect(
  inherits(gs$g2_a, "sweep_error") &&
    identical(gs$g2_a$message, "setup boom") &&
    identical(gs$g2_a, gs$g2_b),
  "Setup failure did not propagate to all group outputs"
)
expect(isTRUE(gs$g3_freed), "Group state was not freed after group finished")
expect(
  is.null(gs$g3_null) && "g3_null" %in% names(gs),
  "NULL group output was dropped"
)
gs_reached <- attr(gs, "backend_kinds")$reached
expect(
  identical(gs_reached$standalone, character()),
  "Standalone reached kinds differ"
)
expect(
  identical(gs_reached$g1_ok, "local"),
  "Group output did not inherit setup kind"
)
expect(
  identical(gs_reached$g1_extra_kind, c("duckdb", "local")),
  "Group output did not merge setup and output kinds"
)
expect(
  identical(gs_reached$g1_err, "local"),
  "Failing group output did not inherit setup kind"
)
expect(
  identical(gs_reached$g2_a, "local") && identical(gs_reached$g2_b, "local"),
  "Setup failure did not record kinds reached before failure"
)
expect(
  identical(gs_reached$g3_freed, character()),
  "Group without backend call recorded unexpected kinds"
)

# Parallel sharding of `probe_groups`: each group is an indivisible unit,
# outcomes and `backend_kinds` match serial (when setup does not depend on
# cross-group state), and worker count caps at the number of units.
group_parallel_probes <- path("group-parallel-probes.R")
writeLines(c(
  "probe_groups <- list(",
  "  list(",
  "    setup = function() {",
  "      marginplyr:::grouping_backend(data.frame())",
  "      list(v = twice(2))",
  "    },",
  "    outputs = list(",
  "      a1 = function(s) s$v + 1L,",
  "      a2 = function(s) stop(\"a2 boom\"),",
  "      a3 = function(s) marginplyr:::grouping_backend(1)$kind",
  "    )",
  "  ),",
  "  list(",
  "    setup = function() {",
  "      marginplyr:::grouping_backend(1)",
  "      stop(\"b setup boom\")",
  "    },",
  "    outputs = list(",
  "      b1 = function(s) 1L,",
  "      b2 = function(s) 2L",
  "    )",
  "  )",
  ")"
), group_parallel_probes)
gp1 <- with_workers(
  "1", "run", parallel_library, group_parallel_probes, path("gp-1.rds")
)
succeeds(gp1)
gp2 <- with_workers(
  "2", "run", parallel_library, group_parallel_probes, path("gp-2.rds")
)
expect(
  gp2$status == 0L && grepl("(2 workers)", gp2$output, fixed = TRUE),
  gp2$output
)
expect(
  identical(readRDS(path("gp-1.rds")), readRDS(path("gp-2.rds"))),
  "Parallel probe_groups result differs from serial"
)
gp_cap <- with_workers(
  "64", "run", parallel_library, group_parallel_probes, path("gp-cap.rds")
)
expect(
  gp_cap$status == 0L && grepl("(2 workers)", gp_cap$output, fixed = TRUE),
  gp_cap$output
)
one_group <- path("one-group.R")
writeLines(c(
  "probe_groups <- list(list(",
  "  setup = function() 1L,",
  "  outputs = list(x = function(s) s, y = function(s) s + 1L)",
  "))"
), one_group)
og <- with_workers(
  "4", "run", parallel_library, one_group, path("one-group.rds")
)
expect(og$status == 0L && !ran_in_workers(og), og$output)

# Duplicate or empty names across `probes` and `probe_groups` are refused, and
# a group output returning a lazy value is refused in serial and parallel runs.
dup_cross <- path("dup-cross.R")
writeLines(c(
  "probes <- list(a = function() 1L)",
  "probe_groups <- list(list(",
  "  setup = function() 1L,",
  "  outputs = list(a = function(s) s)",
  "))"
), dup_cross)
refused(
  in_repo("run", parallel_library, dup_cross, path("bad.rds")),
  "Every probe needs a name of its own."
)
dup_groups <- path("dup-groups.R")
writeLines(c(
  "probe_groups <- list(",
  "  list(setup = function() 1L, outputs = list(a = function(s) s)),",
  "  list(setup = function() 2L, outputs = list(a = function(s) s))",
  ")"
), dup_groups)
refused(
  in_repo("run", parallel_library, dup_groups, path("bad.rds")),
  "Every probe needs a name of its own."
)
empty_group_name <- path("empty-group-name.R")
writeLines(c(
  "probe_groups <- list(list(",
  "  setup = function() 1L,",
  "  outputs = list(function(s) s)",
  "))"
), empty_group_name)
refused(
  in_repo("run", parallel_library, empty_group_name, path("bad.rds")),
  "Every probe needs a name of its own."
)
lazy_group <- path("lazy-group.R")
writeLines(c(
  "probe_groups <- list(",
  "  list(setup = function() structure(list(), class = \"tbl_lazy\"),",
  "       outputs = list(ok = function(s) 1L, bad = function(s) s)),",
  "  list(setup = function() structure(list(), class = \"dtplyr_step\"),",
  "       outputs = list(bad2 = function(s) s))",
  ")"
), lazy_group)
for (workers in c("1", "2")) {
  refused(
    with_workers(
      workers, "run", parallel_library, lazy_group, path("lazy-group.rds")
    ),
    "These probes return a lazy value; collect it in the probe: bad, bad2"
  )
}

# Where R can fork, workers start without a PSOCK cluster, so a run that
# cannot open a local socket still shares its probes. The probe file makes
# `parallel::makePSOCKcluster()` fail and record that it was called.
cluster_args <- path("cluster-args.rds")
psock_failure <- c(
  "ns <- asNamespace(\"parallel\")",
  "unlockBinding(\"makePSOCKcluster\", ns)",
  "assign(\"makePSOCKcluster\", function(names, ...) {",
  sprintf(
    "  saveRDS(list(names = names, dots = list(...)), %s)",
    deparse(cluster_args)
  ),
  "  stop(\"simulated socket bind failure\")",
  "}, envir = ns)",
  "lockBinding(\"makePSOCKcluster\", ns)"
)
socketless_probes <- path("socketless.R")
writeLines(c(psock_failure, readLines(kind_probes)), socketless_probes)
socketless <- with_workers(
  "2", "run", parallel_library, socketless_probes, path("socketless.rds")
)
expect(
  socketless$status == 0L &&
    grepl("(2 workers)", socketless$output, fixed = TRUE),
  socketless$output
)
expect(
  !file.exists(cluster_args),
  "makePSOCKcluster() was called where R can fork"
)
expect(
  identical(serial_result, readRDS(path("socketless.rds"))),
  "The forked run differs from the serial one"
)

# A worker that fails stops the run with its own diagnostic. The probe file
# stops when sourced by any process after the parent, which leaves a marker.
worker_marker <- path("worker-marker")
failing_worker <- path("failing-worker.R")
writeLines(c(
  sprintf("if (file.exists(%s)) stop(\"worker boom\")", deparse(worker_marker)),
  sprintf("invisible(file.create(%s))", deparse(worker_marker)),
  "probes <- list(a = function() 1, b = function() 2)"
), failing_worker)
worker_failure <- with_workers(
  "2", "run", parallel_library, failing_worker, path("failing-worker.rds")
)
refused(worker_failure, "worker boom")
expect(
  grepl("Sweep worker", worker_failure$output, fixed = TRUE) &&
    !file.exists(path("failing-worker.rds")),
  worker_failure$output
)

unlink(worker_marker)
writeLines(sub("stop(\"worker boom\")", "quit(save = \"no\")",
               readLines(failing_worker), fixed = TRUE), failing_worker)
refused(
  with_workers("2", "run", parallel_library, failing_worker,
               path("failing-worker.rds")),
  "Sweep worker for failing-worker.R failed with exit status 0"
)

# Workers that name their probes differently stop the run. Each probe waits
# until a second worker has read the file, and then long enough for that worker
# to claim the other probe.
naming_marks <- path("naming-marks")
dir.create(naming_marks)
renamed_probes <- path("renamed.R")
writeLines(c(
  sprintf("marks <- %s", deparse(naming_marks)),
  "invisible(file.create(file.path(marks, Sys.getpid())))",
  "wait <- function() {",
  "  until <- Sys.time() + 20",
  "  while (length(list.files(marks)) < 3L && Sys.time() < until) {",
  "    Sys.sleep(0.05)",
  "  }",
  "  Sys.sleep(2)",
  "}",
  "probes <- rlang::set_names(list(wait, wait), paste0(1:2, Sys.getpid()))"
), renamed_probes)
refused(
  with_workers("2", "run", parallel_library, renamed_probes,
               path("renamed.rds")),
  "The workers did not run every probe once."
)

# The PSOCK route, which is the one where R cannot fork, passes an explicit
# short `setup_timeout` to cluster startup and points to
# `MARGINPLYR_SWEEP_WORKERS=1` when `parallel::makePSOCKcluster()` fails. The
# option `marginplyr.sweep_fork = FALSE` reaches it here.
failing_cluster_probes <- path("failing-cluster.R")
writeLines(c(
  "options(marginplyr.sweep_fork = FALSE)",
  psock_failure,
  "probes <- list(a = function() twice(1), b = function() twice(2))"
), failing_cluster_probes)
cluster_fail <- with_workers(
  "2", "run", parallel_library, failing_cluster_probes, path("cluster-fail.rds")
)
refused(cluster_fail, "MARGINPLYR_SWEEP_WORKERS=1")
expect(
  grepl("simulated socket bind failure", cluster_fail$output, fixed = TRUE),
  cluster_fail$output
)
expect(
  file.exists(cluster_args),
  "makePSOCKcluster() was not called on a parallel run"
)
captured <- readRDS(cluster_args)
expect(
  identical(captured$names, 2L),
  "makePSOCKcluster() did not receive the planned worker count"
)
timeout <- captured$dots$setup_timeout
expect(
  is.numeric(timeout) && length(timeout) == 1L && is.finite(timeout) &&
    timeout > 0 && timeout <= 30,
  "makePSOCKcluster() did not receive an explicit short setup_timeout"
)
unlink(cluster_args)
# A sandbox can deny the local socket the route needs, which the run reports.
cluster_probes <- path("cluster.R")
writeLines(c("options(marginplyr.sweep_fork = FALSE)", readLines(kind_probes)),
           cluster_probes)
clustered <- with_workers(
  "2", "run", parallel_library, cluster_probes, path("cluster.rds")
)
if (clustered$status == 0L) {
  expect(identical(serial_result, readRDS(path("cluster.rds"))),
         "The PSOCK run differs from the serial one")
} else {
  refused(clustered, "Failed to start 2 sweep worker processes")
  cat("The PSOCK route was refused a local socket.\n")
}
serial_fallback <- with_workers(
  "1", "run", parallel_library, failing_cluster_probes,
  path("cluster-serial.rds")
)
succeeds(serial_fallback)
expect(
  !file.exists(cluster_args),
  "makePSOCKcluster() was called under MARGINPLYR_SWEEP_WORKERS=1"
)

# A directory's probe files share one set of workers, whose results are those
# of the files run one by one, and `compare` reads two such directories. A file
# that fails leaves the others their results, and one that leaves `parallel <-
# FALSE` has all its probes run by one process.
sweep_directory <- path("sweep directory")
dir.create(sweep_directory)
in_directory <- function(name) file.path(sweep_directory, name)
expect(all(file.copy(
  c(kind_probes, group_parallel_probes),
  in_directory(c("kind-probes.R", "group-probes.R"))
)), "Copying the probe files failed")
writeLines(c(
  "parallel <- FALSE",
  "probes <- lapply(1:20, function(i) function() {",
  "  Sys.sleep(0.1)",
  "  Sys.getpid()",
  "})",
  "names(probes) <- paste0(\"p\", 1:20)"
), in_directory("one-process-probes.R"))
writeLines(readLines(in_directory("one-process-probes.R"))[-1L],
           in_directory("shared-probes.R"))
writeLines("stop(\"not a probe file\")", in_directory("helper.R"))
whole_directory <- with_workers(
  "4", "run", parallel_library, shQuote(sweep_directory), path("directory-a")
)
succeeds(whole_directory)
expect(
  identical(list.files(path("directory-a")),
            c("group-probes.rds", "kind-probes.rds", "one-process-probes.rds",
              "shared-probes.rds")),
  "The directory run did not write one result per probe file"
)
expect(
  identical(readRDS(path("directory-a/kind-probes.rds")), serial_result) &&
    identical(readRDS(path("directory-a/group-probes.rds")),
              readRDS(path("gp-1.rds"))),
  "The directory run differs from the runs of its files"
)
expect(
  length(unique(readRDS(path("directory-a/one-process-probes.rds")))) == 1L,
  "`parallel <- FALSE` did not keep a file to one process"
)
expect(
  length(unique(readRDS(path("directory-a/shared-probes.rds")))) > 1L,
  "No two workers shared a file of a directory"
)
one_worker <- path("one-worker")
dir.create(one_worker)
expect(file.copy(in_directory("shared-probes.R"), one_worker),
       "Copying the probe file failed")
succeeds(with_workers("1", "run", parallel_library, one_worker, one_worker))
expect(
  length(unique(readRDS(file.path(one_worker, "shared-probes.rds")))) == 1L,
  "`MARGINPLYR_SWEEP_WORKERS=1` ran a directory in more than one worker"
)
unlink(in_directory(c("one-process-probes.R", "shared-probes.R")))
succeeds(with_workers(
  "1", "run", first, shQuote(sweep_directory), path("directory-b")
))
again <- with_workers(
  "2", "run", first, shQuote(sweep_directory), path("directory-c")
)
expect(
  again$status == 0L &&
    grepl("kind-probes.R: 5 probes, 4 errors (cached)", again$output,
          fixed = TRUE) &&
    grepl("group-probes.R: 5 probes, 5 errors (cached)", again$output,
          fixed = TRUE),
  again$output
)
unlink(path(c("directory-a/one-process-probes.rds",
              "directory-a/shared-probes.rds")))
directories <- in_repo("compare", path("directory-b"), path("directory-a"))
expect(
  directories$status == 0L &&
    grepl("== 2 files\n10 probes, 1 misses, 5 repairs", directories$output,
          fixed = TRUE),
  directories$output
)
unlink(path("directory-a/group-probes.rds"))
refused(
  in_repo("compare", path("directory-b"), path("directory-a")),
  "BASE and HEAD hold different files."
)
empty_directory <- path("empty")
dir.create(empty_directory)
refused(in_repo("compare", empty_directory, empty_directory),
        "There is no result file in ")
refused(
  in_repo("run", parallel_library, empty_directory, path("directory-none")),
  "There is no `*-probes.R` file in "
)
writeLines("stop(\"broken file\")", in_directory("broken-probes.R"))
broken <- with_workers(
  "2", "run", parallel_library, shQuote(sweep_directory), path("directory-d")
)
refused(broken, "broken file")
expect(
  grepl("broken-probes.R: failed", broken$output, fixed = TRUE) &&
    identical(readRDS(path("directory-d/kind-probes.rds")), serial_result) &&
    !file.exists(path("directory-d/broken-probes.rds")),
  broken$output
)

# A probe file whose process ends before it leaves its probes fails alone.
writeLines("quit(save = \"no\")", in_directory("broken-probes.R"))
quitting <- with_workers(
  "2", "run", parallel_library, shQuote(sweep_directory), path("directory-e")
)
refused(quitting, "Sweep worker for broken-probes.R failed")
expect(
  identical(readRDS(path("directory-e/kind-probes.rds")), serial_result),
  quitting$output
)
unlink(in_directory("broken-probes.R"))

# A result is not cached for what the probe file holds once its workers end.
# The first file's probe edits it, the second is edited by each process that
# sources it after the parent, the third by every process that sources it, and
# the fourth by the other file of its directory, once its own probes run and
# before that file's worker joins it.
edit_directory <- path("edited")
dir.create(edit_directory)
edited_probes <- file.path(edit_directory, "edited-probes.R")
for (probes in c(edited_probes, edit_directory)) {
  writeLines(c(
    "probes <- list(a = function() {",
    sprintf("  writeLines(\"probes <- list(a = function() 'new')\", %s)",
            deparse(edited_probes)),
    sprintf("  \"%s\"", basename(probes)),
    "})"
  ), edited_probes)
  out <- path(paste0("edited-out-", basename(probes)))
  for (value in c(basename(probes), "new")) {
    succeeds(with_workers("1", "run", first, probes, out))
    result <- if (dir.exists(out)) file.path(out, "edited-probes.rds") else out
    expect(identical(readRDS(result)$a, value),
           "A result was cached for a probe file it was not run from")
  }
}
sourced_marker <- path("sourced-marker")
growing_probes <- path("growing.R")
writeLines(c(
  sprintf("if (file.exists(%s)) {", deparse(sourced_marker)),
  sprintf("  cat(\"grown <- TRUE\\n\", file = %s, append = TRUE)",
          deparse(growing_probes)),
  "}",
  sprintf("invisible(file.create(%s))", deparse(sourced_marker)),
  "probes <- list(a = function() 1, b = function() 2)"
), growing_probes)
refused(
  with_workers("2", "run", parallel_library, growing_probes,
               path("growing.rds")),
  "changed during the run"
)
self_edit <- path("self-edit.R")
writeLines(c(
  "probes <- list(a = function() \"old\")",
  sprintf("cat(\"probes$a <- function() 'new'\\n\", file = %s, append = TRUE)",
          deparse(self_edit))
), self_edit)
refused(
  with_workers("1", "run", first, self_edit, path("self-edit.rds")),
  "changed during the run"
)
joined_directory <- path("joined")
dir.create(joined_directory)
joined_probes <- file.path(joined_directory, "a-probes.R")
joined_mark <- path("joined-mark")
writeLines(c(
  "probes <- lapply(1:40, function(i) function() {",
  sprintf("  file.create(%s)", deparse(joined_mark)),
  "  Sys.sleep(0.1)",
  "})",
  "names(probes) <- paste0(\"p\", 1:40)"
), joined_probes)
writeLines(c(
  "probes <- list(edit = function() {",
  "  until <- Sys.time() + 20",
  sprintf("  while (!file.exists(%s) && Sys.time() < until) Sys.sleep(0.05)",
          deparse(joined_mark)),
  sprintf("  cat(\"edited <- TRUE\\n\", file = %s, append = TRUE)",
          deparse(joined_probes)),
  "})"
), file.path(joined_directory, "b-probes.R"))
refused(
  with_workers("2", "run", parallel_library, joined_directory,
               path("joined-out")),
  "changed during the run"
)

# The columns and subqueries dbplyr names are numbered from the start of each
# unit, whichever worker runs it.
counted_probes <- path("counted.R")
writeLines(c(
  "count <- function() {",
  "  options(dbplyr_column_name = getOption(\"dbplyr_column_name\", 0) + 1,",
  "          dbplyr_subquery_name =",
  "            getOption(\"dbplyr_subquery_name\", 0) + 1,",
  "          digits = getOption(\"digits\") + 1L)",
  "  c(getOption(\"dbplyr_column_name\"),",
  "    getOption(\"dbplyr_subquery_name\"), getOption(\"digits\"))",
  "}",
  "probes <- list(a = count, b = count, c = count)"
), counted_probes)
succeeds(with_workers(
  "1", "run", parallel_library, counted_probes, path("counted.rds")
))
counted <- readRDS(path("counted.rds"))
expect(
  identical(unname(unclass(counted)[1:3]), rep(list(c(1, 1, 8)), 3L)),
  "A unit started from the options another one left"
)

# A result is kept under the environment its run started with, whatever its
# probes set.
setting_probes <- path("setting.R")
writeLines(c(
  "probes <- list(",
  "  a = function() Sys.getenv(\"MARGINPLYR_SWEEP_FIXTURE\"),",
  "  b = function() Sys.setenv(MARGINPLYR_SWEEP_FIXTURE = \"1\"))"
), setting_probes)
fresh(in_repo("run", first, setting_probes, path("setting.rds")))
cached(in_repo("run", first, setting_probes, path("setting.rds")))
Sys.setenv(MARGINPLYR_SWEEP_FIXTURE = "1")
fresh(in_repo("run", first, setting_probes, path("setting.rds")))
Sys.unsetenv("MARGINPLYR_SWEEP_FIXTURE")

# A script edited while the revision installs, or between two workers' reads,
# stops the run.
edited_script <- path("edited-script.R")
expect(file.copy(sweep, edited_script), "Copying the script failed")
edit_script <- sprintf("cat(\"# edited\\n\", file = %s, append = TRUE)",
                       deparse(edited_script))
installing_edit <- commit_file("R/edit.R", edit_script)
refused(
  in_repo("run", installing_edit, probes_file, path("edited-script.rds"),
          script = edited_script),
  "changed during the run"
)
unlink(joined_mark)
writeLines(gsub(deparse(joined_probes), deparse(edited_script),
                readLines(file.path(joined_directory, "b-probes.R")),
                fixed = TRUE),
           file.path(joined_directory, "b-probes.R"))
Sys.setenv(MARGINPLYR_SWEEP_WORKERS = "2")
refused(
  in_repo("run", parallel_library, joined_directory, path("script-joined"),
          script = edited_script),
  "changed during the run"
)
Sys.unsetenv("MARGINPLYR_SWEEP_WORKERS")

# With the setting unset, a directory's files share one worker per core.
unset_directory <- with_workers(
  NA_character_, "run", parallel_library, one_worker, path("unset")
)
succeeds(unset_directory)
cores <- parallel::detectCores()
expect(
  isTRUE(cores < 2L) ||
    length(unique(readRDS(path("unset/shared-probes.rds")))) > 1L,
  "A directory ran in one worker with the setting unset"
)

# `run` prints each file's CPU seconds, summed over the workers, and the share
# the probes that reached no kind spent. A kept result holds no time, and a
# build that records no kinds has no share. Neither line reaches a result file.
spinning_probes <- path("spinning.R")
writeLines(c(
  "spin <- function(seconds) {",
  "  until <- sum(proc.time()[1:2]) + seconds",
  "  while (sum(proc.time()[1:2]) < until) NULL",
  "  1",
  "}",
  "probes <- list(control = function() {",
  "  Sys.sleep(3)",
  "  spin(1)",
  "  stop(\"refused\")",
  "})",
  "probe_groups <- list(",
  "  list(setup = function() {",
  "    marginplyr:::grouping_backend(data.frame())",
  "    spin(1)",
  "  }, outputs = list(reached = function(state) spin(2))),",
  "  list(setup = function() spin(1),",
  "       outputs = list(grouped = function(state) state))",
  ")"
), spinning_probes)
cpu_line <- function(result) {
  line <- grep("CPU seconds", strsplit(result$output, "\n")[[1L]],
               value = TRUE)
  expect(length(line) == 1L, result$output)
  line
}
number_after <- function(line, pattern) {
  as.numeric(sub(paste0(".*", pattern, ".*"), "\\1", line))
}
for (workers in c("1", "2")) {
  timed <- with_workers(
    workers, "run", parallel_library, spinning_probes,
    path(paste0("spinning-", workers, ".rds"))
  )
  succeeds(timed)
  seconds <- number_after(cpu_line(timed), "CPU seconds: ([0-9.]+)")
  share <- number_after(cpu_line(timed), ", ([0-9]+)% in probes that reached")
  # The control and the setup of the group that reached no kind spend 2 of the
  # 5 seconds spun, and loading the probe file adds to the total alone.
  expect(seconds >= 5 && share > 25 && share <= 45, timed$output)
}
spun <- readRDS(path("spinning-1.rds"))
expect(
  identical(spun, readRDS(path("spinning-2.rds"))) &&
    identical(names(attributes(spun)), c("names", "backend_kinds")) &&
    identical(names(attr(spun, "backend_kinds")), c("reached", "values")),
  "The result file holds more than the outcomes and their kinds"
)
unlink(list.files(results, full.names = TRUE))
measured <- in_repo("run", second, probes_file, path("cpu-measured.rds"))
fresh(measured)
entry <- list.files(results, full.names = TRUE)
expect(
  length(entry) == 1L &&
    identical(names(readRDS(entry)), c("outcomes", "versions")),
  "A cache entry holds more than the outcomes and versions"
)
kept <- in_repo("run", second, probes_file, path("cpu-kept.rds"))
cached(kept)
expect(grepl("not measured", cpu_line(kept), fixed = TRUE), kept$output)
kindless <- in_repo("run", first, probes_file, path("cpu-kindless.rds"))
fresh(kindless)
expect(
  grepl("CPU seconds: [0-9.]+; .*no `grouping_backend", cpu_line(kindless)),
  kindless$output
)

# Above 5,000 probes, `run` asks for another look at the crossed axes.
asked <- "look again at which axes are crossed"
for (count in c(5000L, 5001L)) {
  many_probes <- with_workers(
    "1", "run", parallel_library, sized(count), path("many.rds")
  )
  succeeds(many_probes)
  expect(
    identical(grepl(asked, many_probes$output, fixed = TRUE), count > 5000L),
    many_probes$output
  )
}

# A directory run prints both lines under the file each is about, the second
# for a kept result too.
cost_directory <- path("cost")
dir.create(cost_directory)
expect(
  all(file.copy(
    c(sized(5001L), spinning_probes),
    file.path(cost_directory, c("many-probes.R", "spinning-probes.R"))
  )),
  "Copying the probe files failed"
)
printed <- function(pattern) {
  costs <- with_workers(
    "2", "run", with_backend, cost_directory, path("cost-out")
  )
  succeeds(costs)
  lines <- strsplit(costs$output, "\n")[[1L]]
  lines <- lines[seq(grep("^many-probes", lines), length(lines))]
  expect(
    identical(grepl(pattern, lines), c(FALSE, TRUE, FALSE, FALSE, TRUE)) &&
      identical(grepl(asked, lines, fixed = TRUE),
                c(FALSE, FALSE, TRUE, FALSE, FALSE)),
    costs$output
  )
  lines[c(2L, 5L)]
}
spent <- number_after(printed("CPU seconds: [0-9.]+, [0-9]+% in probes"),
                      "CPU seconds: ([0-9.]+)")
expect(spent[[1L]] < 5 && spent[[2L]] >= 5, paste(spent, collapse = " "))
invisible(printed("CPU seconds: not measured"))

cat("Regression sweep command fixtures passed.\n")
