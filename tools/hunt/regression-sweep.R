#!/usr/bin/env Rscript
# Does one build return what another returns, probe for probe? The base is
# usually the merge-base with `main` and the head a branch under review.
# `design/agents/implement-spec.md` and `design/agents/triage.md` say when to
# run it.
#
#   Rscript tools/hunt/regression-sweep.R run BUILD PROBES OUT
#   Rscript tools/hunt/regression-sweep.R compare BASE HEAD
#   Rscript tools/hunt/regression-sweep.R library BUILD
#
# `run` loads marginplyr from BUILD, sources the R file PROBES, which leaves
# `probes`, a named list of functions of no arguments, and/or `probe_groups`, a
# list of `list(setup = function() ..., outputs = list(<name> = function(state)
# ..., ...))` entries whose `setup()` runs once per group and whose `outputs`
# receive its return value and inherit the `grouping_backend()` kinds `setup()`
# reached. `run` saves each probe's value, or its error's class and first line,
# to the RDS file OUT. BUILD is a private library holding marginplyr, or a git
# revision of this repository. A probe collects what it returns: `run` stops on
# a `tbl_lazy` or a `dtplyr_step`, whose fields differ between two runs of one
# build.
#
# PROBES may be a directory instead, whose every `*-probes.R` file one set of
# workers then runs. OUT is then a directory too, which receives one RDS file
# per probe file, and `compare` takes two such directories. `run BUILD
# tools/hunt OUT` is one complete sweep of a build. A file that fails leaves
# the others their results.
#
# For a git revision, `run` caches both the installed build and the result (see
# `package_paths`, `result_path()`, and `installed_versions()`). Pass BUILD as
# a library directory to bypass the cache and run afresh.
#
# `context` is an optional atomic vector the probe file leaves beside
# `probes`, naming everything outside the build that its results depend on,
# such as whether a server its probes connect to answered. `run` sources the
# file before the cache lookup so `result_path()` can key on it. The file owns
# what it reaches, so it attempts any connection when sourced, not inside a
# probe.
#
# `run` shares the execution units of a file (each standalone probe and each
# `probe_groups` entry is one indivisible unit) among worker processes when it
# holds 100 probes or more, one per physical core and no more than there are
# units; a directory's files share one such set of workers whatever they hold.
# Where R cannot count the cores, the count is the online CPUs `getconf`
# reports, and where that fails too `run` stops and names
# `MARGINPLYR_SWEEP_WORKERS`. Each worker is a new R process, `Rscript
# regression-sweep.R worker EXCHANGE ...`, that sources the probe file itself,
# so it owns the connections the file opens. It claims one unit after another
# in the directory EXCHANGE, where it also leaves its results, and the parent
# puts them in the probe file's order. Set `MARGINPLYR_SWEEP_WORKERS` to a
# positive integer to choose the count, where `2` or more shares a file's probes
# even when there are fewer than 100. A probe file whose probes share a resource
# its workers cannot each own leaves `parallel <- FALSE` beside `probes`, which
# runs it in one process whatever the setting says. A file fails when two of its
# processes read a different `context`, probe file or script.
#
# `compare` reads two outputs, BASE then HEAD. A miss is a probe BASE returns
# and HEAD fails, or returns not `identical()`. A probe BASE fails and HEAD
# returns is a repair, listed and counted apart, for the reader to match
# against the change's Acceptance. A probe both fail with a different error
# class is listed too, one line per pair of classes and messages, and is
# neither. A run of ten or more lowercase hexadecimal digits in a message, as
# in a `tempfile()` name, prints as `*`, so it does not split a pair. One whose
# error changes only its message is not listed.
#
# `run` also records, per probe, the `grouping_backend()` kinds the probe
# reached, and `compare` prints how many probes reached each kind (a probe is
# counted in a kind when either side reached it), which kinds none reached, and
# how many reached no kind: a probe refused before inspection, or failing in
# its own setup, reaches none. The kinds `grouping_backend()` can return are
# read from the `enabled` table of `backend_capabilities()` in the build. For
# an output from a build that lacks `grouping_backend()`, or one written before
# the recording existed, `compare` says the kinds were not recorded.
#
# `run` also prints, per probe file, the CPU seconds spent sourcing it and
# running its probes, summed over the processes that did both, and the share
# spent in probes that reached no kind. A group's `setup()` counts into that
# share when none of its outputs reached one.
#
# `library` prints the library `run` loads BUILD from, installing a git
# revision first where the cache lacks it, for a script that takes a library.
args <- commandArgs(trailingOnly = TRUE)

# Above this many probes in one file, `run` asks for another look at the axes
# the file crosses.
probe_limit <- 5000L

# This process's and its finished children's; Windows reports no children's.
cpu_seconds <- function() sum(proc.time()[-3L], na.rm = TRUE)

cache_root <- file.path(tools::R_user_dir("marginplyr", "cache"),
                        "regression-sweep")

git <- function(...) {
  out <- suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(out, "status"))) {
    stop("git ", paste(c(...), collapse = " "), " failed: ",
         paste(out, collapse = "\n"), call. = FALSE)
  }
  out
}

# The top-level entries a revision is keyed and installed by; one a revision
# lacks is skipped. A probe that reads anything else, such as the help or
# `NEWS.md`, gets one result for two revisions that differ only there.
package_paths <- c("DESCRIPTION", "NAMESPACE", "R", "data", "inst", "po",
                   "src")

# The `git ls-tree` lines of revision `sha`'s entries in `package_paths`,
# named by their paths. Each names its entry's object, so two revisions with
# equal lines hold equal content there.
package_entries <- function(sha) {
  entries <- git("ls-tree", sha)
  names(entries) <- sub("^[^\t]*\t", "", entries)
  entries[names(entries) %in% package_paths]
}

# Installs the top-level `paths` of revision `sha` into `library`. Runs
# started together race here, so each installs into its own staging directory
# and moves it into place; a run that loses the race keeps the winner's copy
# of the same content.
install_revision <- function(sha, paths, library) {
  dir.create(dirname(library), recursive = TRUE, showWarnings = FALSE)
  staging <- tempfile("install-", tmpdir = dirname(library))
  dir.create(file.path(staging, "lib"), recursive = TRUE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  source <- file.path(staging, "source")
  git("archive", "--output", file.path(staging, "source.tar"), sha, "--",
      paths)
  utils::untar(file.path(staging, "source.tar"), exdir = source)
  # Standard output is left to the path `library` prints.
  log <- suppressWarnings(system2(
    file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", "--no-docs", "--no-multiarch", "--no-test-load", "-l",
      file.path(staging, "lib"), source),
    stdout = TRUE
  ))
  writeLines(log, stderr())
  if (!is.null(attr(log, "status"))) {
    stop("Installing ", sha, " failed.", call. = FALSE)
  }
  if (!file.rename(file.path(staging, "lib"), library) &&
        !dir.exists(file.path(library, "marginplyr"))) {
    stop("Could not move the installed ", sha, " to ", library, ".",
         call. = FALSE)
  }
}

# The library BUILD names, and its content key when BUILD is a revision.
resolve_build <- function(build) {
  if (dir.exists(build)) {
    return(list(library = build, key = NULL))
  }
  sha <- git("rev-parse", "--verify", paste0(build, "^{commit}"))
  entries <- package_entries(sha)
  key_file <- tempfile()
  writeLines(entries, key_file)
  key <- unname(tools::md5sum(key_file))
  library <- file.path(cache_root, "lib", key)
  if (!dir.exists(file.path(library, "marginplyr"))) {
    install_revision(sha, names(entries), library)
  }
  list(library = library, key = key)
}

# The digest of the probe file's parsed code. Comments and layout are not in
# the parse with `keep.source = FALSE`, so editing only those leaves it as it
# was, and a changed expression, literal, name or string changes it.
probes_digest <- function(probes) {
  serialized <- tempfile()
  on.exit(unlink(serialized), add = TRUE)
  writeBin(serialize(parse(file = probes, keep.source = FALSE),
                     connection = NULL), serialized)
  unname(tools::md5sum(serialized))
}

# The path this script was started from.
script_path <- function() {
  script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  # Rscript writes each space in the path as `~+~`.
  gsub("~+~", " ", sub("^--file=", "", script), fixed = TRUE)
}

# What the script held when this process started.
script_digest <- unname(tools::md5sum(script_path()))

# `stamp` is the probe file's `source_stamp()` and `context` its `context`,
# NULL when it leaves none.
result_path <- function(key, stamp, context) {
  env <- Sys.getenv()
  env <- env[startsWith(names(env), "MARGINPLYR_") &
               names(env) != "MARGINPLYR_SWEEP_WORKERS"]
  key_file <- tempfile()
  writeLines(c(key, stamp, R.version.string, paste0(names(env), "=", env),
               "context:", as.character(context)),
             key_file)
  file.path(cache_root, "results",
            paste0(unname(tools::md5sum(key_file)), ".rds"))
}

# The version and build of every package on the library path, the first copy
# of each as library() finds it. A probe that failed because a package was
# missing reads differently once it is installed, so the whole table is
# compared; the build stamp tells a reinstall at an unchanged version apart.
installed_versions <- function() {
  table <- utils::installed.packages(lib.loc = .libPaths(),
                                     fields = c("Version", "Built"))
  table <- table[!duplicated(table[, "Package"]), , drop = FALSE]
  versions <- paste(table[, "Version"], table[, "Built"])
  names(versions) <- table[, "Package"]
  versions[order(names(versions), method = "radix")]
}

# The kinds `backend_capabilities()` names in its `enabled` table, which is
# where the build under test lists every kind `grouping_backend()` can return;
# NULL when the build holds no such table.
backend_kind_values <- function(namespace) {
  capabilities <- get0("backend_capabilities", namespace, inherits = FALSE)
  if (!is.function(capabilities)) {
    return(NULL)
  }
  for (statement in as.list(body(capabilities))) {
    if (is.call(statement) && identical(statement[[1L]], as.name("<-")) &&
          identical(statement[[2L]], as.name("enabled")) &&
          is.call(statement[[3L]]) &&
          identical(statement[[3L]][[1L]], as.name("list"))) {
      return(setdiff(names(statement[[3L]]), ""))
    }
  }
  NULL
}

# Replaces `grouping_backend()` in the namespace with a function that records
# each kind it returns into the environment this returns, or returns NULL when
# the build has none. Internal callers look the name up in the namespace, so
# they reach the replacement; it passes its arguments through, and a caller's
# environment seen from inside the original is the replacement's, which only
# changes the call an error names.
record_backend_kinds <- function(namespace) {
  original <- get0("grouping_backend", namespace, inherits = FALSE)
  if (!is.function(original)) {
    return(NULL)
  }
  recorder <- new.env()
  recorder$reached <- character()
  recording <- function(...) {
    backend <- original(...)
    recorder$reached <- c(recorder$reached, backend$kind)
    backend
  }
  unlockBinding("grouping_backend", namespace)
  assign("grouping_backend", recording, envir = namespace)
  lockBinding("grouping_backend", namespace)
  recorder
}

# Validates `probes` and `probe_groups` in `probe_env` and returns the combined
# probe names in file order (`probes` followed by `probe_groups`).
validate_probes <- function(probe_env) {
  probes <- probe_env$probes
  groups <- probe_env$probe_groups
  p_names <- character()
  if (!is.null(probes)) {
    if (!is.list(probes)) {
      stop("`probes` must be a list of functions.", call. = FALSE)
    }
    if (length(probes) > 0L) {
      p_names <- names(probes)
      if (is.null(p_names) || anyNA(p_names) || !all(nzchar(p_names))) {
        stop("Every probe needs a name of its own.", call. = FALSE)
      }
    }
  }
  group_names <- character()
  if (!is.null(groups)) {
    if (!is.list(groups)) {
      stop("`probe_groups` must be a list of groups.", call. = FALSE)
    }
    group_name_list <- lapply(groups, function(group) {
      if (!is.list(group) || !is.function(group$setup) ||
            !is.list(group$outputs) || length(group$outputs) == 0L ||
            !all(vapply(group$outputs, is.function, NA))) {
        stop("Every probe group needs a `setup` function and a non-empty ",
             "`outputs` list of functions.", call. = FALSE)
      }
      g_names <- names(group$outputs)
      if (is.null(g_names) || anyNA(g_names) || !all(nzchar(g_names))) {
        stop("Every probe needs a name of its own.", call. = FALSE)
      }
      g_names
    })
    group_names <- unlist(group_name_list, use.names = FALSE)
  }
  all_names <- c(p_names, group_names)
  if (length(all_names) == 0L || anyDuplicated(all_names)) {
    stop("Every probe needs a name of its own.", call. = FALSE)
  }
  all_names
}

# What the probe file `probes` and this script hold now.
source_stamp <- function(probes) {
  c(probes_digest(probes), unname(tools::md5sum(script_path())))
}

refuse_edit <- function() {
  stop("The probe file or this script changed during the run.", call. = FALSE)
}

# The caller has put BUILD's library first on .libPaths(). Loads marginplyr and
# sources the probe file `probes` into an environment of its own, which holds
# `probes`, `probe_groups`, and any `context`, and whose attribute `stamp` is
# the `source_stamp()` it was sourced from.
load_probes <- function(probes) {
  Sys.setenv(LANGUAGE = "en")
  stamp <- source_stamp(probes)
  options(duckdb.home = file.path(tempdir(), "duckdb"))
  suppressMessages(library(marginplyr))
  # The probe file defines its own names, so it runs in an environment of
  # its own.
  probe_env <- new.env()
  source(probes, local = probe_env)
  if (!is.null(probe_env$context) && !is.atomic(probe_env$context)) {
    stop("`context` must be an atomic vector.", call. = FALSE)
  }
  if (!is.null(probe_env$parallel) && !isTRUE(probe_env$parallel) &&
        !isFALSE(probe_env$parallel)) {
    stop("`parallel` must be TRUE or FALSE.", call. = FALSE)
  }
  validate_probes(probe_env)
  if (!identical(source_stamp(probes), stamp) ||
        !identical(stamp[[2L]], script_digest)) {
    refuse_edit()
  }
  structure(probe_env, stamp = stamp)
}

# `MARGINPLYR_SWEEP_WORKERS` as a positive integer, or NULL when it is unset.
worker_setting <- function() {
  setting <- Sys.getenv("MARGINPLYR_SWEEP_WORKERS", NA_character_)
  if (is.na(setting)) {
    return(NULL)
  }
  if (!grepl("^[0-9]{1,9}$", setting) || as.integer(setting) < 1L) {
    stop("`MARGINPLYR_SWEEP_WORKERS` must be a positive integer.",
         call. = FALSE)
  }
  as.integer(setting)
}

# Below this many probes a run of one file with `MARGINPLYR_SWEEP_WORKERS`
# unset starts no workers, which would cost more than they save.
parallel_threshold <- 100L

# The number of processes that run `probe_env`'s probes, 1 for the parent
# alone. `requested` is `worker_setting()`; the caller has checked the probe
# names.
plan_workers <- function(probe_env, requested) {
  n_units <- length(probe_env$probes) + length(probe_env$probe_groups)
  n_probes <- length(probe_env$probes) + sum(vapply(
    probe_env$probe_groups, function(g) length(g$outputs), integer(1L)
  ))
  if (isFALSE(probe_env$parallel) || n_units < 2L) {
    return(1L)
  }
  if (!is.null(requested)) {
    return(min(requested, n_units))
  }
  if (n_probes < parallel_threshold) {
    return(1L)
  }
  max(1L, min(core_count(), n_units))
}

# The physical cores, else the logical ones, else the online CPUs `getconf`
# reports: on macOS `detectCores()` runs the `sysctl` command, which a sandbox
# can deny while `getconf` still answers.
core_count <- function() {
  cores <- parallel::detectCores(logical = FALSE)
  if (is.na(cores)) {
    cores <- parallel::detectCores()
  }
  if (is.na(cores)) {
    cores <- online_cpus()
  }
  if (is.na(cores)) {
    stop("Could not count this machine's cores to share the probes among ",
         "workers. Set `MARGINPLYR_SWEEP_WORKERS` to the number of worker ",
         "processes.", call. = FALSE)
  }
  cores
}

# `getconf _NPROCESSORS_ONLN` as a positive integer, NA when it fails.
online_cpus <- function() {
  out <- tryCatch(
    suppressWarnings(system2("getconf", "_NPROCESSORS_ONLN", stdout = TRUE,
                             stderr = FALSE)),
    error = function(cnd) NULL
  )
  if (!is.null(attr(out, "status")) || length(out) != 1L ||
        !grepl("^[0-9]{1,9}$", out) || as.integer(out) < 1L) {
    return(NA_integer_)
  }
  as.integer(out)
}

sweep_error <- function(cnd) {
  structure(
    list(class = class(cnd),
         message = sub("\n.*", "", conditionMessage(cnd))),
    class = "sweep_error"
  )
}

# All of a `sweep_error`'s classes and its message, on one line.
describe_error <- function(error) {
  paste0(
    paste(error$class, collapse = "/"), ": ",
    gsub("[0-9a-f]{10,}", "*", paste(error$message, collapse = " "))
  )
}

# The execution units of `probe_env` in file order: each standalone probe, as
# a group without a `setup`, then each `probe_groups` entry.
probe_units <- function(probe_env) {
  c(lapply(seq_along(probe_env$probes), function(index) {
    list(outputs = probe_env$probes[index])
  }), probe_env$probe_groups)
}

# Runs one unit. `recorder` is what `record_backend_kinds()` returned, NULL
# when the build has none. Returns `outcomes`, `reached` and `unreached_cpu`,
# the CPU seconds spent on probes that reached no kind (both NULL without a
# recorder), and `lazy`, the names whose outcome is a lazy value; a unit that
# gave one returns no outcomes.
run_unit <- function(unit, recorder) {
  attempt <- function(code) {
    if (!is.null(recorder)) {
      recorder$reached <- character()
    }
    started <- cpu_seconds()
    value <- tryCatch(suppressWarnings(code), error = sweep_error)
    list(value = value, reached = recorder$reached,
         cpu = cpu_seconds() - started)
  }
  grouped <- !is.null(unit$setup)
  setup <- if (grouped) attempt(unit$setup())
  results <- lapply(unit$outputs, function(output) {
    if (inherits(setup$value, "sweep_error")) {
      # The setup's time is counted once, apart from the outputs'.
      return(replace(setup, "cpu", 0))
    }
    result <- attempt(if (grouped) output(setup$value) else output())
    result$reached <- c(setup$reached, result$reached)
    result
  })
  outcomes <- lapply(results, `[[`, "value")
  lazy <- vapply(outcomes, inherits, NA, c("tbl_lazy", "dtplyr_step"))
  unreached <- vapply(results, function(result) {
    length(result$reached) == 0L
  }, NA)
  cpu <- vapply(results, `[[`, 0, "cpu")
  list(
    outcomes = if (!any(lazy)) outcomes,
    reached = if (!is.null(recorder)) {
      lapply(results, function(result) sort(unique(result$reached)))
    },
    unreached_cpu = if (!is.null(recorder)) {
      sum(cpu[unreached], if (all(unreached)) setup$cpu)
    },
    lazy = names(outcomes)[lazy]
  )
}

# Runs the units of `probe_env` whose index `take()` accepts, asked in file
# order. dbplyr counts the columns and subqueries it names in two options, reset
# for each unit so the names its queries hold do not depend on which units this
# process ran before it.
run_units <- function(probe_env, take = function(index) TRUE) {
  units <- probe_units(probe_env)
  namespace <- asNamespace("marginplyr")
  recorder <- record_backend_kinds(namespace)
  options(dbplyr_column_name = 0, dbplyr_subquery_name = 0)
  started <- options()
  done <- list()
  for (index in seq_along(units)) {
    if (take(index)) {
      options(started)
      done[[as.character(index)]] <- run_unit(units[[index]], recorder)
    }
  }
  list(units = done, names = validate_probes(probe_env),
       context = probe_env$context, values = backend_kind_values(namespace))
}

# Written whole and then moved, so a reader never sees half a file.
save_whole <- function(object, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  partial <- tempfile("partial-", tmpdir = dirname(file))
  saveRDS(object, partial)
  file.rename(partial, file)
}

# The cache file of `probe_env`'s result, NULL for a library. A probe can change
# the environment the key holds, so the caller asks before any probe runs.
cache_file <- function(pool, probe_env) {
  if (!is.null(pool$key)) {
    result_path(pool$key, attr(probe_env, "stamp"), probe_env$context)
  }
}

# The outcomes `file`, a `cache_file()`, holds for the packages of `pool`.
cached_outcomes <- function(pool, file) {
  if (is.null(file)) {
    return(NULL)
  }
  entry <- if (file.exists(file)) {
    tryCatch(readRDS(file), error = function(cnd) NULL)
  }
  if (identical(entry$versions, pool$versions)) entry$outcomes
}

# The files of one `run`, a row each: the probe file and where its results go.
sweep_files <- function(probes, out) {
  if (!dir.exists(probes)) {
    return(data.frame(probes = probes, out = out))
  }
  found <- list.files(probes, pattern = "-probes[.]R$", full.names = TRUE)
  if (length(found) == 0L) {
    stop("There is no `*-probes.R` file in ", probes, ".", call. = FALSE)
  }
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  data.frame(
    probes = found,
    out = file.path(out, sub("[.]R$", ".rds", basename(found)))
  )
}

# The processes of a run meet in the directory `pool$exchange`, which holds a
# directory per file, named by its row in `pool$files`. Creating a directory
# succeeds in one process alone, which is how a process claims a file to open
# or a unit to run.
claim <- function(...) dir.create(file.path(...), showWarnings = FALSE)
file_directory <- function(pool, index) file.path(pool$exchange, index)

# Tells the other processes what the file `index` holds: `units`, how many are
# to run, `shared`, whether more than one process may run them, `context`, and
# `stamp`, which `load_probes()` gave the file.
share_plan <- function(pool, index, probe_env, units, file) {
  directory <- file_directory(pool, index)
  dir.create(file.path(directory, "claims"))
  save_whole(list(units = units, shared = !isFALSE(probe_env$parallel),
                  context = probe_env$context,
                  stamp = attr(probe_env, "stamp"), file = file),
             file.path(directory, "plan.rds"))
}

# A worker's whole job, run in a fresh R process: source one probe file, plan
# it unless another process has, and run the units it claims. Creates the file
# `ended` last, which a process that quits on the way does not.
sweep_worker <- function(exchange, index, ended) {
  pool <- readRDS(file.path(exchange, "pool.rds"))
  directory <- file_directory(pool, index)
  .libPaths(pool$libraries)
  started <- cpu_seconds()
  probe_env <- load_probes(pool$files$probes[[index]])
  if (!file.exists(file.path(directory, "plan.rds"))) {
    file <- cache_file(pool, probe_env)
    cached <- cached_outcomes(pool, file)
    if (!is.null(cached)) {
      save_whole(cached, file.path(directory, "cached.rds"))
      share_plan(pool, index, probe_env, 0L, file)
      return(file.create(ended))
    }
    share_plan(pool, index, probe_env, length(probe_units(probe_env)), file)
  }
  results <- run_units(probe_env, function(unit) {
    !file.exists(file.path(directory, "failed")) &&
      claim(directory, "claims", unit)
  })
  results$stamp <- attr(probe_env, "stamp")
  results$cpu <- cpu_seconds() - started
  save_whole(results, tempfile("result-", directory, ".rds"))
  file.create(ended)
}

# The units of the file `index` left to claim, per worker once one more joins:
# 0 where none may, and NA while the file is being planned.
units_left <- function(pool, index) {
  directory <- file_directory(pool, index)
  if (file.exists(file.path(directory, "failed"))) {
    return(0)
  }
  if (!file.exists(file.path(directory, "plan.rds"))) {
    return(NA_real_)
  }
  plan <- readRDS(file.path(directory, "plan.rds"))
  left <- plan$units - length(list.files(file.path(directory, "claims")))
  workers <- length(list.files(directory, pattern = "^worker-"))
  if (workers > 0L && !plan$shared) 0 else left / (workers + 1)
}

# The file an idle worker slot works on next: one that no process has opened,
# or else the one with the most units left for it. NA when `units_left()` is
# below 1 for every file.
next_file <- function(pool) {
  files <- seq_len(nrow(pool$files))
  repeat {
    for (index in files) {
      if (claim(file_directory(pool, index), "opened")) {
        return(index)
      }
    }
    left <- vapply(files, units_left, 0, pool = pool)
    if (any(left >= 1, na.rm = TRUE)) {
      return(which.max(left))
    }
    if (!anyNA(left)) {
      return(NA_integer_)
    }
    Sys.sleep(0.05)
  }
}

# Runs worker processes one after another until `next_file()` gives none. Each
# sources one probe file, so what the file attaches, registers or connects to
# reaches no other file's probes. `command` is Rscript and this script.
work_slot <- function(pool, command) {
  repeat {
    index <- next_file(pool)
    if (is.na(index)) break
    directory <- file_directory(pool, index)
    log <- tempfile("worker-", directory)
    ended <- tempfile("ended-", directory)
    status <- system2(
      command[[1L]],
      c(shQuote(command[[2L]]), "worker", shQuote(pool$exchange), index,
        shQuote(ended)),
      stdout = FALSE, stderr = log
    )
    if (!identical(status, 0L) || !file.exists(ended)) {
      writeLines(
        c(paste0("Sweep worker for ", basename(pool$files$probes[[index]]),
                 " failed with exit status ", status, ":"), readLines(log)),
        file.path(directory, "failed")
      )
    }
    unlink(log)
  }
}

# Seconds `parallel::makePSOCKcluster()` waits for its processes to connect
# before failing, instead of R's 120-second default.
cluster_setup_timeout <- 15

start_cluster <- function(workers) {
  tryCatch(
    parallel::makePSOCKcluster(workers, setup_timeout = cluster_setup_timeout),
    error = function(cnd) {
      stop(
        "Failed to start ", workers, " sweep worker processes (",
        conditionMessage(cnd), "). ",
        "Set `MARGINPLYR_SWEEP_WORKERS=1` to run serially when local ",
        "socket binding is unavailable.",
        call. = FALSE
      )
    }
  )
}

# Whether the worker slots are forked children rather than a PSOCK cluster. The
# option `marginplyr.sweep_fork = FALSE` takes the PSOCK route where R can
# fork, which is how `tools/test-regression-sweep.R` reaches it.
fork_workers <- function() {
  .Platform$OS.type == "unix" &&
    !isFALSE(getOption("marginplyr.sweep_fork"))
}

# Runs `workers` worker slots at once until every file of `pool` is done.
run_slots <- function(pool, workers) {
  command <- c(file.path(R.home("bin"), "Rscript"),
               normalizePath(script_path()))
  if (workers == 1L) {
    return(work_slot(pool, command))
  }
  if (!fork_workers()) {
    cluster <- start_cluster(workers)
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    parallel::clusterExport(
      cluster, c("claim", "file_directory", "next_file", "units_left"),
      envir = environment(run_slots)
    )
    return(parallel::clusterCall(cluster, work_slot, pool, command))
  }
  # A finalizer the child's garbage collector ran would act on the child's
  # copy of an object the probe file left unreachable, such as a database
  # connection, so the parent runs every pending one first.
  gc()
  parallel::mccollect(lapply(seq_len(workers), function(slot) {
    parallel::mcparallel(work_slot(pool, command))
  }))
}

# One file's outcomes in the probe file's order, from the `run_units()` values
# `results` of the processes that shared it, each of which has to have read the
# `context` of the process that planned it. They carry a `backend_kinds`
# attribute when the build has `grouping_backend()`: `reached`, each probe's
# sorted kinds, and `values`, the kinds the build can return.
join_results <- function(results, context) {
  for (result in results) {
    if (!identical(result$context, context)) {
      stop("`context` differs between worker processes: ",
           "the probe file's context must not depend on the process.",
           call. = FALSE)
    }
  }
  units <- unlist(lapply(results, `[[`, "units"), recursive = FALSE)
  units <- unname(units[order(as.integer(names(units)))])
  lazy <- unlist(lapply(units, `[[`, "lazy"))
  if (length(lazy) > 0L) {
    stop("These probes return a lazy value; collect it in the probe: ",
         paste(lazy, collapse = ", "), call. = FALSE)
  }
  outcomes <- do.call(c, lapply(units, `[[`, "outcomes"))
  if (!identical(names(outcomes), results[[1L]]$names)) {
    stop("The workers did not run every probe once.", call. = FALSE)
  }
  reached <- do.call(c, lapply(units, `[[`, "reached"))
  if (!is.null(reached)) {
    attr(outcomes, "backend_kinds") <- list(reached = reached,
                                            values = results[[1L]]$values)
  }
  outcomes
}

# What the processes that ran a file spent: `total` CPU seconds, and
# `unreached`, those of the probes that reached no kind, NULL when the build
# records none. `results` are their `run_units()` values, each with its `cpu`.
# Kept apart from the outcomes, which are what a result file holds.
sweep_cost <- function(results) {
  units <- unlist(lapply(results, `[[`, "units"), recursive = FALSE)
  list(
    total = sum(vapply(results, `[[`, 0, "cpu")),
    unreached = unlist(lapply(units, `[[`, "unreached_cpu"))
  )
}

# What the workers left for the file `index`: its `outcomes`; and unless
# `cached` says they are the ones the cache holds, its `cost` and `file`, its
# `cache_file()`.
collect_file <- function(pool, index) {
  directory <- file_directory(pool, index)
  failure <- file.path(directory, "failed")
  if (file.exists(failure)) {
    stop(paste(readLines(failure), collapse = "\n"), call. = FALSE)
  }
  cached <- file.path(directory, "cached.rds")
  if (file.exists(cached)) {
    return(list(outcomes = readRDS(cached), cached = TRUE))
  }
  results <- lapply(
    list.files(directory, pattern = "^result-", full.names = TRUE), readRDS
  )
  if (length(results) == 0L) {
    stop("No sweep worker left a result.", call. = FALSE)
  }
  plan <- readRDS(file.path(directory, "plan.rds"))
  outcomes <- join_results(results, plan$context)
  for (result in results) {
    if (!identical(result$stamp, plan$stamp)) {
      refuse_edit()
    }
  }
  list(outcomes = outcomes, cached = FALSE, file = plan$file,
       cost = sweep_cost(results))
}

finish_file <- function(pool, index, collected, note = NULL) {
  outcomes <- collected$outcomes
  saveRDS(outcomes, pool$files$out[[index]])
  if (collected$cached) {
    note <- " (cached)"
  } else if (!is.null(collected$file)) {
    save_whole(list(outcomes = outcomes, versions = pool$versions),
               collected$file)
  }
  cat(length(outcomes), " probes, ",
      sum(vapply(outcomes, inherits, NA, "sweep_error")), " errors", note,
      "\n", sep = "")
  report_cost(collected$cost, length(outcomes))
}

# The lines `run` adds under a file's counts. `cost` is a `sweep_cost()`, NULL
# for a result read from the cache, which holds no time.
report_cost <- function(cost, probes) {
  cat("CPU seconds: ")
  if (is.null(cost)) {
    cat("not measured, the result came from the cache\n")
  } else if (is.null(cost$unreached)) {
    cat(sprintf("%.1f; ", cost$total),
        "the build has no `grouping_backend()` to record kinds\n", sep = "")
  } else {
    cat(sprintf(
      "%.1f, %.0f%% in probes that reached no `grouping_backend()` kind\n",
      cost$total, 100 * sum(cost$unreached) / cost$total
    ))
  }
  if (probes > probe_limit) {
    cat("More than ", probe_limit, " probes: look again at which axes are ",
        "crossed. A native control may go only when no count of agreement ",
        "with the native result rests on it.\n", sep = "")
  }
}

# `run` for one probe file, which the parent itself opens.
run_file <- function(pool, requested) {
  started <- cpu_seconds()
  probe_env <- load_probes(pool$files$probes)
  file <- cache_file(pool, probe_env)
  cached <- cached_outcomes(pool, file)
  if (!is.null(cached)) {
    return(finish_file(pool, 1L, list(outcomes = cached, cached = TRUE)))
  }
  workers <- plan_workers(probe_env, requested)
  if (workers == 1L) {
    results <- run_units(probe_env)
    results$cpu <- cpu_seconds() - started
    outcomes <- join_results(list(results), probe_env$context)
    return(finish_file(pool, 1L, list(outcomes = outcomes, cached = FALSE,
                                      file = file,
                                      cost = sweep_cost(list(results)))))
  }
  claim(file_directory(pool, 1L), "opened")
  share_plan(pool, 1L, probe_env, length(probe_units(probe_env)), file)
  run_slots(pool, workers)
  finish_file(pool, 1L, collect_file(pool, 1L),
              paste0(" (", workers, " workers)"))
}

# `run` for a directory of probe files, which the workers open. A file that
# fails costs no other its results.
run_directory <- function(pool, requested) {
  run_slots(pool, if (is.null(requested)) core_count() else requested)
  failed <- 0L
  for (index in seq_len(nrow(pool$files))) {
    name <- basename(pool$files$probes[[index]])
    cat(name, ": ", sep = "")
    tryCatch(
      finish_file(pool, index, collect_file(pool, index)),
      error = function(cnd) {
        cat("failed\n", conditionMessage(cnd), "\n", sep = "")
        failed <<- failed + 1L
      }
    )
  }
  if (failed > 0L) {
    stop(failed, " of ", nrow(pool$files), " probe files failed.",
         call. = FALSE)
  }
}

run <- function(build, probes, out) {
  requested <- worker_setting()
  build <- resolve_build(build)
  .libPaths(c(build$library, .libPaths()))
  exchange <- tempfile("sweep-exchange-")
  dir.create(exchange)
  on.exit(unlink(exchange, recursive = TRUE), add = TRUE)
  pool <- list(
    files = sweep_files(probes, out), libraries = .libPaths(),
    key = build$key, versions = installed_versions(), exchange = exchange
  )
  pool$files$probes <- normalizePath(pool$files$probes)
  for (index in seq_len(nrow(pool$files))) {
    dir.create(file_directory(pool, index))
  }
  saveRDS(pool, file.path(exchange, "pool.rds"))
  if (dir.exists(probes)) {
    run_directory(pool, requested)
  } else {
    run_file(pool, requested)
  }
}

# Prints how the outcomes `head` differ from `base`, and returns the number of
# probes, misses and repairs.
compare_outcomes <- function(base, head) {
  if (!identical(sort(names(base)), sort(names(head)))) {
    stop("BASE and HEAD ran different probes.", call. = FALSE)
  }
  misses <- 0L
  repairs <- 0L
  reclassed <- character()
  for (name in names(base)) {
    base_failed <- inherits(base[[name]], "sweep_error")
    head_failed <- inherits(head[[name]], "sweep_error")
    if (base_failed && !head_failed) {
      repairs <- repairs + 1L
      cat(sprintf("%-70s | repair: base failed with %s\n", name,
                  base[[name]]$message))
    } else if (!base_failed && head_failed) {
      misses <- misses + 1L
      cat(sprintf("%-70s | head fails: %s | MISS\n", name,
                  head[[name]]$message))
    } else if (!base_failed && !identical(base[[name]], head[[name]])) {
      misses <- misses + 1L
      cat(sprintf("%-70s | values differ | MISS\n", name))
    } else if (base_failed &&
                 !identical(base[[name]]$class, head[[name]]$class)) {
      reclassed[[name]] <- paste(
        describe_error(base[[name]]), "->", describe_error(head[[name]])
      )
    }
  }
  for (change in unique(reclassed)) {
    changed <- names(reclassed)[reclassed == change]
    cat("error class differs in ", length(changed), " probe",
        if (length(changed) != 1L) "s", ", such as ", changed[[1L]], ": ",
        change, "\n", sep = "")
  }
  cat(length(base), "probes,", misses, "misses,", repairs, "repairs\n")
  base_kinds <- attr(base, "backend_kinds")
  head_kinds <- attr(head, "backend_kinds")
  if (is.null(base_kinds) || is.null(head_kinds)) {
    cat("backend kinds: not recorded\n")
  } else {
    reached <- lapply(names(base), function(name) {
      union(base_kinds$reached[[name]], head_kinds$reached[[name]])
    })
    values <- union(head_kinds$values, base_kinds$values)
    counted <- sort(unique(unlist(reached)))
    cat("backend kinds reached (", length(base), " probes, ",
        "either side counted):\n", sep = "")
    for (kind in counted) {
      n <- sum(vapply(reached, function(r) kind %in% r, NA))
      cat(sprintf("  %s: %d probe%s\n", kind, n, if (n == 1L) "" else "s"))
    }
    none <- sum(lengths(reached) == 0L)
    cat(sprintf("  reached no kind: %d probe%s\n", none,
                if (none == 1L) "" else "s"))
    if (is.null(values)) {
      cat("  reached by none: the kinds the build can return are not known\n")
    } else {
      unreached <- setdiff(values, counted)
      cat("  reached by none: ", if (length(unreached) > 0L) {
        paste(unreached, collapse = ", ")
      } else {
        "(every kind was reached)"
      }, "\n", sep = "")
    }
  }
  invisible(c(length(base), misses, repairs))
}

compare <- function(base, head) {
  if (!dir.exists(base)) {
    return(compare_outcomes(readRDS(base), readRDS(head)))
  }
  files <- list.files(base, pattern = "[.]rds$")
  if (!identical(files, list.files(head, pattern = "[.]rds$"))) {
    stop("BASE and HEAD hold different files.", call. = FALSE)
  }
  if (length(files) == 0L) {
    stop("There is no result file in ", base, ".", call. = FALSE)
  }
  counts <- vapply(files, function(file) {
    cat("== ", file, "\n", sep = "")
    compare_outcomes(readRDS(file.path(base, file)),
                     readRDS(file.path(head, file)))
  }, integer(3L))
  totals <- rowSums(counts)
  cat("== ", length(files), " files\n", totals[[1L]], " probes, ",
      totals[[2L]], " misses, ", totals[[3L]], " repairs\n", sep = "")
}

if (identical(args[[1L]], "run")) {
  if (length(args) != 4L) {
    stop("`run` takes BUILD, PROBES and OUT, and nothing else.",
         call. = FALSE)
  }
  run(args[[2L]], args[[3L]], args[[4L]])
} else if (identical(args[[1L]], "worker")) {
  sweep_worker(args[[2L]], as.integer(args[[3L]]), args[[4L]])
} else if (identical(args[[1L]], "compare")) {
  compare(args[[2L]], args[[3L]])
} else if (identical(args[[1L]], "library")) {
  cat(resolve_build(args[[2L]])$library, "\n", sep = "")
} else {
  stop("The first argument is `run`, `compare` or `library`.", call. = FALSE)
}
