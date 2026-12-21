#!/usr/bin/env Rscript
# Does one build return what another returns, probe for probe? The base is
# usually the merge-base with `main` and the head a branch under review.
# `design/agents/implement-spec.md` and `design/agents/triage.md` say when to
# run it.
#
#   Rscript tools/hunt/regression-sweep.R run BUILD PROBES OUT
#   Rscript tools/hunt/regression-sweep.R compare BASE HEAD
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
# `run` shares the probes among worker processes when there are 100 or more,
# one per physical core and no more than there are execution units (each
# standalone probe and each `probe_groups` entry is one indivisible unit).
# Where R cannot count the cores, the count is the online CPUs `getconf`
# reports, and where that fails too `run` stops and names
# `MARGINPLYR_SWEEP_WORKERS`. Each worker is a new R process
# that sources the probe file itself, so it owns the connections the file
# opens, and the parent reassembles the results in the probe file's order.
# Where R can fork, each worker is `Rscript regression-sweep.R worker TASK
# RESULT` started from a forked child; the two exchange files, not a socket.
# Elsewhere the workers are a PSOCK cluster. Set
# `MARGINPLYR_SWEEP_WORKERS` to a positive integer to choose the count: `1`
# runs every probe in the parent, and `2` or more shares them even when there
# are fewer than 100. A probe file whose probes share a resource its workers
# cannot each own leaves `parallel <- FALSE` beside `probes`, which runs it in
# the parent whatever the setting says. A worker whose `context` differs from
# the parent's stops the run.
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
args <- commandArgs(trailingOnly = TRUE)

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
  status <- system2(file.path(R.home("bin"), "R"),
                    c("CMD", "INSTALL", "--no-docs", "--no-multiarch",
                      "--no-test-load", "-l", file.path(staging, "lib"),
                      source))
  if (status != 0L) {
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

# `context` is the probe file's `context`, NULL when it leaves none.
result_path <- function(key, probes, context) {
  env <- Sys.getenv()
  env <- env[startsWith(names(env), "MARGINPLYR_") &
               names(env) != "MARGINPLYR_SWEEP_WORKERS"]
  key_file <- tempfile()
  script <- script_path()
  writeLines(c(key, probes_digest(probes), unname(tools::md5sum(script)),
               R.version.string, paste0(names(env), "=", env), "context:",
               as.character(context)),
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

# The caller has put BUILD's library first on .libPaths(). Loads marginplyr and
# sources the probe file `probes` into an environment of its own, which holds
# `probes`, `probe_groups`, and any `context`.
load_probes <- function(probes) {
  options(duckdb.home = file.path(tempdir(), "duckdb"))
  Sys.setenv(LANGUAGE = "en")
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
  probe_env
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

# Below this many probes an unset `MARGINPLYR_SWEEP_WORKERS` runs them in the
# parent, since starting workers costs more than they save.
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
         "processes, `1` to run them all in this one.", call. = FALSE)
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

# Probe names owned by the integer unit indices in `shard`.
unit_names <- function(probe_env, shard) {
  n_probes <- length(probe_env$probes)
  p_names <- names(probe_env$probes)
  unlist(lapply(shard, function(idx) {
    if (idx <= n_probes) {
      p_names[[idx]]
    } else {
      names(probe_env$probe_groups[[idx - n_probes]]$outputs)
    }
  }), use.names = FALSE)
}

# Runs the execution units `shard` names by integer index, in that order.
# `recorder` is what `record_backend_kinds()` returned, NULL when the build has
# none. Returns `outcomes`, `reached` (NULL without a recorder) and `lazy`, the
# names whose outcome is a lazy value, which the caller refuses.
run_shard <- function(probe_env, shard, recorder) {
  n_probes <- length(probe_env$probes)
  p_names <- names(probe_env$probes)
  shard_names <- unit_names(probe_env, shard)
  outcomes <- vector("list", length(shard_names))
  names(outcomes) <- shard_names
  reached <- if (!is.null(recorder)) {
    res <- vector("list", length(shard_names))
    names(res) <- shard_names
    res
  }
  for (idx in shard) {
    if (idx <= n_probes) {
      name <- p_names[[idx]]
      if (!is.null(recorder)) {
        recorder$reached <- character()
      }
      outcome <- tryCatch(suppressWarnings(probe_env$probes[[idx]]()),
                          error = sweep_error)
      outcomes[name] <- list(outcome)
      if (!is.null(recorder)) {
        reached[[name]] <- sort(unique(recorder$reached))
      }
    } else {
      group <- probe_env$probe_groups[[idx - n_probes]]
      if (!is.null(recorder)) {
        recorder$reached <- character()
      }
      setup_failed <- FALSE
      state <- tryCatch(suppressWarnings(group$setup()),
                        error = function(cnd) {
                          setup_failed <<- TRUE
                          sweep_error(cnd)
                        })
      setup_reached <- if (!is.null(recorder)) {
        sort(unique(recorder$reached))
      }
      out_names <- names(group$outputs)
      if (setup_failed) {
        for (name in out_names) {
          outcomes[name] <- list(state)
          if (!is.null(recorder)) {
            reached[[name]] <- setup_reached
          }
        }
      } else {
        for (name in out_names) {
          if (!is.null(recorder)) {
            recorder$reached <- character()
          }
          outcome <- tryCatch(
            suppressWarnings(group$outputs[[name]](state)),
            error = sweep_error
          )
          outcomes[name] <- list(outcome)
          if (!is.null(recorder)) {
            reached[[name]] <- sort(unique(c(setup_reached, recorder$reached)))
          }
        }
      }
      state <- NULL
    }
  }
  lazy <- vapply(outcomes, inherits, NA, c("tbl_lazy", "dtplyr_step"))
  list(outcomes = outcomes,
       reached = reached,
       lazy = shard_names[lazy])
}

# A worker's whole job, run in a fresh R process whose library path is
# `libraries`: source the probe file `probes` and run the units `shard` names.
# The outcomes of a shard holding a lazy value are not sent back, since only
# the names are refused.
sweep_worker <- function(shard, libraries, probes) {
  .libPaths(libraries)
  probe_env <- load_probes(probes)
  result <- run_shard(probe_env, shard,
                      record_backend_kinds(asNamespace("marginplyr")))
  if (length(result$lazy) > 0L) {
    result$outcomes <- NULL
    result$reached <- NULL
  }
  result$context <- probe_env$context
  result
}

# Seconds `parallel::makePSOCKcluster()` waits for workers to connect before
# failing, instead of R's 120-second default.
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

# Whether the workers start from forked children rather than as a PSOCK
# cluster. The option `marginplyr.sweep_fork = FALSE` takes the PSOCK route
# where R can fork, which is how `tools/test-regression-sweep.R` reaches it.
fork_workers <- function() {
  .Platform$OS.type == "unix" &&
    !isFALSE(getOption("marginplyr.sweep_fork"))
}

# Runs `sweep_worker()` over each of `shards` in a PSOCK cluster of as many
# workers, and returns their results in `shards`' order.
run_psock_workers <- function(shards, probes) {
  cluster <- start_cluster(length(shards))
  on.exit(parallel::stopCluster(cluster), add = TRUE)
  parallel::clusterExport(
    cluster,
    c("load_probes", "record_backend_kinds", "run_shard", "sweep_error",
      "unit_names", "validate_probes"),
    envir = environment(run_probes)
  )
  parallel::clusterApply(cluster, shards, sweep_worker,
                         libraries = .libPaths(), probes = probes)
}

# As `run_psock_workers()`, each worker this script run as `worker TASK
# RESULT` by a forked child, which only waits for it.
run_forked_workers <- function(shards, probes) {
  exchange <- tempfile("sweep-workers-")
  dir.create(exchange)
  on.exit(unlink(exchange, recursive = TRUE), add = TRUE)
  rscript <- file.path(R.home("bin"), "Rscript")
  script <- normalizePath(script_path())
  slots <- seq_along(shards)
  tasks <- file.path(exchange, paste0("task-", slots, ".rds"))
  results <- file.path(exchange, paste0("result-", slots, ".rds"))
  logs <- file.path(exchange, paste0("log-", slots, ".txt"))
  # A finalizer the child's garbage collector ran would act on the child's
  # copy of an object the probe file left unreachable, such as a database
  # connection, so the parent runs every pending one first.
  gc()
  jobs <- lapply(slots, function(i) {
    saveRDS(list(shard = shards[[i]], libraries = .libPaths(),
                 probes = probes), tasks[[i]])
    parallel::mcparallel(
      system2(rscript, c(shQuote(script), "worker", shQuote(tasks[[i]]),
                         shQuote(results[[i]])),
              stdout = FALSE, stderr = logs[[i]])
    )
  })
  statuses <- parallel::mccollect(jobs)
  for (i in slots) {
    if (!identical(statuses[[i]], 0L) || !file.exists(results[[i]])) {
      stop("Sweep worker ", i, " of ", length(slots), " failed",
           if (is.numeric(statuses[[i]])) {
             paste0(" with exit status ", statuses[[i]])
           },
           ":\n", if (file.exists(logs[[i]])) {
             paste(readLines(logs[[i]]), collapse = "\n")
           },
           call. = FALSE)
    }
  }
  lapply(results, readRDS)
}

# Runs every probe in `probe_env`, as `load_probes()` returns it, in `workers`
# processes: the parent alone for 1, otherwise that many workers, each given
# every `workers`th execution unit and the same `probes` file `probe_env` came
# from. The result carries a `backend_kinds` attribute when the build has
# `grouping_backend()`: `reached`, each probe's sorted kinds, and `values`, the
# kinds the build can return.
run_probes <- function(probe_env, probes, workers = 1L) {
  all_names <- validate_probes(probe_env)
  n_units <- length(probe_env$probes) + length(probe_env$probe_groups)
  namespace <- asNamespace("marginplyr")
  values <- backend_kind_values(namespace)
  if (workers > 1L) {
    shards <- unname(split(seq_len(n_units), rep_len(seq_len(workers),
                                                     n_units)))
    results <- if (fork_workers()) {
      run_forked_workers(shards, normalizePath(probes))
    } else {
      run_psock_workers(shards, normalizePath(probes))
    }
    for (result in results) {
      if (!identical(result$context, probe_env$context)) {
        stop("`context` differs between worker processes: ",
             "the probe file's context must not depend on the process.",
             call. = FALSE)
      }
    }
    lazy <- all_names[all_names %in% unlist(lapply(results, `[[`, "lazy"))]
    outcomes <- unlist(lapply(results, `[[`, "outcomes"), recursive = FALSE)
    outcomes <- outcomes[all_names]
    reached <- unlist(lapply(results, `[[`, "reached"), recursive = FALSE)
    reached <- reached[all_names]
    recording <- !is.null(results[[1L]]$reached)
  } else {
    recorder <- record_backend_kinds(namespace)
    result <- run_shard(probe_env, seq_len(n_units), recorder)
    lazy <- result$lazy
    outcomes <- result$outcomes
    reached <- result$reached
    recording <- !is.null(recorder)
  }
  if (length(lazy) > 0L) {
    stop("These probes return a lazy value; collect it in the probe: ",
         paste(lazy, collapse = ", "), call. = FALSE)
  }
  if (recording) {
    attr(outcomes, "backend_kinds") <- list(reached = reached, values = values)
  }
  outcomes
}

report <- function(outcomes, note = NULL) {
  cat(length(outcomes), " probes, ",
      sum(vapply(outcomes, inherits, NA, "sweep_error")), " errors", note,
      "\n", sep = "")
}

if (identical(args[[1L]], "run")) {
  if (length(args) != 4L) {
    stop("`run` takes BUILD, PROBES and OUT, and nothing else.",
         call. = FALSE)
  }
  requested_workers <- worker_setting()
  build <- resolve_build(args[[2L]])
  probes <- args[[3L]]
  out <- args[[4L]]
  .libPaths(c(build$library, .libPaths()))
  versions <- installed_versions()
  probe_env <- load_probes(probes)
  cached <- if (!is.null(build$key)) {
    result_path(build$key, probes, probe_env$context)
  }
  entry <- if (!is.null(cached) && file.exists(cached)) {
    tryCatch(readRDS(cached), error = function(cnd) NULL)
  }
  if (!is.null(entry) && identical(entry$versions, versions)) {
    saveRDS(entry$outcomes, out)
    report(entry$outcomes, " (cached)")
    quit(save = "no")
  }
  workers <- plan_workers(probe_env, requested_workers)
  outcomes <- run_probes(probe_env, probes, workers)
  saveRDS(outcomes, out)
  if (!is.null(cached)) {
    # Written whole and then moved, so a reader never sees half an entry.
    dir.create(dirname(cached), recursive = TRUE, showWarnings = FALSE)
    partial <- tempfile("entry-", tmpdir = dirname(cached))
    saveRDS(list(outcomes = outcomes, versions = versions), partial)
    file.rename(partial, cached)
  }
  report(outcomes, if (workers > 1L) paste0(" (", workers, " workers)"))
} else if (identical(args[[1L]], "worker")) {
  task <- readRDS(args[[2L]])
  saveRDS(sweep_worker(task$shard, task$libraries, task$probes), args[[3L]])
} else if (identical(args[[1L]], "compare")) {
  base <- readRDS(args[[2L]])
  head <- readRDS(args[[3L]])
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
} else {
  stop("The first argument is `run` or `compare`.", call. = FALSE)
}
