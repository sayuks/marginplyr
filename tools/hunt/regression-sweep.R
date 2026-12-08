#!/usr/bin/env Rscript
# Does one build return what another returns, probe for probe? The base is
# usually the merge-base with `main` and the head a branch under review.
# `design/agents/implement-spec.md` and `design/agents/triage.md` say when to
# run it.
#
#   Rscript tools/hunt/regression-sweep.R run BUILD PROBES OUT [--shard=I/N]
#   Rscript tools/hunt/regression-sweep.R merge OUT SHARD...
#   Rscript tools/hunt/regression-sweep.R compare BASE HEAD
#
# `run` loads marginplyr from BUILD, sources the R file PROBES, which leaves
# `probes`, a named list of functions of no arguments, and saves each one's
# value, or its error's class and first line, to the RDS file OUT. BUILD is a
# private library holding marginplyr, or a git revision of this repository,
# which `run` installs once into the cache below and reuses. A probe collects
# what it returns: `run` stops on a `tbl_lazy` or a `dtplyr_step`, whose
# fields differ between two runs of one build.
#
# For a revision, `run` also keeps its result in that cache, keyed by the full
# SHA, the probe file's content, this script's content, the shard, R's version
# and the `MARGINPLYR_*` environment, and reuses it while every package on the
# library path is installed at the version and build it was when the result
# was kept. A probe that depends on anything else, such as the clock, defeats
# the cache; give BUILD as a library to run it afresh.
#
# `--shard=I/N` runs every N-th probe from the I-th, so N processes started
# together split one sweep. `merge` writes their N outputs to OUT as one
# sweep, and refuses unless they are the N shards of one build's run of one
# probe file.
#
# `compare` reads two outputs, BASE then HEAD. A miss is a probe BASE returns
# and HEAD fails, or returns not `identical()`. A probe BASE fails and HEAD
# returns is a repair, listed and counted apart, for the reader to match
# against the change's Acceptance.
args <- commandArgs(trailingOnly = TRUE)

cache_root <- file.path(tools::R_user_dir("marginplyr", "cache"),
                        "regression-sweep")

# The shard a `run` takes, as list(index, count); 1 of 1 without `--shard`.
# The `=` form is the one `adapter-parity-sweep.R` takes.
parse_shard <- function(rest) {
  if (length(rest) == 0L) {
    return(list(index = 1L, count = 1L))
  }
  if (length(rest) != 1L || !grepl("^--shard=[0-9]+/[0-9]+$", rest)) {
    stop("`run` takes `--shard=I/N` after OUT, and nothing else.",
         call. = FALSE)
  }
  shard <- as.integer(strsplit(sub("^--shard=", "", rest), "/",
                               fixed = TRUE)[[1L]])
  if (shard[[2L]] < 1L || shard[[1L]] < 1L || shard[[1L]] > shard[[2L]]) {
    stop("`--shard=I/N` needs 1 <= I <= N.", call. = FALSE)
  }
  list(index = shard[[1L]], count = shard[[2L]])
}

git <- function(...) {
  out <- suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(out, "status"))) {
    stop("git ", paste(c(...), collapse = " "), " failed: ",
         paste(out, collapse = "\n"), call. = FALSE)
  }
  out
}

# Installs revision `sha` into `library`. Shards started together race here,
# so each installs into its own staging directory and moves it into place; a
# shard that loses the race keeps the winner's copy of the same revision.
install_revision <- function(sha, library) {
  dir.create(dirname(library), recursive = TRUE, showWarnings = FALSE)
  staging <- tempfile("install-", tmpdir = dirname(library))
  dir.create(file.path(staging, "lib"), recursive = TRUE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  git("archive", "--output", file.path(staging, "source.tar"), sha)
  utils::untar(file.path(staging, "source.tar"),
               exdir = file.path(staging, "source"))
  status <- system2(file.path(R.home("bin"), "R"),
                    c("CMD", "INSTALL", "--no-docs", "--no-multiarch",
                      "--no-test-load", "-l", file.path(staging, "lib"),
                      file.path(staging, "source")))
  if (status != 0L) {
    stop("Installing ", sha, " failed.", call. = FALSE)
  }
  if (!file.rename(file.path(staging, "lib"), library) &&
        !dir.exists(file.path(library, "marginplyr"))) {
    stop("Could not move the installed ", sha, " to ", library, ".",
         call. = FALSE)
  }
}

# The library BUILD names, and the full SHA when BUILD is a revision.
resolve_build <- function(build) {
  if (dir.exists(build)) {
    return(list(library = build, sha = NULL))
  }
  sha <- git("rev-parse", "--verify", paste0(build, "^{commit}"))
  library <- file.path(cache_root, "lib", sha)
  if (!dir.exists(file.path(library, "marginplyr"))) {
    install_revision(sha, library)
  }
  list(library = library, sha = sha)
}

result_path <- function(sha, probes, shard) {
  env <- Sys.getenv()
  env <- env[startsWith(names(env), "MARGINPLYR_")]
  key_file <- tempfile()
  script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  # Rscript writes each space in the path as `~+~`.
  script <- gsub("~+~", " ", sub("^--file=", "", script), fixed = TRUE)
  writeLines(c(sha, unname(tools::md5sum(c(probes, script))),
               R.version.string,
               paste0(shard$index, "/", shard$count),
               paste0(names(env), "=", env)),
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

# The caller has put BUILD's library first on .libPaths(). Runs shard `shard`
# of the probe file `probes`; `build` names that build in the output, for
# `merge` to compare.
run_probes <- function(probes, shard, build) {
  options(duckdb.home = file.path(tempdir(), "duckdb"))
  Sys.setenv(LANGUAGE = "en")
  suppressMessages(library(marginplyr))
  # The probe file defines its own names, so it runs in an environment of
  # its own.
  probe_env <- new.env()
  source(probes, local = probe_env)
  all_names <- names(probe_env$probes)
  if (is.null(all_names) || !all(nzchar(all_names)) ||
        anyDuplicated(all_names)) {
    stop("Every probe needs a name of its own.", call. = FALSE)
  }
  taken <- (seq_along(all_names) - shard$index) %% shard$count == 0L
  outcomes <- lapply(probe_env$probes[taken], function(probe) {
    tryCatch(suppressWarnings(probe()), error = function(cnd) {
      structure(
        list(class = class(cnd),
             message = sub("\n.*", "", conditionMessage(cnd))),
        class = "sweep_error"
      )
    })
  })
  lazy <- vapply(outcomes, inherits, NA, c("tbl_lazy", "dtplyr_step"))
  if (any(lazy)) {
    stop("These probes return a lazy value; collect it in the probe: ",
         paste(names(outcomes)[lazy], collapse = ", "), call. = FALSE)
  }
  attr(outcomes, "sweep") <- list(
    shard = shard, probes = all_names, build = build,
    probe_file = unname(tools::md5sum(probes))
  )
  outcomes
}

report <- function(outcomes, note = "") {
  cat(length(outcomes), " probes, ",
      sum(vapply(outcomes, inherits, NA, "sweep_error")), " errors", note,
      "\n", sep = "")
}

if (identical(args[[1L]], "run")) {
  shard <- parse_shard(args[-(1:4)])
  build <- resolve_build(args[[2L]])
  probes <- args[[3L]]
  out <- args[[4L]]
  .libPaths(c(build$library, .libPaths()))
  versions <- installed_versions()
  cached <- if (!is.null(build$sha)) result_path(build$sha, probes, shard)
  entry <- if (!is.null(cached) && file.exists(cached)) {
    tryCatch(readRDS(cached), error = function(cnd) NULL)
  }
  if (!is.null(entry) && identical(entry$versions, versions)) {
    saveRDS(entry$outcomes, out)
    report(entry$outcomes, " (cached)")
    quit(save = "no")
  }
  # A library is named by its path and the build stamp of the marginplyr
  # library() will attach, read before any probe runs, so a reinstall between
  # two shards keeps them apart.
  label <- if (is.null(build$sha)) {
    paste(normalizePath(build$library),
          utils::packageDescription("marginplyr")$Built)
  } else {
    build$sha
  }
  outcomes <- run_probes(probes, shard, label)
  saveRDS(outcomes, out)
  if (!is.null(cached)) {
    # Written whole and then moved, so a reader never sees half an entry.
    dir.create(dirname(cached), recursive = TRUE, showWarnings = FALSE)
    partial <- tempfile("entry-", tmpdir = dirname(cached))
    saveRDS(list(outcomes = outcomes, versions = versions), partial)
    file.rename(partial, cached)
  }
  report(outcomes)
} else if (identical(args[[1L]], "merge")) {
  parts <- lapply(args[-(1:2)], readRDS)
  info <- lapply(parts, attr, "sweep")
  if (length(parts) == 0L || any(vapply(info, is.null, NA))) {
    stop("`merge` takes the outputs of `run --shard`.", call. = FALSE)
  }
  first <- info[[1L]]
  count <- first$shard$count
  indices <- vapply(info, function(x) x$shard$index, integer(1))
  one_sweep <- vapply(info, function(x) {
    x$shard$count == count && identical(x$probes, first$probes) &&
      identical(x$build, first$build) &&
      identical(x$probe_file, first$probe_file)
  }, NA)
  if (length(parts) != count || !all(one_sweep) ||
        !setequal(indices, seq_len(count))) {
    stop("`merge` needs the ", count, " shards of one build's run of one ",
         "probe file, each once.", call. = FALSE)
  }
  all_names <- first$probes
  merged <- do.call(c, lapply(parts, function(part) {
    attributes(part) <- list(names = names(part))
    part
  }))[all_names]
  first$shard <- list(index = 1L, count = 1L)
  attr(merged, "sweep") <- first
  saveRDS(merged, args[[2L]])
  report(merged)
} else if (identical(args[[1L]], "compare")) {
  base <- readRDS(args[[2L]])
  head <- readRDS(args[[3L]])
  for (side in list(base, head)) {
    shard <- attr(side, "sweep")$shard
    if (!is.null(shard) && shard$count > 1L) {
      stop("`compare` reads whole sweeps; `merge` the shards first.",
           call. = FALSE)
    }
  }
  if (!identical(sort(names(base)), sort(names(head)))) {
    stop("BASE and HEAD ran different probes.", call. = FALSE)
  }
  misses <- 0L
  repairs <- 0L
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
    }
  }
  cat(length(base), "probes,", misses, "misses,", repairs, "repairs\n")
} else {
  stop("The first argument is `run`, `merge` or `compare`.", call. = FALSE)
}
