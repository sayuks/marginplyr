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
# `probes`, a named list of functions of no arguments, and saves each one's
# value, or its error's class and first line, to the RDS file OUT. BUILD is a
# private library holding marginplyr, or a git revision of this repository,
# which `run` installs into the cache below once per content: its top-level
# entries outside `not_installed`, so two revisions that differ only in
# entries `not_installed` names share one install. A probe collects what it
# returns: `run` stops on a `tbl_lazy` or a `dtplyr_step`, whose fields
# differ between two runs of one build.
#
# For a revision, `run` also keeps its result in that cache, keyed by that
# content, the probe file's content, this script's content, R's version and
# the `MARGINPLYR_*` environment, and reuses it while every package on the
# library path is installed at the version and build it was when the result
# was kept. A probe that depends on anything else, such as the clock, defeats
# the cache; give BUILD as a library to run it afresh.
#
# `compare` reads two outputs, BASE then HEAD. A miss is a probe BASE returns
# and HEAD fails, or returns not `identical()`. A probe BASE fails and HEAD
# returns is a repair, listed and counted apart, for the reader to match
# against the change's Acceptance.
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

# The top-level entries of this repository that `R CMD INSTALL --no-docs`
# does not read: a revision installed with them removed gives the library it
# gives with them. Every other entry, including one added later, is part of a
# revision's content. A name missing here costs a cache miss; a name wrongly
# here would reuse the install and results of a package that differs.
not_installed <- c(
  ".Rbuildignore", ".claude", ".codex", ".github", ".gitignore", ".lintr.R",
  "AGENTS.md", "CLAUDE.md", "CODE_OF_CONDUCT.md", "CONTEXT.md", "README.qmd",
  "altdoc", "codecov.yml", "cran-comments.md", "data-raw", "design", "dev",
  "investigation", "jarl.toml", "marginplyr.Rproj", "tests", "tools",
  "vignettes"
)

# A key for the content of revision `sha`: its `git ls-tree` lines for the
# top-level entries outside `not_installed`, which name each entry's object,
# so two revisions get one key exactly when those entries are equal.
content_key <- function(sha) {
  entries <- git("ls-tree", sha)
  entries <- entries[!sub("^[^\t]*\t", "", entries) %in% not_installed]
  key_file <- tempfile()
  writeLines(entries, key_file)
  unname(tools::md5sum(key_file))
}

# Installs revision `sha` into `library`, from its entries outside
# `not_installed` alone, so the install reads only what its key covers. Runs
# started together race here, so each installs into its own staging directory
# and moves it into place; a run that loses the race keeps the winner's copy
# of the same content.
install_revision <- function(sha, library) {
  dir.create(dirname(library), recursive = TRUE, showWarnings = FALSE)
  staging <- tempfile("install-", tmpdir = dirname(library))
  dir.create(file.path(staging, "lib"), recursive = TRUE)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  source <- file.path(staging, "source")
  git("archive", "--output", file.path(staging, "source.tar"), sha)
  utils::untar(file.path(staging, "source.tar"), exdir = source)
  unlink(file.path(source, not_installed), recursive = TRUE)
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
  key <- content_key(sha)
  library <- file.path(cache_root, "lib", key)
  if (!dir.exists(file.path(library, "marginplyr"))) {
    install_revision(sha, library)
  }
  list(library = library, key = key)
}

result_path <- function(key, probes) {
  env <- Sys.getenv()
  env <- env[startsWith(names(env), "MARGINPLYR_")]
  key_file <- tempfile()
  script <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  # Rscript writes each space in the path as `~+~`.
  script <- gsub("~+~", " ", sub("^--file=", "", script), fixed = TRUE)
  writeLines(c(key, unname(tools::md5sum(c(probes, script))),
               R.version.string, paste0(names(env), "=", env)),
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

# The caller has put BUILD's library first on .libPaths(). Runs every probe
# of the probe file `probes`.
run_probes <- function(probes) {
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
  outcomes <- lapply(probe_env$probes, function(probe) {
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
  outcomes
}

report <- function(outcomes, note = "") {
  cat(length(outcomes), " probes, ",
      sum(vapply(outcomes, inherits, NA, "sweep_error")), " errors", note,
      "\n", sep = "")
}

if (identical(args[[1L]], "run")) {
  if (length(args) != 4L) {
    stop("`run` takes BUILD, PROBES and OUT, and nothing else.",
         call. = FALSE)
  }
  build <- resolve_build(args[[2L]])
  probes <- args[[3L]]
  out <- args[[4L]]
  .libPaths(c(build$library, .libPaths()))
  versions <- installed_versions()
  cached <- if (!is.null(build$key)) result_path(build$key, probes)
  entry <- if (!is.null(cached) && file.exists(cached)) {
    tryCatch(readRDS(cached), error = function(cnd) NULL)
  }
  if (!is.null(entry) && identical(entry$versions, versions)) {
    saveRDS(entry$outcomes, out)
    report(entry$outcomes, " (cached)")
    quit(save = "no")
  }
  outcomes <- run_probes(probes)
  saveRDS(outcomes, out)
  if (!is.null(cached)) {
    # Written whole and then moved, so a reader never sees half an entry.
    dir.create(dirname(cached), recursive = TRUE, showWarnings = FALSE)
    partial <- tempfile("entry-", tmpdir = dirname(cached))
    saveRDS(list(outcomes = outcomes, versions = versions), partial)
    file.rename(partial, cached)
  }
  report(outcomes)
} else if (identical(args[[1L]], "compare")) {
  base <- readRDS(args[[2L]])
  head <- readRDS(args[[3L]])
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
  stop("The first argument is `run` or `compare`.", call. = FALSE)
}
