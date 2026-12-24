# Runs the package-aware lint step of `tools/review-ready.R`: the lints
# `lintr::lint_package()` and `lintr::lint_dir("tools")` find, and the markers
# `tools/check-nolint.R` reports, with the files shared among forked processes.
#
# Each process calls those functions and excludes the files the others hold, so
# a file this script does not list is linted by every process, not by none.
#
#   LINTR_ERROR_ON_LINT=true Rscript tools/review-ready-lint.R

review_ready_lint_workers <- 8L

# Shares `files` among `count` groups, the largest file first and each to the
# group holding the fewest bytes.
review_ready_lint_shards <- function(files, count) {
  sizes <- file.size(files)
  files <- files[order(sizes, decreasing = TRUE)]
  held <- numeric(count)
  group <- integer(length(files))
  for (index in seq_along(files)) {
    group[[index]] <- which.min(held)
    held[[group[[index]]]] <- held[[group[[index]]]] + file.size(files[[index]])
  }
  unname(split(files, factor(group, seq_len(count))))
}

# Lints and measures one group's files. The package is loaded already.
review_ready_lint_shard <- function(shard, files, nolint) {
  others <- as.list(normalizePath(setdiff(files, shard)))
  list(
    # Each function's own default exclusions come first.
    package = lintr::lint_package(
      exclusions = c(list("R/RcppExports.R"), others)
    ),
    tools = lintr::lint_dir(
      "tools", exclusions = c(list("renv", "packrat"), others)
    ),
    nolint = nolint$check_nolint(
      ".", files = intersect(nolint$nolint_candidate_files("."), shard)
    )
  )
}

# Joins the groups' lints in file order, as one call would have returned them.
review_ready_lint_join <- function(parts) {
  lints <- unlist(lapply(parts, unclass), recursive = FALSE)
  if (is.null(lints)) lints <- list()
  names <- vapply(lints, function(lint) lint$filename, character(1))
  structure(lints[order(names, method = "radix")], class = "lints")
}

review_ready_lint_main <- function(workers = review_ready_lint_workers) {
  pkgload::load_all(".", quiet = TRUE)
  # Its print method is what ends this process when there are lints; the
  # processes that call it load it only for themselves.
  loadNamespace("lintr")
  nolint <- new.env()
  sys.source(file.path("tools", "check-nolint.R"), nolint)
  roots <- c(
    "R", "tests", "inst", "vignettes", "data-raw", "demo", "exec", "tools"
  )
  files <- union(
    list.files(
      roots[dir.exists(roots)], pattern = "[.](r|rmd|qmd)$",
      ignore.case = TRUE, recursive = TRUE, full.names = TRUE
    ),
    nolint$nolint_candidate_files(".")
  )
  parts <- parallel::mclapply(
    review_ready_lint_shards(files, 3L * workers), review_ready_lint_shard,
    files = files, nolint = nolint,
    mc.cores = workers, mc.preschedule = FALSE
  )
  # A process that stopped or was killed leaves a condition or NULL.
  for (part in parts) {
    if (!is.list(part) || !identical(
      names(part), c("package", "tools", "nolint")
    )) {
      stop(
        "A lint process returned no result: ",
        if (inherits(part, "try-error")) part else "it ended early.",
        call. = FALSE
      )
    }
  }
  for (scope in c("package", "tools")) {
    # Ends the process with a failure where `LINTR_ERROR_ON_LINT` is set.
    print(review_ready_lint_join(lapply(parts, `[[`, scope)))
  }
  inert <- do.call(rbind, lapply(parts, `[[`, "nolint"))
  # Its own reporting reads the rows the processes measured.
  nolint$check_nolint <- function(root) inert[order(inert$file, inert$line), ]
  nolint$check_nolint_main(load = FALSE)
}

if (sys.nframe() == 0L) {
  quit(status = review_ready_lint_main())
}
