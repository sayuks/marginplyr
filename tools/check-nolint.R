# Reports every `nolint` marker that names no linter, every linter a marker
# names where removing that name would surface no lint, and every marker
# outside a roxygen markdown table row lacking an adjacent reason comment.
# AGENTS.md *Linting* says what a marker records; this is the measurement a
# reviewer would otherwise make by hand, one marker at a time.
#
# Run it from the repository root: `Rscript tools/check-nolint.R`. It loads the
# package first, as the lint step does, because `object_usage_linter()`
# resolves symbols through the loaded namespace. It exits 1 when it reports.
#
# Every file under `scan_roots` with an R, R Markdown or Quarto extension is
# read, `tools/` and `.github/` included although `lintr::lint_package()` reads
# neither: a marker there is measured against what `lintr::lint()` reports for
# that file under the repository's configuration. A file with no marker is not
# linted.
#
# A file is linted once with every marker form disabled. Each marker is then
# taken alone: lintr's own parser reads the file with every other marker
# disabled, which gives the lines that marker excludes for each linter it
# names. A name is reported when every lint of that linter on those lines is
# also excluded by another marker, one naming that lint's linter or naming
# none, which is what removing the name and linting again would show. A
# `line_length_linter()` lint is measured again with the name dropped from the
# marker text, because the marker lengthens the line it sits on.
#
# A marker that lintr's parser reads as naming no linter is reported whether or
# not a lint falls on its lines, as `<all>`: it excludes every linter, which
# AGENTS.md *Linting* does not allow. That covers a marker written with no
# list, in the single-line, `start` and `next` forms, and also a marker whose
# list lacks the closing period, because lintr reads a linter list only when it
# ends in one and otherwise ignores the text after the colon.
#
# Every named marker in R code must sit next to a reason comment, either as
# trailing text after the linter list's closing period or as a standalone
# non-roxygen, non-`nolint` comment on the immediately preceding line. Each
# marker in consecutive inline lines requires its own adjacent reason comment;
# a marker lacking one is reported as `<no-reason>`. Roxygen (`#'`) markdown
# table rows are exempt per AGENTS.md *Linting*.
#
# The parser is lintr's internal `parse_exclusions()`. `lintr_internal()`
# stops when an internal this script calls is gone or no longer takes the
# arguments it passes.

scan_roots <- c(
  "R", "tests", "inst", "vignettes", "data-raw", "demo", "exec",
  "tools", ".github"
)

lintr_internal <- function(name, arguments = character()) {
  namespace <- asNamespace("lintr")
  version <- utils::packageVersion("lintr")
  if (!exists(name, envir = namespace, inherits = FALSE)) {
    stop("lintr ", version, " has no internal `", name,
         "`; tools/check-nolint.R needs updating.", call. = FALSE)
  }
  value <- get(name, envir = namespace, inherits = FALSE)
  missing <- character()
  if (length(arguments)) missing <- setdiff(arguments, names(formals(value)))
  if (length(missing)) {
    stop("lintr ", version, "'s `", name, "` no longer takes ",
         paste(missing, collapse = ", "),
         "; tools/check-nolint.R needs updating.", call. = FALSE)
  }
  value
}

# The files under `root` this script reads, relative to `root`.
nolint_candidate_files <- function(root = ".") {
  roots <- scan_roots[dir.exists(file.path(root, scan_roots))]
  files <- unlist(lapply(roots, function(directory) {
    found <- list.files(file.path(root, directory),
                        pattern = "\\.(R|r|Rmd|rmd|qmd)$",
                        recursive = TRUE, all.files = TRUE)
    file.path(directory, found)
  }))
  sort(files)
}

# The marker patterns, from the defaults `.lintr.R` does not override.
marker_patterns <- function() {
  forms <- c("exclude", "exclude_start", "exclude_end", "exclude_next",
             "exclude_linter", "exclude_linter_sep")
  lintr::default_settings[forms]
}

# The configured linters, read as `lintr::lint()` reads them for `file`.
configured_linters <- function(file) {
  lintr_internal("read_settings", "filename")(file)
  on.exit(lintr_internal("reset_settings")(), add = TRUE)
  lintr_internal("settings")$linters
}

# Each marker in `lines` as the line numbers it occupies: one line, or a start
# line and the end line lintr pairs with it.
marker_units <- function(lines, patterns = marker_patterns()) {
  marked <- grep(patterns$exclude, lines, perl = TRUE)
  starts <- grep(patterns$exclude_start, lines, perl = TRUE)
  ends <- grep(patterns$exclude_end, lines, perl = TRUE)
  # lintr pairs the i-th start with the i-th end, and refuses unequal counts.
  lapply(setdiff(marked, ends), function(line) {
    if (line %in% starts) c(line, ends[match(line, starts)]) else line
  })
}

# `lines` with every marker outside `keep` disabled.
disable_markers <- function(lines, markers, keep,
                            patterns = marker_patterns()) {
  others <- setdiff(unlist(markers), keep)
  lines[others] <- gsub(patterns$exclude, "#no-lint", lines[others],
                        perl = TRUE)
  lines
}

# The linter each entry of a parsed exclusion list names; "" for every linter.
exclusion_names <- function(exclusions) {
  if (is.null(names(exclusions))) rep("", length(exclusions)) else
    names(exclusions)
}

# The lints of `file` with every marker form disabled.
unexcluded_lints <- function(file) {
  never <- "#[[:space:]]*nolint-never-matches"
  lints <- lintr::lint(file, exclude = never, exclude_start = never,
                       exclude_end = never, exclude_next = never)
  as.data.frame(lints)
}

# The marker regex matching the opening line of `unit`.
marker_form <- function(unit, line, patterns = marker_patterns()) {
  if (length(unit) == 2L) return(patterns$exclude_start)
  if (grepl(patterns$exclude_next, line, perl = TRUE)) {
    return(patterns$exclude_next)
  }
  patterns$exclude
}

# Whether `line` before `marker_start` is a roxygen markdown table row.
is_roxygen_table_row <- function(line, marker_start) {
  before <- substr(line, 1L, marker_start - 1L)
  grepl("^[[:space:]]*#'[[:space:]]*\\|.*\\|[[:space:]]*$", before)
}

# Whether the marker occupying `unit` is exempt or carries an adjacent reason
# comment (trailing text after the linter list's closing period, or a
# standalone non-roxygen, non-`nolint` comment on the immediately preceding
# line). Unnamed markers return TRUE because they are already reported as
# `<all>`.
has_reason_comment <- function(lines, unit, patterns = marker_patterns()) {
  line_no <- unit[[1L]]
  line <- lines[[line_no]]
  form <- marker_form(unit, line, patterns)
  found <- regexpr(form, line, perl = TRUE)
  if (is_roxygen_table_row(line, found)) return(TRUE)
  end <- found + attr(found, "match.length")
  rest <- substring(line, end)
  listed <- regexpr(patterns$exclude_linter, rest, perl = TRUE)
  if (listed <= 0L) return(TRUE)
  after <- substring(rest, listed + attr(listed, "match.length"))
  if (grepl("[[:alnum:]]", after)) return(TRUE)
  if (line_no > 1L) {
    prev <- lines[[line_no - 1L]]
    if (grepl("^[[:space:]]*#", prev) &&
          !grepl("^[[:space:]]*#'", prev) &&
          !grepl(patterns$exclude, prev, perl = TRUE) &&
          grepl("[[:alnum:]]", prev)) {
      return(TRUE)
    }
  }
  FALSE
}

# `lines` with `name` and one separator beside it cut from the marker occupying
# `unit`. A marker left naming no linter is removed with the rest of its
# comment.
without_name <- function(lines, unit, name, linter_names,
                         patterns = marker_patterns()) {
  first <- lines[[unit[[1L]]]]
  form <- marker_form(unit, first, patterns)
  found <- regexpr(form, first, perl = TRUE)
  end <- found + attr(found, "match.length")
  listed <- regexpr(patterns$exclude_linter, substring(first, end), perl = TRUE)
  if (listed > 0L) {
    # Where the name list sits in `first`.
    from <- end - 1L + attr(listed, "capture.start")[, "linters"]
    to <- from + attr(listed, "capture.length")[, "linters"] - 1L
    names_text <- substr(first, from, to)
    separators <- regmatches(
      names_text, gregexpr(patterns$exclude_linter_sep, names_text, perl = TRUE)
    )[[1L]]
    written <- strsplit(names_text, patterns$exclude_linter_sep,
                        perl = TRUE)[[1L]]
    matched <- pmatch(written, linter_names, duplicates.ok = TRUE)
    resolved <- linter_names[matched]
    kept <- which(is.na(resolved) | resolved != name)
    if (length(kept)) {
      joined <- written[[kept[[1L]]]]
      for (index in kept[-1L]) {
        joined <- paste0(joined, separators[[index - 1L]], written[[index]])
      }
      lines[[unit[[1L]]]] <- paste0(substr(first, 1L, from - 1L), joined,
                                    substring(first, to + 1L))
      return(lines)
    }
  }
  comment <- paste0("[[:space:]]*", form, ".*$")
  lines[[unit[[1L]]]] <- sub(comment, "", first, perl = TRUE)
  if (length(unit) == 2L) {
    end_marker <- paste0("[[:space:]]*", patterns$exclude_end, ".*$")
    lines[[unit[[2L]]]] <- sub(end_marker, "", lines[[unit[[2L]]]], perl = TRUE)
  }
  lines
}

# Whether the configured `line_length_linter()` still reports on any of `at`
# once `name` is dropped from the marker occupying `unit`.
long_without_name <- function(lines, unit, name, linters, at,
                              patterns = marker_patterns()) {
  shortened <- without_name(lines, unit, name, names(linters), patterns)
  lints <- suppressWarnings(lintr::lint(
    text = shortened, linters = linters["line_length_linter"],
    parse_settings = FALSE
  ))
  any(as.data.frame(lints)$line_number %in% at)
}

inert_markers_empty <- function() {
  data.frame(file = character(), line = integer(), linter = character())
}

# The unnamed markers, inert names, and unreasoned markers in `file`, as rows
# of `file`, `line` and `linter`; a marker naming no linter is reported with
# `linter` "<all>", and one lacking an adjacent reason comment with
# "<no-reason>".
inert_markers <- function(file, linters = configured_linters(file)) {
  lines <- readLines(file, warn = FALSE)
  patterns <- marker_patterns()
  markers <- marker_units(lines, patterns)
  if (!length(markers)) return(inert_markers_empty())
  parse_exclusions <- lintr_internal(
    "parse_exclusions", c("file", "lines", "linter_names")
  )
  # An unknown name stays in the exclusions under its own spelling, where no
  # lint can fall, so it is reported below; lintr's warning only repeats it.
  exclusions <- lapply(markers, function(unit) {
    suppressWarnings(parse_exclusions(
      file,
      lines = disable_markers(lines, markers, unit, patterns),
      linter_names = names(linters)
    ))
  })
  lints <- unexcluded_lints(file)
  rows <- list(inert_markers_empty())
  for (index in seq_along(markers)) {
    own <- exclusions[[index]]
    # The lines the other markers exclude for `linter`.
    excluded_elsewhere <- function(linter) {
      unlist(lapply(exclusions[-index], function(other) {
        other[exclusion_names(other) %in% c("", linter)]
      }))
    }
    for (entry in seq_along(own)) {
      name <- exclusion_names(own)[[entry]]
      if (!nzchar(name)) {
        rows[[length(rows) + 1L]] <- data.frame(
          file = file, line = markers[[index]][[1L]], linter = "<all>"
        )
        next
      }
      covered <- which(lints$linter == name &
                         lints$line_number %in% own[[entry]])
      only_here <- covered[!vapply(covered, function(row) {
        lints$line_number[[row]] %in% excluded_elsewhere(lints$linter[[row]])
      }, logical(1L))]
      long <- only_here[lints$linter[only_here] == "line_length_linter"]
      live <- length(setdiff(only_here, long)) > 0L
      if (!live && length(long)) {
        live <- long_without_name(lines, markers[[index]], name, linters,
                                  lints$line_number[long], patterns)
      }
      if (!live) {
        rows[[length(rows) + 1L]] <- data.frame(
          file = file, line = markers[[index]][[1L]], linter = name
        )
      }
    }
    if (!has_reason_comment(lines, markers[[index]], patterns)) {
      rows[[length(rows) + 1L]] <- data.frame(
        file = file, line = markers[[index]][[1L]], linter = "<no-reason>"
      )
    }
  }
  do.call(rbind, rows)
}

# The unnamed markers, inert names, and unreasoned markers across `files`,
# relative to `root`.
check_nolint <- function(root = ".", files = nolint_candidate_files(root)) {
  old <- setwd(root)
  on.exit(setwd(old), add = TRUE)
  patterns <- marker_patterns()
  marked <- Filter(function(file) {
    any(grepl(patterns$exclude, readLines(file, warn = FALSE), perl = TRUE))
  }, files)
  if (!length(marked)) return(inert_markers_empty())
  linters <- configured_linters(marked[[1L]])
  do.call(rbind, lapply(marked, inert_markers, linters = linters))
}

# The exit status for a run from the repository root; `load = FALSE` when the
# caller has already loaded the package. `inert` holds the rows to report. Its
# default is first read after the package is loaded, which it requires.
check_nolint_main <- function(load = TRUE, inert = check_nolint(".")) {
  if (load) pkgload::load_all(".", quiet = TRUE)
  if (!nrow(inert)) {
    cat("Every nolint marker names its linters, each suppressing a lint,",
        "and carries a reason comment.\n")
    return(0L)
  }
  cat(ifelse(
    inert$linter == "<all>",
    sprintf("%s:%d: names no linter, so it excludes every linter.\n",
            inert$file, inert$line),
    ifelse(
      inert$linter == "<no-reason>",
      sprintf("%s:%d: has no adjacent reason comment.\n",
              inert$file, inert$line),
      sprintf("%s:%d: names %s, which suppresses no lint.\n",
              inert$file, inert$line, inert$linter)
    )
  ), sep = "")
  cat("\nName each linter a marker suppresses, ending the list with a period,",
      "or remove the marker; remove each inert name, and the marker once it",
      "names none, with any comment giving the reason for it; add an adjacent",
      "reason comment to every marker outside a roxygen markdown table row",
      "(AGENTS.md *Linting*).\n")
  1L
}

if (sys.nframe() == 0L) {
  quit(status = check_nolint_main())
}
