#!/usr/bin/env Rscript
# Assemble a hunt finding's issue body from its candidate, its refutation and
# the coordinator's spec, so the coordinator writes only what it decided.
#
#   Rscript tools/hunt/issue-body.R SCRATCH SPEC.md    write one body
#   Rscript tools/hunt/issue-body.R SCRATCH --numbers  resolve cross-references
#
# SPEC.md holds `## name` sections. Required: `id` (the candidate's, as in
# SCRATCH/cands/<id>.md and SCRATCH/refs/<id>-refute.md), `title`, `labels`,
# `refuter` (the model), `what`, `acceptance`. Optional: `decision`,
# `interacts`, `blocked`, `replayed` (the coordinator's replay of the remedy
# it chose: the test files run and what each returned), and `contract`,
# `repro`, `expected`, `observed`, `control`, `executed`, `rendered`, each
# replacing the candidate's own text, `argument`, `remedies`, each replacing
# the refutation's, and `cause`, replacing the candidate's cause site and the
# refutation's reading of it together. `environment.md` in SCRATCH is the
# paragraph every body ends with: the pinned SHA, the versions and where the
# evidence is recorded.
#
# Run it from the repository root. A line ending in the finder brief's
# `# hunt-load` mark becomes `library(marginplyr)`, and the body is then read
# as its reader will read it, with the repository and without the session.
# `session_lines()` holds what that reading refuses. A refused body goes to
# SCRATCH/issues/<id>.rejected.md, with no `<id>.body.md` beside it, and the
# run fails, listing each line: replace the section that carries it in SPEC.md
# and run again.
#
# The body goes to SCRATCH/issues/<id>.body.md and the title and labels to
# SCRATCH/issues/<id>.meta. Another finding is written `{{<its id>}}`;
# `--numbers` replaces each with the issue number `numbers.tsv` beside the
# bodies gives it (two tab-separated columns, id and number) and stops on one
# left over. glue's own `{{` is left alone: only a listed id is a reference.
args <- commandArgs(trailingOnly = TRUE)
if (!file.exists("DESCRIPTION")) {
  stop("Run tools/hunt/issue-body.R from the repository root.", call. = FALSE)
}
scratch <- args[[1L]]
issues <- file.path(scratch, "issues")
dir.create(issues, showWarnings = FALSE)

if (identical(args[[2L]], "--numbers")) {
  numbers <- utils::read.delim(file.path(issues, "numbers.tsv"), header = FALSE,
                               col.names = c("id", "number"))
  for (file in Sys.glob(file.path(issues, "*.body.md"))) {
    body <- readLines(file, warn = FALSE)
    for (i in seq_len(nrow(numbers))) {
      body <- gsub(paste0("{{", numbers$id[[i]], "}}"),
                   paste0("#", numbers$number[[i]]), body, fixed = TRUE)
    }
    ids <- sub("[.]body[.]md$", "", basename(Sys.glob(
      file.path(issues, "*.body.md")
    )))
    left <- unlist(regmatches(body, gregexpr("\\{\\{[^{}]+\\}\\}", body)))
    left <- intersect(gsub("[{}]", "", left), ids)
    if (length(left)) {
      stop(basename(file), " refers to a finding without a number: ",
           paste(left, collapse = ", "), call. = FALSE)
    }
    writeLines(body, file)
  }
  quit(status = 0L)
}

read_sections <- function(path) {
  lines <- readLines(path, warn = FALSE)
  heads <- grep("^## ", lines)
  ends <- c(heads[-1L] - 1L, length(lines))
  bodies <- lapply(seq_along(heads), function(i) {
    trimws(paste(lines[seq.int(heads[[i]] + 1L, ends[[i]])], collapse = "\n"),
           whitespace = "\n")
  })
  stats::setNames(bodies, sub("^## ", "", lines[heads]))
}
spec <- read_sections(args[[2L]])
id <- spec$id
candidate <- read_sections(file.path(scratch, "cands", paste0(id, ".md")))
refutation <- read_sections(
  file.path(scratch, "refs", paste0(id, "-refute.md"))
)
# The spec's text where it has one, else the field of the candidate, or of
# the refutation where `from` is that.
chosen <- function(name, field, from = candidate) {
  if (is.null(spec[[name]])) from[[field]] else spec[[name]]
}
section <- function(title, text) {
  if (!is.null(text) && nzchar(text)) c(paste("##", title), "", text, "")
}
# The lines of `body` that only the session can read, each with its reason,
# URLs set aside: a script written as an absolute path, or as neither a
# tracked file, the base name of one, nor a path under a directory of the
# repository root, where a file the issue proposes also goes; and a line
# number, written `line N`, `<file>.R:N` or `#LN`. The working directory is
# the repository root.
session_lines <- function(body) {
  lines <- unlist(strsplit(body, "\n", fixed = TRUE))
  files <- system2("git", "ls-files", stdout = TRUE)
  tracked <- grep("[.]R$", files, value = TRUE)
  roots <- unique(sub("/.*$", "", grep("/", files, value = TRUE)))
  named <- gsub("https?://[^ )>]+", "", lines)
  scripts <- regmatches(named, gregexpr(
    "[A-Za-z0-9_./-]+[.]R\\b(?![(])", named, perl = TRUE
  ))
  unknown <- vapply(scripts, function(names) {
    names <- sub("^[.]/", "", names)
    placed <- grepl("/", names) & sub("/.*$", "", names) %in% roots
    any(!(names %in% c(tracked, basename(tracked))) & !placed)
  }, logical(1L))
  reasons <- list(
    "a script the checkout does not place" = unknown,
    "a line number" = grepl("\\blines? ~?[0-9]|[.]R:[0-9]|#L[0-9]", named)
  )
  unlist(lapply(names(reasons), function(reason) {
    found <- trimws(substr(lines[reasons[[reason]]], 1L, 160L))
    sprintf("%s: %s", rep(reason, length(found)), found)
  }))
}
body <- c(
  section("What to build", spec$what),
  "## Contract and minimal reproduction", "",
  chosen("contract", "contract_source"), "",
  "```r", chosen("repro", "repro_code"), "```", "",
  paste("**Expected.**", chosen("expected", "expected")), "",
  paste("**Observed.**", chosen("observed", "observed")), "",
  paste("**Native control.**", chosen("control", "native_control")), "",
  "## Cause and counterevidence", "",
  if (is.null(spec$cause)) {
    c(paste0("Cause site: `", candidate$cause_file, "`, ",
             candidate$cause_function, "."), "", refutation$cause_reading)
  } else {
    spec$cause
  }, "",
  paste0(
    "The strongest argument that this is not a defect, from the independent ",
    "refutation (", spec$refuter, ", verdict `", refutation$verdict, "`): ",
    chosen("argument", "strongest_argument_against", refutation)
  ), "",
  section("Decision", spec$decision),
  section("Remedies replayed in memory by the refuter",
          chosen("remedies", "remedy_tradeoffs", refutation)),
  section("Remedy replayed by the coordinator", spec$replayed),
  section("Acceptance criteria", spec$acceptance),
  "## Backends", "",
  paste("Executed:", chosen("executed", "executed_backends")), "",
  paste("Rendered or read only:",
        chosen("rendered", "rendered_only_backends")), "",
  section("Interacts with", spec$interacts),
  "## Environment and dependencies", "",
  readLines(file.path(scratch, "environment.md"), warn = FALSE), "",
  "## Blocked by", "",
  if (is.null(spec$blocked)) "None (can start immediately)." else spec$blocked
)
# A reader has no use for the session's own paths.
body <- gsub(scratch, "<scratch>", body, fixed = TRUE)
body <- gsub("(?m)^.*# hunt-load[ \t]*$", "library(marginplyr)", body,
             perl = TRUE)
outputs <- file.path(issues, paste0(id, c(".body.md", ".rejected.md")))
unlink(outputs)
found <- session_lines(body)
if (length(found)) {
  writeLines(body, outputs[[2L]])
  stop(id, " holds what only the session can read:\n",
       paste0("  ", found, collapse = "\n"), call. = FALSE)
}
writeLines(body, outputs[[1L]])
writeLines(c(spec$title, spec$labels), file.path(issues, paste0(id, ".meta")))
cat(id, ":", sum(nchar(body)), "characters |", spec$title, "|", spec$labels,
    "\n")
