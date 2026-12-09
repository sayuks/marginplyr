#!/usr/bin/env Rscript
# A hunt's records in one Markdown table, so its note's counts, model names and
# lookup results are read from them instead of assembled by hand
# (design/agents/bug-hunt.md, step 9).
#
#   Rscript tools/hunt/hunt-records.R SCRATCH
#
# Reads only files under SCRATCH and writes only to standard output. Each
# JSON file under SCRATCH/args is one `Workflow` call's `args`, read in name
# order: a file with a `lanes` key is a finder call, one with a `groups` key a
# refuter call, and a later entry replaces an earlier one with the same id. A group's
# `members` are the ids of its candidates, the group's own id among them.
scratch <- commandArgs(trailingOnly = TRUE)[[1L]]

read_calls <- function(key) {
  entries <- list()
  for (file in sort(Sys.glob(file.path(scratch, "args", "*.json")))) {
    call <- jsonlite::fromJSON(file, simplifyVector = FALSE)
    for (entry in call[[key]]) entries[[entry$id]] <- entry
  }
  entries
}
lanes <- read_calls("lanes")
groups <- read_calls("groups")

# The text of a file's `## name` section, one line; the last occurrence, since
# `journal-results.R` and `known-issues.R` append theirs after the candidate's
# own fields.
section_lines <- function(lines, name) {
  start <- which(lines == paste("##", name))
  if (!length(start)) return(NULL)
  rest <- lines[-seq_len(start[[length(start)]])]
  end <- grep("^## ", rest)
  if (length(end)) rest[seq_len(end[[1L]] - 1L)] else rest
}
section_text <- function(lines, name) {
  found <- section_lines(lines, name)
  if (is.null(found)) return(NA_character_)
  trimws(paste(found[nzchar(found)], collapse = " "))
}
cell <- function(text) {
  gsub("|", "\\|", gsub("[\r\n]+", " ", text), fixed = TRUE)
}
or <- function(text, otherwise) if (is.na(text)) otherwise else text

candidate_files <- sort(Sys.glob(file.path(scratch, "cands", "*.md")))
candidate_ids <- sub("\\.md$", "", basename(candidate_files))
group_of <- function(id) {
  for (group in groups) {
    if (id %in% unlist(group$members)) return(group)
  }
  NULL
}
refutation_path <- function(group) {
  file.path(scratch, "refs", paste0(group$id, "-refute.md"))
}

lookup <- function(lines) {
  known <- section_lines(lines, "known")
  if (is.null(known)) return("no lookup")
  issues <- grep("^- #[0-9]+ \\(", known, value = TRUE)
  sprintf("%d open, %d closed",
          sum(grepl("^- #[0-9]+ \\(OPEN", issues)),
          sum(grepl("^- #[0-9]+ \\(CLOSED", issues)))
}

rows <- vapply(seq_along(candidate_files), function(k) {
  lines <- readLines(candidate_files[[k]], warn = FALSE)
  lane <- section_text(lines, "lane")
  group <- group_of(candidate_ids[[k]])
  refuted <- !is.null(group) && file.exists(refutation_path(group))
  verdict <- if (refuted) {
    or(section_text(readLines(refutation_path(group), warn = FALSE),
                    "verdict"), "no refutation")
  } else {
    "no refutation"
  }
  model <- if (is.na(lane) || is.null(lanes[[lane]])) {
    "-"
  } else {
    lanes[[lane]]$model
  }
  paste0("| ", paste(cell(c(
    candidate_ids[[k]], or(lane, "-"), model,
    or(section_text(lines, "severity"), "-"),
    or(section_text(lines, "direction"), "-"), lookup(lines),
    if (is.null(group)) "-" else group$id,
    if (is.null(group)) "-" else group$refuter, verdict
  )), collapse = " | "), " |")
}, character(1))

cat("## Candidates\n\n")
cat("| id | lane | model | severity | direction | lookup | group | refuter |",
    "verdict |\n", sep = " ")
cat("| --- | --- | --- | --- | --- | --- | --- | --- | --- |\n")
if (length(rows)) cat(rows, sep = "\n")
cat("\n")

returned_lanes <- unique(c(
  vapply(candidate_files, function(file) {
    or(section_text(readLines(file, warn = FALSE), "lane"), "")
  }, character(1)),
  basename(dirname(Sys.glob(file.path(scratch, "lanes", "*", "coverage.md"))))
))
unreturned <- c(
  sprintf("- lane %s: no return",
          setdiff(names(lanes), returned_lanes)),
  sprintf("- group %s: no return", names(groups)[!vapply(groups, function(g) {
    file.exists(refutation_path(g))
  }, logical(1))])
)
cat("## No return\n\n")
cat(if (length(unreturned)) unreturned else "None.", sep = "\n")
cat("\n")

cat("## Planned\n\n")
cat(sprintf("%d lanes, %d groups in `args/`.\n", length(lanes),
            length(groups)))
plan <- file.path(scratch, "plan.md")
if (file.exists(plan)) {
  cat("\n`plan.md`:\n\n")
  cat(sprintf("> %s", readLines(plan, warn = FALSE)), sep = "\n")
} else {
  cat("\nNo `plan.md`.\n")
}
cat("\n")

cat("## Coverage\n\n")
coverage_files <- Sys.glob(file.path(scratch, "lanes", "*", "coverage.md"))
coverage_lane <- basename(dirname(coverage_files))
ordered <- order(match(coverage_lane, names(lanes)), coverage_lane)
for (k in ordered) {
  lines <- readLines(coverage_files[[k]], warn = FALSE)
  cat(sprintf("### %s\n\n", coverage_lane[[k]]))
  # Demote the file's `## field` headings under the lane's heading.
  cat(sub("^## ", "#### ", lines[-(1:2)]), sep = "\n")
  cat("\n")
}
if (!length(coverage_files)) cat("No coverage files.\n")
